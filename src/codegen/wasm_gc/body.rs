//! Expression / statement → wasm-gc instructions.
//!
//! Lowering rules (snapshot — full coverage of the bench scenarios and
//! the game suite):
//!
//! - `Literal(Int|Float|Bool|Unit|Str)` → primitive consts / array.new_data.
//! - `Resolved { slot }` → `local.get slot`. Resolver assigns slots in
//!   declaration order (params first, bindings next), which matches
//!   wasm's local-indexing convention 1:1, so no remapping needed.
//! - `BinOp(Add|Sub|Mul|Div, Int, Int)` → `i64.{add,sub,mul,div_s}`,
//!   F64 variants for Float.
//! - `BinOp(<comparison>, ..)` → typed `eq/ne/lt/gt/le/ge` per operand
//!   wasm type.
//! - `FnCall(Ident, args)` → `call $idx` after pushing args left-to-right.
//! - `Stmt::Binding` → emit value, then `local.set slot` where slot
//!   is the next-available counter (same convention as resolver).
//!
//! Step 3 of the 0.16 typed-ABI refactor deleted the parallel ad-hoc
//! inference layer that lived in `body/infer.rs` + `body/slots.rs`.
//! Every emit/slot site now reads `Spanned::ty()` directly via the
//! readers in `body/infer.rs` (`aver_type_of`, `aver_type_str_of`,
//! `wasm_type_of`). Missing `ty()` panics — that's a typecheck or
//! synthesizer bug, not a recoverable codegen condition.

use std::collections::HashMap;

use super::types::TypeRegistry;

use crate::ir::SymbolTable;
use crate::types::Type;

mod builtins;
mod builtins_wasip2;
mod emit;
pub(super) mod eq_helpers;
mod from_mir;
pub(super) mod hash_helpers;
mod infer;
pub(super) mod node_table;
mod slots;

pub(super) use emit::{emit_caller_fn_idx, emit_default_value, emit_string_literal_bytes};
pub(super) use from_mir::int_tree::{
    IntTreeReset, int_word_locals, record_literals as record_int_literals,
    set_allowed as set_int_trees_allowed, set_literal_pool as set_int_literal_pool,
    set_word_mul_fast,
};
pub(super) use from_mir::record_entry_locals as twin_record_entry_locals;
pub(super) use from_mir::twin::{
    entry_locals as twin_entry_locals, read_packed as twin_read_packed,
    set_calls as set_twin_calls, set_self as set_twin_self,
};
pub use from_mir::{CoverageReport, coverage_report};
pub(super) use from_mir::{
    PROOF_ONLY_BRANCH_PATH, emit_fn_body_via_mir, mark_int_words, take_unsupported_reason,
};
pub(super) use from_mir::{set_string_builders, set_string_literal_pool, string_builder_locals};
pub(super) use slots::SlotTable;

/// What `__eq_memo` and `__eq_scope` lower to (`eq_fns`): the lookup,
/// insert and drop of the table of remembered pairs, and the global that
/// counts the nodes the scopes under way have compared.
#[derive(Clone, Copy, Debug)]
pub(super) struct EqMemo {
    pub(super) lookup: u32,
    pub(super) insert: u32,
    pub(super) drop_all: u32,
    pub(super) steps: u32,
    pub(super) seen: u32,
}

/// Maps fn identity → wasm fn index + return type. Built once per
/// module in `module::emit_module_with`. PR 9.3c keyed dispatch by
/// stable [`crate::ir::FnId`] (mirror of the FnKey-based
/// `CodegenContext::resolve_fn_def` from PR 9.3a); pre-9.3c this
/// field was `by_name: HashMap<String, FnEntry>`, which happened to
/// work post-flatten only because every dep fn carried a module
/// prefix in its name.
#[derive(Default)]
pub(super) struct FnMap {
    /// FnId → wasm fn entry. `Call(Fn(id))` and the
    /// `ResolvedExpr::TailCall { target }` dispatch read this
    /// directly.
    pub(super) by_id: std::collections::HashMap<crate::ir::FnId, FnEntry>,
    /// Dotted builtin name → wasm fn index. Populated by
    /// `module::emit_module` from the `BuiltinRegistry` so call
    /// sites can `call $builtin_idx` for `String.fromInt` etc.
    pub(super) builtins: std::collections::HashMap<String, u32>,
    /// Dotted effect name → wasm fn index (host import). Populated
    /// from `EffectRegistry`. Imports occupy fn idx 0..K so these
    /// indices are always small.
    pub(super) effects: std::collections::HashMap<String, u32>,
    /// Per-instantiation `Map<K, V>` helpers (empty / set / get / len).
    /// Key is the canonical `Map<K,V>` Aver string. Body emit looks
    /// the canonical up by inferring the type of the map argument.
    pub(super) map_helpers: std::collections::HashMap<String, super::maps::MapKVHelpers>,
    /// Per-key hash/equality wrappers used by the Map helpers. Certification
    /// needs their exact indices to pin the complete lookup dependency cone.
    pub(super) map_key_helpers: std::collections::HashMap<String, super::maps::KeyHelpers>,
    /// Per-`List<T>` helpers (len / reverse). Key = canonical Aver
    /// string `List<T>`.
    pub(super) list_ops: std::collections::HashMap<String, super::lists::ListOps>,
    /// Proof-packed structural-refinement construct/project bridges, keyed by
    /// nominal type name.
    pub(super) packed_sequence_ops:
        std::collections::HashMap<String, super::packed_sequences::PackedSequenceOps>,
    /// Per-`List<T>` `Vector.fromList` helper (paired with the
    /// matching `Vector<T>` registered in the type registry).
    pub(super) vfl_ops: std::collections::HashMap<String, super::lists::VectorFromListOps>,
    /// Per-`Tuple<A,B>` `List.zip` helper. Registered when the
    /// surface code calls `List.zip` and all three lists exist
    /// in the registry.
    pub(super) zip_ops: std::collections::HashMap<String, u32>,
    /// Singleton `String.split` / `String.join` helpers (T=String).
    /// Registered when the surface code calls either.
    pub(super) string_split_ops: Option<super::lists::StringSplitOps>,
    /// Per-(record/sum) `__eq_<TypeName>` helpers used by `BinOp::Eq`
    /// / `BinOp::Neq` over nominal types. Key = bare type name.
    pub(super) eq_helpers: std::collections::HashMap<String, u32>,
    /// The table of remembered pairs the structural equality functions of
    /// the program use (`eq_fns`, `__eq_memo` / `__eq_scope`), when one of
    /// them walks a type that reaches itself.
    pub(super) eq_memo: Option<EqMemo>,
    /// Address-taken user fn name → dense funcref-table index (table 0).
    /// A `MirExpr::FnValue(name)` lowers to `i32.const <idx>`; a
    /// `Fn`-param call dispatches that index via `call_indirect`. Names
    /// absent here (builtins / variants / let-bound fn values with no
    /// table slot) fall back to the trap stub.
    pub(super) funcref_table: std::collections::HashMap<String, u32>,
    /// `fn_sig_key(params, results)` → pre-registered `call_indirect`
    /// functype index, one per distinct `Fn(..)` param signature. The
    /// body emitter recomputes the key via `EmitCtx::fn_param_fn_sig`
    /// and must hit the SAME entry the module-assembly registration
    /// recorded (both derive the key from `fn_sig_wasm` + `fn_sig_key`).
    pub(super) call_indirect_types: std::collections::HashMap<String, u32>,
    /// Set the first time a body emit resolves `__aint_cmp` / `__aint_eq` to
    /// put a `call` in front of it. Module assembly exports the two Int
    /// comparison helpers only when the emitted code really calls them — an
    /// export is a DCE root, so an unconditional one would keep the helper in
    /// every Int module. Interior mutability because `FnMap` is shared as `&`
    /// across the body pre-pass, the locals dry run and the real emit; the
    /// flags are monotonic, so the repeated passes agree by construction.
    pub(super) aint_cmp_called: std::cell::Cell<bool>,
    pub(super) aint_eq_called: std::cell::Cell<bool>,
    /// jasisz/aver#1329 — the job kinds this program declares, resolved
    /// against the emitted module. `None` when it declares none, which is
    /// every program that starts no job. A job kind is answered by the
    /// program, so it rides here rather than in `effects`: the call sites
    /// for `begin`, `take` and `Work.cancel` lower inline, on both wasm
    /// targets, and no import is involved.
    pub(super) jobs: Option<super::jobs::JobLowering>,
    /// The `(ref null $string)` global holding the reason the first
    /// `Run.fail` of this run gave, when the program calls `Run.fail` or
    /// `Run.failure`. `None` otherwise, so every other module keeps its bytes.
    pub(super) run_failure_global: Option<u32>,
    /// The five i64 globals the loop's waits are measured in, when the
    /// program reads `Run.lastTurn`. `None` otherwise, so every other module
    /// keeps its bytes. See `super::run_turn`.
    pub(super) run_turn_globals: Option<super::run_turn::RunTurnGlobals>,
    /// The twins of the user fns that have one (`super::twins`).
    pub(super) twins: std::collections::HashMap<crate::ir::FnId, super::twins::TwinEntry>,
}

impl FnMap {
    /// Resolve an `$AverInt` runtime helper by name, recording the two
    /// comparison helpers as called. The flag is a conservative signal, not an
    /// exact one, in both directions: a body that resolves a helper here and
    /// then falls back to a trap stub leaves the flag set for a `call` the
    /// module never ships, and the Int-literal match cascade in
    /// `pattern_match.rs` calls `__aint_eq` through a direct `builtins` lookup
    /// without raising it. Both misses are fail-closed for certification —
    /// the cascade only runs for bodies the plan producer left unplanned (so
    /// no claim can cite the role), and a plan that does cite `cmp`/`eq` raises
    /// the export through its own host-call nodes, not through this flag.
    pub(super) fn aint_helper_idx(&self, name: &str) -> Option<u32> {
        let idx = self.builtins.get(name).copied()?;
        match name {
            "__aint_cmp" => self.aint_cmp_called.set(true),
            "__aint_eq" => self.aint_eq_called.set(true),
            _ => {}
        }
        Some(idx)
    }

    /// Lookup a `List<T>` helper triple, falling back to the bare-name
    /// form when the canonical carries a module qualifier (`List<Mod.X>`
    /// → `List<X>`). Multi-module flatten can leave inner type strings
    /// in either form depending on whether the call site originated in
    /// the entry or a dep module.
    pub(super) fn list_ops_lookup(&self, canonical: &str) -> Option<&super::lists::ListOps> {
        if let Some(o) = self.list_ops.get(canonical) {
            return Some(o);
        }
        let bare = super::types::strip_inner_dotted_prefixes(canonical);
        if bare != canonical {
            self.list_ops.get(&bare)
        } else {
            None
        }
    }

    /// Exact-name lookup — no qualified→bare suffix fallback, mirroring
    /// `TypeRegistry::packed_sequence`. A bare-name fallback would route
    /// a collision-renamed dep type through an unrelated packed helper.
    /// The only extra keys are the flatten-derived identity-preserving
    /// aliases registered when the map is built in `module.rs`.
    pub(super) fn packed_sequence_ops_lookup(
        &self,
        type_name: &str,
    ) -> Option<super::packed_sequences::PackedSequenceOps> {
        self.packed_sequence_ops.get(type_name).copied()
    }

    pub(super) fn map_helpers_lookup(&self, canonical: &str) -> Option<&super::maps::MapKVHelpers> {
        if let Some(o) = self.map_helpers.get(canonical) {
            return Some(o);
        }
        let bare = super::types::strip_inner_dotted_prefixes(canonical);
        if bare != canonical {
            self.map_helpers.get(&bare)
        } else {
            None
        }
    }

    pub(super) fn vfl_ops_lookup(
        &self,
        canonical: &str,
    ) -> Option<&super::lists::VectorFromListOps> {
        if let Some(o) = self.vfl_ops.get(canonical) {
            return Some(o);
        }
        let bare = super::types::strip_inner_dotted_prefixes(canonical);
        if bare != canonical {
            self.vfl_ops.get(&bare)
        } else {
            None
        }
    }

    pub(super) fn zip_ops_lookup(&self, canonical: &str) -> Option<u32> {
        // A nested element type arrives as `Type::display` spells it,
        // `Tuple<Int, Bool>`; the helpers are keyed whitespace-free.
        let canonical = super::types::normalize_compound(canonical);
        if let Some(&o) = self.zip_ops.get(&canonical) {
            return Some(o);
        }
        let bare = super::types::strip_inner_dotted_prefixes(&canonical);
        if bare != canonical {
            self.zip_ops.get(&bare).copied()
        } else {
            None
        }
    }
}

#[derive(Clone)]
pub(super) struct FnEntry {
    pub(super) wasm_idx: u32,
    /// Kept for symmetry with the other backends' fn-table entries —
    /// wasm-gc emit reads return type from `fd.return_type` directly
    /// today, but the slot stays so the JSON-shaped `FnMap` consumed
    /// by `--explain-passes` retains the field.
    #[allow(dead_code)]
    pub(super) return_type: String,
}

/// Lazy-populated registry of caller_fn names actually emitted by the
/// codegen. Replaces the AST walker `fn_body_emits_effect_call` from
/// 0.16.2 — every site that calls `emit_caller_fn_idx` registers the
/// fn name here on demand, so the wasm output's caller-fn name table
/// contains exactly the fns whose bodies emit a caller_fn slot. Zero
/// false positives, zero rozjazdy walker↔codegen.
#[derive(Default)]
pub(super) struct CallerFnCollector {
    /// Aver fn name → idx in the exported caller-fn table (0..N).
    pub(super) idx_by_name: HashMap<String, u32>,
    /// Insertion order — the host walks `__caller_fn_name(0..N)` and
    /// the i-th entry must match `names[i]`.
    pub(super) names: Vec<String>,
}

impl CallerFnCollector {
    /// Get-or-insert a name, returning the i32 idx the codegen emits
    /// at the call site. New names land at the end of `names`.
    pub(super) fn register(&mut self, name: &str) -> u32 {
        if let Some(&i) = self.idx_by_name.get(name) {
            return i;
        }
        let i = self.names.len() as u32;
        self.names.push(name.to_string());
        self.idx_by_name.insert(name.to_string(), i);
        i
    }
}

/// Per-fn lowering context — read-only state every emit fn needs.
pub(super) struct EmitCtx<'a> {
    pub(super) fn_map: &'a FnMap,
    pub(super) self_wasm_idx: u32,
    pub(super) self_fn_name: &'a str,
    pub(super) return_type: &'a str,
    pub(super) registry: &'a TypeRegistry,
    /// Shared resolver symbol table — used by emit-site dispatch to
    /// turn a `ResolvedCallee::Fn(FnId)` / `ResolvedCtor::User { type_id, .. }`
    /// back into the canonical name the wasm fn-map / variant registry
    /// is keyed by. Phase E PR 9.1 threaded this in so the migration
    /// could read identity off the resolved AST directly instead of
    /// re-deriving from source strings.
    pub(super) symbol_table: &'a SymbolTable,
    /// Resolver's local-name → slot map for the current fn. `None`
    /// when the fn was emitted without `resolution` populated (the
    /// pipeline always populates it for production paths; tests may
    /// pre-resolve manually).
    pub(super) resolution: Option<&'a crate::ast::FnResolution>,
    /// Per-slot alias-proneness for the current fn, indexed by slot.
    /// On the `ResolvedExpr` path this mirrors `resolution.aliased_slots`;
    /// on the MIR path it is sourced from `MirFn::aliased_slots`, so the
    /// owned-mutate fast path reads its gate off MIR rather than reaching
    /// back into the AST `FnResolution` side-channel. `is_aliased_slot`
    /// reads this; an out-of-range slot is `true` (no verdict → treated
    /// as aliased, so the mutation copies — see its doc, #950).
    pub(super) aliased_slots: &'a [bool],
    /// Per-slot / per-param Int representation for the current fn (ETAP-2
    /// SLICE 2a). Sourced from `MirFn::repr` (mirror of `aliased_slots`).
    /// Default-empty on the un-rewritten wasm-gc MIR, so `slot_is_bare` /
    /// `param_is_bare` / `bare_return` all answer "boxed" — the per-slot
    /// unboxing seam is installed but inert until 2b wires the rewrite.
    #[allow(dead_code)]
    pub(super) repr: &'a crate::ir::mir::MirFnRepr,
    /// Param name → resolved aver type. The typed-AST refactor (Step 3)
    /// made the *type* portion redundant for emit, but the param list is
    /// still the source of truth for "is this name a param?" (used by
    /// `fn_param_fn_sig` to look up `Fn`-typed param call sites).
    pub(super) params: &'a [(String, Type)],
    /// Effect canonical name → wasm fn idx. Body emit reaches into
    /// this for the structural-scope markers around `?!` /
    /// `!` (`__record_enter_group`, `__record_set_branch`,
    /// `__record_exit_group`). Empty when the program declares no
    /// independent product anywhere — discovery only registers the
    /// three host imports if it sees one.
    pub(super) effect_idx_lookup: &'a HashMap<String, u32>,
    /// Lazy collector for caller_fn names. `emit_caller_fn_idx`
    /// registers the current fn name here on each effect call site;
    /// the eventual `__caller_fn_name(idx)` body and data segments
    /// are emitted from `names` after every fn body has been
    /// produced.
    pub(super) caller_fn_collector: &'a std::cell::RefCell<CallerFnCollector>,
    /// `Some(...)` when the wasm-gc emitter was invoked under
    /// `TargetMode::Wasip2` AND the program registers at least one
    /// of `Console.print` / `Console.error` / `Console.warn`. Carries
    /// the fn / global / helper indices the call-site lowering needs
    /// to emit canonical-ABI imports of `wasi:cli/{stdout,stderr}`
    /// and `wasi:io/streams.[method]output-stream.blocking-write-and-
    /// flush`. Phase 1.2b1.5.
    pub(super) wasip2_lowering: Option<&'a Wasip2Lowering>,
    /// Interned built-in fn names from the
    /// [`crate::ir::mir::MirProgram`] driving the MIR body emitter, so
    /// `MirCallee::Builtin(BuiltinId)` resolves to its dotted name
    /// (`program.builtins[id]`). `None` on the `ResolvedExpr` emit
    /// path, which never reads it (it carries the dotted name inline).
    pub(super) mir_builtins: Option<&'a [String]>,
    /// ETAP-2 SLICE 2b: the rewritten [`crate::ir::mir::MirProgram`] driving
    /// the MIR body emitter, so a `Call(Fn(target))` / `TailCall` site can
    /// read the CALLEE's `repr.bare_params` / `bare_return` — the current
    /// fn's own `repr` (above) only describes ITS slots/params/return. A
    /// call arg at a bare callee param must be emitted as a raw `i64`; a
    /// bare-returning callee leaves an `i64` on the stack. `None` on the
    /// `ResolvedExpr` emit path (which never reaches a bare callee — the
    /// gate is MIR-only). Default-to-boxed for an absent callee — fail-closed.
    pub(super) mir_program: Option<&'a crate::ir::mir::MirProgram>,
    /// ETAP-2 SLICE 2b: `true` while emitting an `Int`-typed value in a RAW
    /// (`i64`) result context — set ONLY by the bare-return tail emitter
    /// (`emit_mir_bare_tail`) around the value/branch/arm tails of a fn whose
    /// `repr.bare_return` holds. Read by the `Match` / `IfThenElse` block-type
    /// selection (a raw result declares an `i64` block, not `$AverInt`) and by
    /// the `Int`-literal arm (a raw context emits `i64.const`, not
    /// `__aint_from_i64`). A `Cell` so the recursive emitter can save/restore
    /// it around a sub-context without rethreading every arm-emit signature;
    /// it is RESET to `false` whenever the emitter descends into a non-tail
    /// value position (a `Match` subject, a call arg, an `IfThenElse` cond), so
    /// it only ever colours genuine tail positions. Default `false` (boxed).
    pub(super) int_result_raw: std::cell::Cell<bool>,
}

/// Concrete fn / global / helper indices the wasip2 call-site
/// lowering reads. Built once per module in `module.rs` after the
/// import section / globals section / bridge fn indices have been
/// allocated, then handed to every `emit_fn_body` call as a
/// borrowed reference. Each `Option<...>` field is populated when
/// at least one effect that needs it is registered.
pub(super) struct Wasip2Lowering {
    /// Program-defined capability operations lowered through generated
    /// WIT imports. The key is the canonical Aver operation name.
    pub(super) capability_calls: HashMap<String, CapabilityWitCallLowering>,
    // ── Phase 1.2b1.5: Console.{print, error, warn} ─────────────
    /// `wasi:cli/stdout.get-stdout` imported wasm fn idx.
    pub(super) get_stdout_fn_idx: Option<u32>,
    /// `wasi:cli/stderr.get-stderr` imported wasm fn idx.
    pub(super) get_stderr_fn_idx: Option<u32>,
    /// `wasi:io/streams.[method]output-stream.blocking-write-and-flush`
    /// imported wasm fn idx. `Some(...)` when any `Console.*` is
    /// registered; `None` otherwise.
    pub(super) blocking_write_fn_idx: Option<u32>,
    /// Mutable i32 global caching the stdout `output-stream` resource
    /// handle. Initial value `-1` ("not yet resolved").
    pub(super) stdout_handle_global: Option<u32>,
    /// Same shape for stderr.
    pub(super) stderr_handle_global: Option<u32>,
    /// `__rt_string_to_lm` helper wasm fn idx. Reused from the
    /// existing JS-bridge helper machinery — on wasip2 it stays
    /// internal (not exported) and copies utf-8 bytes from the
    /// Aver `(ref null $string)` to LM[0..len]. `Some(...)` when
    /// any string-marshalling effect (i.e., `Console.*`) is wired.
    pub(super) str_to_lm_fn_idx: Option<u32>,
    /// `__rt_println_to_lm` helper wasm fn idx. Same shape as
    /// `str_to_lm_fn_idx` but also writes `'\n'` at LM[len] before
    /// returning `len + 1`. Allocated alongside the JS-bridge
    /// helpers when any string-marshalling effect is wired; used
    /// only by `Console.print` / `Console.error` / `Console.warn`
    /// on `--target wasip2` to honour the VM and AverBridge
    /// `Console.* == println!` semantic at the bridge layer.
    pub(super) println_to_lm_fn_idx: Option<u32>,

    // ── Phase 1.4: Time.unixMs / Random.{int, float} ───────────
    /// `wasi:clocks/wall-clock.now` imported wasm fn idx.
    /// `Some(...)` when `Time.unixMs` is registered.
    pub(super) clocks_now_fn_idx: Option<u32>,
    /// `wasi:clocks/monotonic-clock.now` imported wasm fn idx. `Some(...)`
    /// only when the program reads `Run.lastTurn`, whose loop marks its
    /// waits with it.
    pub(super) clocks_monotonic_now_fn_idx: Option<u32>,
    /// `wasi:random/random.get-random-u64` imported wasm fn idx.
    /// `Some(...)` when at least one of `Random.{int, float}` is
    /// registered (the same import drives both).
    pub(super) random_u64_fn_idx: Option<u32>,

    // ── Phase 1.3.2: Args.get + shared canonical-ABI decoders ──
    /// `wasi:cli/environment.get-arguments` imported wasm fn idx.
    /// `Some(...)` when `Args.get` is registered.
    pub(super) get_arguments_fn_idx: Option<u32>,
    /// `cabi_realloc` exported wasm fn idx — the bump-allocator
    /// helper from Phase 1.3.1. Required by every list-returning
    /// canonical-ABI import (host calls it to allocate the list
    /// payload + per-element bytes in guest memory). `Some(...)`
    /// when any wasip2 import is registered.
    pub(super) cabi_realloc_fn_idx: Option<u32>,
    /// `__rt_canonical_decode_list_string(retptr) -> List<String>`
    /// helper wasm fn idx. Walks the canonical-ABI lowered form
    /// `(list_ptr i32, list_len i32)` at retptr → Aver
    /// `List<String>` (cons cells + GC `(array i8)` strings).
    /// Shared across every list-returning effect: `Args.get`
    /// today, `Disk.listDir` (Phase 1.5), more later. Emitted
    /// once per module when any consumer is registered.
    pub(super) decode_list_string_fn_idx: Option<u32>,

    // ── Phase 1.3.3: Env.get ──────────────────────────────────
    /// `wasi:cli/environment.get-environment` imported wasm fn idx.
    /// `Some(...)` when `Env.get` is registered.
    pub(super) get_environment_fn_idx: Option<u32>,
    /// `__rt_canonical_env_lookup(retptr, key_ptr, key_len) ->
    /// Option<String>` helper wasm fn idx. Walks the canonical-ABI
    /// lowered `list<tuple<string, string>>` at retptr,
    /// linear-searches for an entry whose key matches the
    /// caller-supplied LM byte range, and materialises the canonical
    /// Option wrapper, preserving missing versus present-empty values.
    pub(super) env_get_lookup_fn_idx: Option<u32>,
    /// Phase 1.4b — `__rt_format_iso8601(secs i64, nanos i32) ->
    /// ref null $string` helper wasm fn idx. Pure-compute helper
    /// that turns the datetime returned by
    /// `wasi:clocks/wall-clock.now` into Aver's RFC3339-like
    /// `Time.now() -> String` value. Allocated whenever wasip2 +
    /// the clocks slot are wired (i.e. unconditionally with
    /// Time.unixMs); `wasm-opt -Oz` strips this when no source
    /// `Time.now` reaches the helper.
    pub(super) fmt_iso8601_fn_idx: Option<u32>,
    /// Phase 1.3.4 — `__rt_console_read_line() -> ref null
    /// $result_string_string` helper wasm fn idx. Loops 1-byte
    /// `wasi:io/streams.[method]input-stream.blocking-read` calls
    /// against the cached `wasi:cli/stdin.get-stdin` handle until
    /// `\n` or EOF, accumulates into a `cabi_realloc`-owned
    /// buffer, and returns `Result.Ok(line)` (or `Result.Err("EOF")`
    /// when the first read produces zero bytes).
    pub(super) console_read_line_fn_idx: Option<u32>,
    /// Phase 1.4c — `__rt_time_sleep(ms i64) -> ()` helper wasm
    /// fn idx. Wraps `wasi:clocks/monotonic-clock.subscribe-
    /// duration` + `wasi:io/poll.poll` + `[resource-drop]pollable`
    /// — the pollable is per-call, allocated and dropped inside
    /// the helper, so it never leaks to source-level Aver.
    pub(super) time_sleep_fn_idx: Option<u32>,
    /// Phase 1.5.1 — `__rt_disk_exists(path: ref string) -> i32`
    /// helper wasm fn idx. Lazy-fetches the first preopen
    /// descriptor (cached in the disk_preopen_handle global),
    /// marshals the path through `__rt_string_to_lm`, calls
    /// `wasi:filesystem/types.[method]descriptor.stat-at` and
    /// returns the boolean result tag (1 = exists, 0 = not).
    pub(super) disk_exists_fn_idx: Option<u32>,
    /// Phase 1.5.2 — `__rt_disk_read_text(path: ref string) ->
    /// ref null $result_string_string` helper wasm fn idx. Owns
    /// open-at + read-via-stream + blocking-read loop + per-call
    /// resource drops. Returns `Result.Ok(content)` on success,
    /// `Result.Err("…")` on any wasi failure (open / stream /
    /// read).
    pub(super) disk_read_text_fn_idx: Option<u32>,
    /// Phase 1.5.3 — `__rt_disk_write_text(path: ref string,
    /// content: ref string) -> ref null $result_unit_string`
    /// helper wasm fn idx. Owns open-at(create+truncate) +
    /// write-via-stream + blocking-write-and-flush + per-call
    /// resource drops.
    pub(super) disk_write_text_fn_idx: Option<u32>,
    /// Phase 1.5.5 — `__rt_disk_append_text(path, content) ->
    /// Result<Unit, String>`. Same body emitter as
    /// `__rt_disk_write_text` flipped to append mode (no
    /// truncate, append-via-stream instead of write-via-stream).
    pub(super) disk_append_text_fn_idx: Option<u32>,
    /// Whole-file binary Disk adapters reuse raw-octet filesystem helpers;
    /// positional reads and metadata size have dedicated WASI bindings.
    pub(super) disk_read_bytes_fn_idx: Option<u32>,
    pub(super) disk_read_bytes_at_fn_idx: Option<u32>,
    pub(super) disk_write_bytes_fn_idx: Option<u32>,
    pub(super) disk_append_bytes_fn_idx: Option<u32>,
    pub(super) disk_size_fn_idx: Option<u32>,
    /// Phase 1.5.4 — single-call wasi ops sharing
    /// `emit_disk_simple_path_op` (preopen + path marshalling +
    /// 4-byte retptr + tag check). One fn each per Aver effect
    /// since the wasi op fn idx + Err message differ.
    pub(super) disk_delete_fn_idx: Option<u32>,
    pub(super) disk_delete_dir_fn_idx: Option<u32>,
    pub(super) disk_make_dir_fn_idx: Option<u32>,
    /// `__rt_disk_sync(path: ref string) -> ref null
    /// $result_unit_string` helper wasm fn idx. Opens the path
    /// read-only (a file or a directory), calls
    /// `[method]descriptor.sync`, drops the descriptor.
    pub(super) disk_sync_fn_idx: Option<u32>,
    /// Phase 1.5.6 — `__rt_disk_list_dir(path: ref string) ->
    /// ref null $result_list_string_string` helper wasm fn idx.
    /// Owns open-at(directory) + read-directory + entry-iteration
    /// loop + drops; cons-builds a `List<String>` of entry names.
    pub(super) disk_list_dir_fn_idx: Option<u32>,
    /// Phase 2.0 — `__rt_http_get(url: ref string) -> ref
    /// Result<Http.Response, String>` helper wasm fn idx. Owns
    /// the entire wasi:http/outgoing-handler.handle pipeline
    /// (URL parse, fields/request constructors, setters, handle,
    /// poll, future.get, status, consume, body.stream, drain,
    /// per-call resource drops, Http.Response build). `Some(...)`
    /// when `Http.get` is registered.
    pub(super) http_get_fn_idx: Option<u32>,

    /// Phase 4.2.x (0.20) — `__rt_tcp_connect(host: ref string,
    /// port: i64) -> ref Result<Tcp.Connection, String>` helper
    /// wasm fn idx. `Some(...)` when `Tcp.connect` is registered.
    /// Full body shipped in 4.2.2d: lazy network init + DNS
    /// resolve loop + first-IPv4 + create-tcp-socket + start/
    /// finish-connect + pool-slot allocation + record build.
    pub(super) tcp_connect_fn_idx: Option<u32>,
    /// Phase 4.3 (0.20) — `__rt_tcp_close(conn: ref Tcp.Connection)
    /// -> ref Result<Unit, String>` helper wasm fn idx. Drops the
    /// per-slot streams + shuts down + drops the socket + marks
    /// the slot free. Idempotent on already-closed slots.
    pub(super) tcp_close_fn_idx: Option<u32>,
    /// Phase 4.4a (0.20) — `__rt_tcp_write_line(conn, line) ->
    /// ref Result<Unit, String>` helper wasm fn idx. Marshals
    /// `line + "\n"` into LM and chunked-writes through the
    /// slot's out-stream.
    pub(super) tcp_write_line_fn_idx: Option<u32>,
    /// `__rt_tcp_write_bytes(conn, payload) -> ref Result<Unit, String>`.
    /// Payload remains the nominal `Bytes` ref until the native helper
    /// materialises its private list carrier into linear memory.
    pub(super) tcp_write_bytes_fn_idx: Option<u32>,
    /// `__rt_tcp_write_now(conn, payload) -> ref Result<Int, String>`: the
    /// non-blocking write returning the accepted byte count.
    pub(super) tcp_write_now_fn_idx: Option<u32>,
    /// Phase 4.4b (0.20) — `__rt_tcp_read_line(conn) -> ref
    /// Result<String, String>` helper wasm fn idx. Loops 1-byte
    /// blocking-read against slot.in_stream, terminates on '\n',
    /// EOF, or stream-error.
    pub(super) tcp_read_line_fn_idx: Option<u32>,
    /// `__rt_tcp_read_bytes(conn, count) -> ref Result<Bytes, String>`.
    /// Count is passed as the nominal AverInt carrier so range failures stay
    /// catchable on the native WASI path.
    pub(super) tcp_read_bytes_fn_idx: Option<u32>,
    /// `__rt_tcp_read_some(conn, maxBytes) -> ref Result<Bytes, String>`.
    pub(super) tcp_read_some_fn_idx: Option<u32>,
    /// `__rt_tcp_read_now(conn, maxBytes) -> ref Result<Option<Bytes>, String>`.
    pub(super) tcp_read_now_fn_idx: Option<u32>,
    /// `__rt_tcp_poll(Map<Int, Socket>, timeoutMs) ->
    /// ref Result<List<Int>, String>`.
    pub(super) tcp_poll_fn_idx: Option<u32>,
    /// jasisz/aver#1329 — `__rt_wait_poll`, the one wait of a turn. The same
    /// helper shape as the socket poll, over `Map<Int, Wait.Item>`.
    pub(super) wait_poll_fn_idx: Option<u32>,
    /// Phase 4.5a (0.20) — `__rt_tcp_send(host, port, data) ->
    /// ref Result<String, String>` helper wasm fn idx. One-shot
    /// orchestrator: connect + writeLine + readLine + close.
    pub(super) tcp_send_fn_idx: Option<u32>,
    /// `__rt_tcp_send_bytes(host, port, data) ->
    /// ref Result<Bytes, String>` helper wasm fn idx. Uses the
    /// same ephemeral socket pipeline as `Tcp.send`, with raw-byte
    /// list marshalling in both directions.
    pub(super) tcp_send_bytes_fn_idx: Option<u32>,
    /// Phase 4.5b (0.20) — `__rt_tcp_ping(host, port) -> ref
    /// Result<Unit, String>` helper wasm fn idx. Light connect +
    /// close wrapper; no in-line 1s timeout for v1.
    pub(super) tcp_ping_fn_idx: Option<u32>,

    // ── Phase 4 (0.20) — TCP pool globals + GC type slots. ─────
    //
    // All five fields are write-only on Phase 4.1b; the connect /
    // close / write / read / send / ping emitters in Phase 4.2+
    // are the readers. `#[allow(dead_code)]` until then so the
    // wireup commit can land without a warning.
    /// `wasi:sockets/instance-network.instance-network` handle
    /// cache. `Some(...)` whenever the TCP slot for instance-network
    /// is registered (any Tcp.* effect that needs a connect path).
    /// -1 sentinel = "not yet fetched"; the helper calls
    /// `instance-network()` once on first use and stores the
    /// resulting handle here.
    #[allow(dead_code)]
    pub(super) network_handle_global: Option<u32>,
    /// `tcp_pool: ref null $tcp_pool` global. `Some(...)` whenever
    /// any Tcp.* effect is declared. Initialised to null; the
    /// connect helper lazy-allocates an `array.new_default $tcp_pool 256`
    /// on first call.
    #[allow(dead_code)]
    pub(super) tcp_pool_global: Option<u32>,
    /// `tcp_next_id: i32 = 0` global. Bumps after each successful
    /// `Tcp.connect`. Modulo `tcp_pool` capacity gives the slot
    /// index; the resulting `"tcp-{idx}"` string is stored in the
    /// returned `Tcp.Connection.id` field for cross-backend
    /// portability.
    #[allow(dead_code)]
    pub(super) tcp_next_id_global: Option<u32>,
    /// `$tcp_slot` wasm-gc type idx — the 4-field struct each pool
    /// entry stores. `Some(...)` when `tcp_pool_global` is.
    #[allow(dead_code)]
    pub(super) tcp_slot_type_idx: Option<u32>,
    /// `$tcp_pool` wasm-gc type idx — `(array (mut $tcp_slot))`.
    /// `Some(...)` when `tcp_pool_global` is.
    #[allow(dead_code)]
    pub(super) tcp_pool_type_idx: Option<u32>,
}

#[derive(Debug, Clone)]
pub(super) struct CapabilityWitCallLowering {
    pub(super) helper_fn_idx: u32,
    pub(super) params: Vec<crate::codegen::wasip2::CapabilityWitParameterPlan>,
    pub(super) result: crate::codegen::wasip2::CapabilityWitType,
}

impl<'a> EmitCtx<'a> {
    /// Look up a local-name → wasm slot. Resolver slots are 1:1 with
    /// wasm local indices.
    pub(super) fn self_local_slot(&self, name: &str) -> Option<u32> {
        self.resolution
            .as_ref()
            .and_then(|r| r.local_slots.get(name).copied())
            .map(|s| s as u32)
    }

    /// Whether `slot` is flagged as alias-prone by `ir::alias`. Backends
    /// that want to skip clone-on-write must check this first. A slot
    /// OUTSIDE the table (empty table, synthetic MIR temps past the
    /// resolver's count) reads as ALIASED: no verdict is not the same
    /// thing as "proven unshared", and treating it as clean is exactly
    /// how #950 mutated a map-held vector in place — the post-flatten
    /// re-resolve had re-stamped `aliased_slots` with a default table,
    /// and every container-read local sailed through. Missing evidence
    /// now costs the fast path, never soundness. Reads the
    /// `aliased_slots` field, which is `MirFn`-sourced on the MIR path
    /// (the resolver bits, cloned at lowering). Read by the MIR
    /// emitter's `mir_arg_uniquely_owned` (from_mir/builtins.rs), which
    /// is the only caller now that the `ResolvedExpr` walker is gone.
    pub(super) fn is_aliased_slot(&self, slot: u16) -> bool {
        self.aliased_slots
            .get(slot as usize)
            .copied()
            .unwrap_or(true)
    }

    /// `fn_sig_key` for the `Fn(..)` param named `name`, used to look up
    /// the pre-registered `call_indirect` functype at a `LocalSlot`
    /// call site. Returns `None` when `name` is not a param or not a
    /// `Fn` type. Derives the key via the SAME `fn_sig_wasm` +
    /// `fn_sig_key` the module-assembly registration used, so the two
    /// keys agree exactly. `EmitCtx::params` carries each param's
    /// resolved `Type`; `registry` drives the type lowering.
    pub(super) fn fn_param_fn_sig(&self, name: &str) -> Option<String> {
        let (_, ty) = self.params.iter().find(|(n, _)| n == name)?;
        let Type::Fn(args, ret, _) = ty else {
            return None;
        };
        let (params, results) = super::types::fn_sig_wasm(args, ret, Some(self.registry)).ok()?;
        Some(super::types::fn_sig_key(&params, &results))
    }

    /// ETAP-2 SLICE 2b: is the value bound to wasm local `slot` a raw
    /// machine `i64` (the `bare_i64_rewrite` tagged it bare)? A `Local`
    /// read of such a slot leaves an `i64` on the stack; a read of a boxed
    /// slot leaves a `$AverInt` ref. The `LocalId` ↔ resolver slot ↔ wasm
    /// local index is 1:1 (`SlotTable::build_for_fn` keys the per-slot
    /// `ValType` off the same index). Default `false` (boxed) for slots
    /// outside the rewritten repr — fail-closed.
    pub(super) fn slot_is_bare(&self, slot: u32) -> bool {
        self.repr.slot_is_bare(crate::ir::mir::LocalId(slot))
    }

    /// ETAP-2 carrier-`i64`: does wasm local `slot` hold a BARE carrier whose
    /// `.value` projection reads a raw native `i64` (the registry already
    /// erased the carrier storage to i64, and the `bare_i64` analysis proved
    /// the read flows only into native arithmetic / a raw return)? When set,
    /// the `Project` emit SKIPS the `$AverInt` project bridge and yields the
    /// i64 directly. Default `false` for slots outside the rewritten repr —
    /// fail-closed (the project bridge runs, the `.value` lifts to `$AverInt`).
    pub(super) fn slot_is_bare_carrier(&self, slot: u32) -> bool {
        self.repr
            .slot_is_bare_carrier(crate::ir::mir::LocalId(slot))
    }

    /// ETAP-2 SLICE 2b: is param index `i` of the CALLEE `target` bare?
    /// Read from the callee's `MirFn::repr` (every fn's repr lives on the
    /// rewritten program). Default `false` (boxed) when the program is
    /// absent (`ResolvedExpr` path) or the callee is unknown — fail-closed,
    /// so a call arg only goes raw at a position the rewrite proved bare.
    pub(super) fn callee_param_is_bare(&self, target: crate::ir::FnId, i: usize) -> bool {
        self.mir_program
            .and_then(|p| p.fn_by_id(target))
            .is_some_and(|f| f.repr.param_is_bare(i))
    }
}
