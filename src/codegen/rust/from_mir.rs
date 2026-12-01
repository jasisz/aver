//! Rust backend: emit expressions from Core MIR.
//!
//! This is the SOLE Rust runtime codegen path. The HIR `ResolvedExpr`
//! walker was deleted in rust-on-MIR W6/Stage-3; the MIR walker here
//! owns all runtime codegen, the same deduplication MIR brought to the
//! VM (#339) and wasm-gc (#384): one semantic walker per construct lives
//! in MIR, and every backend reads from it instead of forking
//! `ResolvedExpr`.
//!
//! [`emit_mir_expr`] is the dispatcher; [`coverage_report`] measures how
//! much of a program it can render standalone. [`emit_mir_fn_body`] wraps
//! it into the full single-expr-plan body format, and
//! [`emit_mir_fn_body_routed`] is the production wire-up: it builds the
//! per-fn borrow policy and renders the body. A construct the walker
//! returns `None` for surfaces as a hard codegen diagnostic at the call
//! site (the only residual is the verify-only Oracle/trace shapes that
//! never built on the Rust backend).
//!
//! ## Covered constructs
//!
//! `Literal`, `Local`, `Neg`, `BinOp` (numeric ops, plus `Str` `+`
//! concat — the right side borrowed for `AverStr`'s `Add<&AverStr>` —
//! disambiguated from numeric add by the operands' type stamps),
//! `Call` (`Fn` / `Builtin` / `Intrinsic` / `LocalSlot` — the last a
//! first-class fn-pointer call `name(args…)`, post-#379 always a plain
//! fn-pointer since `Type::Fn` is param-only), `Return`, `TailCall`
//! (emitted as a plain call; the HIR self-TCO `continue` rewrite needs
//! `ectx`, so the wire-up's parity check is the safety net), `Try` (`?`),
//! `Tuple`, `List`, `MapLiteral`, `Let` (block-expr `{ let x = …; … }`),
//! `Project`, `RecordCreate` / `RecordUpdate`, `Construct` (built-in and
//! user ctors, including dep-module records resolved through
//! `module_prefixes`), `IfThenElse`, `IndependentProduct`, and `FnValue`
//! (a fn referenced as a value — the `StaticRef` shape).
//!
//! `Match` (Wave 2) — `MirExpr::Match` emits through [`emit_mir_match`],
//! mirroring HIR's `emit_match` / `emit_dispatch_table_match` /
//! `emit_list_match` selection byte-for-byte. The shared classifiers
//! (`classify_match_dispatch_plan_resolved` etc.) + `emit_pattern` +
//! the dispatch/list emitters are reused directly by translating each
//! `MirPattern` → `ResolvedPattern` and feeding a `body_for_arm`
//! closure that renders the matching arm's MIR body. Bool two-arm
//! matches never reach this arm — the MIR optimizer's `bool_match_to_if`
//! pass already rewrote them to `IfThenElse` (handled above).
//!
//! `InterpolatedStr` never reaches the walker — `interp_lower` lowers it
//! away before codegen runs. Every reachable MIR construct has a walker
//! arm; the only `None` cases are the verify-only Oracle/trace shapes
//! that never built on the Rust backend (they hard-error at the call
//! site).

use std::collections::{BTreeMap, HashMap, HashSet};

use crate::ast::{BinOp, Spanned, Type};
use crate::codegen::CodegenContext;
use crate::codegen::common::module_prefix_to_rust_path;
use crate::ir::hir::{
    BuiltinCtor, BuiltinIntrinsic, ResolvedCtor, ResolvedMatchArm, ResolvedPattern,
    classify_match_dispatch_plan_resolved,
};
use crate::ir::mir::{
    LocalId, MirCallee, MirCtor, MirExpr, MirLocal, MirMatch, MirPattern, MirProgram,
};
use crate::ir::{MatchDispatchPlan, SymbolTable};
use crate::types::checker::type_is_fully_concrete;

use super::emit_ctx::{is_copy_type, should_borrow_param};
use super::expr::{
    callee_borrow_mask, emit_dispatch_table_match, emit_list_match, emit_literal,
    emit_parallel_result_tuple_unwrap, emit_pattern_rebindings, emit_result_tuple_unwrap,
    emit_tuple_from_vars, explicit_binding_pattern, explicit_parameter_pattern, has_list_patterns,
    has_string_literal_patterns,
};
use super::ownership::{
    align_equality_operands, emits_direct_borrow, local_of, materialize_borrowed,
    materialize_owned, materialize_scoped_thread_capture, owned_read_clones, projection_moves,
    projection_root_local,
};
use super::pattern::{emit_pattern, emit_pattern_with_guard};
use super::syntax::{aver_name_to_rust, generated_ident};

mod int_tree;

/// Walker-side emit context. Holds the slice of the
/// `CodegenContext` the MIR-to-Rust walker reads — kept explicit
/// so future `CodegenContext` refactors don't ripple through the
/// walker, and so other backends (wasm-gc, wasip2) can introduce
/// their own emit-ctx structs without inheriting Rust-specific
/// fields.
///
/// Two distinct shapes share this struct:
///
/// - **coverage / test** (`for_test`): only `symbol_table` +
///   `module_prefixes` are populated; `codegen` is `None` and the
///   borrow fields are empty. The coverage walk only asks "does
///   this fn emit `Some`", so it never needs the borrow machinery
///   or the full `CodegenContext`.
/// - **production parity gate** (`for_fn`): carries the full
///   `&CodegenContext` plus the per-fn borrow policy
///   (`local_types` / `rc_wrapped` / `borrowed_params` /
///   `loop_carried_params` /
///   `current_module_scope`), recomputed from the `ResolvedFnDef`
///   the HIR walker uses. This is the slice of
///   [`super::emit_ctx::EmitCtx`] the covered arms need so their
///   clone / borrow / `Arc::new` decisions match HIR byte-for-byte.
#[derive(Clone, Copy)]
pub struct MirEmitCtx<'a> {
    pub symbol_table: &'a SymbolTable,
    pub module_prefixes: &'a HashSet<String>,
    /// Full codegen context — `Some` only on the production parity
    /// gate path. Shared-sum construction /
    /// `callee_borrow_mask` need it; the coverage walk leaves it
    /// `None` (no borrow decisions, just structural reach).
    pub codegen: Option<&'a CodegenContext>,
    /// Local variable types (fn params + let bindings) for
    /// copy-type elision. Empty on the coverage path.
    pub local_types: &'a HashMap<String, Type>,
    /// Mutual-TCO invariants, passed to the trampoline as `&T`.
    pub rc_wrapped: &'a HashSet<String>,
    /// Whether `rc_wrapped` params are represented as `&T`: true while
    /// emitting mutual-TCO trampoline arms. Equality uses it to align an
    /// owned operand with a borrowed invariant.
    pub rc_wrapped_are_borrowed_refs: bool,
    /// Params emitted as `&T` (borrow-by-default for non-Copy,
    /// non-Str params).
    pub borrowed_params: &'a HashSet<String>,
    /// The `Option` names among `borrowed_params` emitted as `Option<&T>`
    /// rather than `&Option<T>` (see [`super::lent_option`]).
    pub lent_options: &'a HashSet<String>,
    /// The `let` bindings a borrowing version's call serves (see
    /// [`lent_result_lookups`]).
    pub ret_bindings: &'a HashSet<String>,
    /// Self-TCO params whose identity rebind is elided for the tail call
    /// currently being emitted. Their source value remains live in the next
    /// loop iteration, so a syntactic `last_use` inside another tail-call
    /// argument is not a real move point. Owning positions clone these
    /// params; non-owning reads remain allocation-free.
    pub loop_carried_params: &'a HashSet<String>,
    /// Collection (`Vector`/`Map`) params whose `own_param` MIR fact proves
    /// every visible caller can provide an owned carrier (cleared
    /// `aliased_slots` bit). These emit owned-by-value (`mut p: T`, not `&T`)
    /// and move at a last-use read. A genuinely shared backing remains safe
    /// through the runtime COW gate; the linear case reaches it with one fewer
    /// handle and avoids the borrow+clone full-table copy. Disjoint from
    /// `borrowed_params` by construction.
    pub owned_params: &'a HashSet<String>,
    /// Owning module prefix for the fn whose body this ctx emits.
    pub current_module_scope: Option<&'a str>,
    /// Interned built-in fn names, indexed by `BuiltinId`
    /// (`MirProgram.builtins`). The `Call(Builtin(id))` arm resolves
    /// `id` → dotted name through this slice, mirroring wasm-gc's
    /// `ctx.mir_builtins`. Empty on the coverage / test path — a
    /// `BuiltinId` then resolves to nothing (`None` → HIR fallback),
    /// which is fine because that path only inspects `Some` vs `None`.
    pub mir_builtins: &'a [String],
    /// Per-`LocalId` bare-`i64` representation facts for the fn whose body
    /// this ctx emits — the Int "unboxing" analysis output. A slot proven
    /// `Bare` emits native `i64` (raw literal / raw arithmetic / `i64`
    /// param-return signature); every other slot keeps `aver_rt::AverInt`.
    /// Empty (all-`Boxed`) on the coverage / test / free-standing paths.
    /// SOUNDNESS: a slot is read here as `Bare` only when the analysis
    /// proved `raw_i64_eligible && !escapes`; a missing fact is `Boxed`.
    pub bare: &'a crate::ir::mir::FnBareFacts,
    /// Verify-case emission only: render `?` with a `map_err` that Debug-
    /// formats the error into a `String`. The generated `#[cfg(test)]` fn
    /// returns `Result<(), String>`, while generated fns error with
    /// whatever type the source declared (`AverStr` for `String`, a
    /// generated struct/enum for user error types) — none of which
    /// implement `From` into `String`, so a bare `?` fails E0277. Every
    /// generated error shape implements `Debug` (aver-rt value types and
    /// derived record/sum types), which makes the Debug-format conversion
    /// total. False everywhere except `emit_mir_verify_expr`.
    pub try_err_to_string: bool,
    /// Projection nodes (by address) that may move their field out of
    /// their root local — see [`crate::ir::mir::field_moves`]. A move
    /// happens only where the root local is also an owned Rust value.
    /// Empty on every path without per-fn facts.
    pub movable_projections: &'a HashSet<usize>,
    /// Field reads that take their field out of a record a call is then
    /// handed whole, by a callee that never reads the field
    /// (`field_moves::taken_projections`): `std::mem::take(&mut q.out)`.
    pub taken_fields: &'a HashSet<usize>,
    /// Locals some movable projection takes a field out of; see
    /// [`crate::ir::mir::field_moves::moved_roots`].
    pub moved_roots: &'a HashSet<crate::ir::mir::LocalId>,
    /// See [`crate::ir::mir::field_moves::moved_paths`].
    pub moved_paths: &'a [(usize, crate::ir::mir::LocalId, Vec<String>)],
    /// The `List.prepend` (by the address of its arguments) a list match's
    /// cons arm builds in the node it took apart (see [`list_reuse_target`]).
    pub list_slot: Option<usize>,
    /// The boxed records whose new field values are being emitted, each
    /// already bound under its own name (see [`emit_boxed_record_update`]).
    pub record_alias: Option<&'a RecordAlias<'a>>,
    /// The `Vector.set` (by its address) of a self-keeping set whose vector
    /// an enclosing `match Vector.get` already wrote, and the name it bound
    /// the written vector to (see [`emit_vector_take_match`]).
    pub taken_vector: Option<(usize, &'a str)>,
    /// The matches that read fields of a local before the call they match
    /// on (see [`crate::ir::mir::field_moves::early_moves`]).
    pub early_moves: &'a HashMap<usize, crate::ir::mir::field_moves::EarlyMove>,
    /// While such a match is emitted: the local its subject moves into the
    /// call, and the fields its arms read of it, each read already under a
    /// name of its own (see [`emit_early_move_match`]).
    pub early_move: Option<(LocalId, &'a [(String, String)])>,
    /// Elements a `match Vector.get(v, i)` lends out of a vector whose root
    /// local some arm hands on: the element's slot and name, and the root's
    /// slot (see [`lent_vector_get_in_wrapper`]). An arm that moves the root
    /// owns such an element first and borrows nothing out of it.
    pub lent_elements: &'a [(LocalId, String, LocalId)],
    /// The self-loop whose body this ctx emits, when it is one (see
    /// [`SelfLoop`]).
    pub self_loop: Option<&'a SelfLoop>,
    /// Locals a lent self-loop param takes as a borrow instead of a copy of
    /// its own: each is bound out of a match on that very param (by
    /// position), so the borrow lives as long as the param's current one
    /// (see [`LentRebind`]).
    pub lent_rebinds: &'a [(LocalId, usize, LentRebind)],
    /// The reuse tokens in scope, innermost first: the sum and the name of
    /// the token of each enclosing match arm that took the fields out of
    /// its subject's node (see [`takes_from_subject`]). A constructor of one
    /// of those sums builds its node in the first token that fits it
    /// (`aver_rt::thin::Thin::new_in`). Empty inside a branch of an
    /// independent product, which runs on its own thread.
    pub reuse_tokens: &'a [(crate::ir::TypeId, String)],
}

/// The self-loop being emitted: its fn, and the lent params the loop
/// rebinds, by name and position; each has a slot of its own
/// (`__hold{i}`) for a value a step computes.
pub struct SelfLoop {
    pub fn_id: crate::ir::FnId,
    pub held: Vec<(String, usize)>,
    /// The params the loop walks from a root it holds (see
    /// [`self_loop_roots`]), by name and position; the root is `__root{i}`.
    pub roots: Vec<(String, usize)>,
}

/// How a lent self-loop param takes a value bound out of its own current
/// value (see [`MirEmitCtx::lent_rebinds`]). A step that rebound the param
/// to such a value copied it into the param's slot and borrowed the slot:
/// one count up and one down per step, for a value the param already
/// borrowed.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum LentRebind {
    /// A part borrowed out of the matched value: the param becomes that
    /// borrow.
    Part,
    /// The rest of a matched list, an `aver_rt::ListRest`: the param becomes
    /// the borrow it lends, or borrows its slot where the rest is owned.
    ListRest,
}

/// A record place (`s`, `r.st`) an update of a boxed record has moved into
/// a binding of its own, so its new field values read the record there.
#[derive(Clone, Copy)]
pub struct RecordAlias<'a> {
    place: &'a MirExpr,
    name: &'a str,
    depth: usize,
    outer: Option<&'a RecordAlias<'a>>,
}

impl<'a> MirEmitCtx<'a> {
    /// Construct a minimal walker ctx for the coverage walk /
    /// tests. Caller supplies a hand-built symbol table;
    /// `module_prefixes` defaults to the caller's owned empty set
    /// (or a populated one when the test needs to exercise
    /// module-scoped name resolution). No `CodegenContext`, no
    /// borrow policy — the covered arms emit conservative output
    /// (no clone / borrow / `Arc::new`), which is fine because the
    /// coverage walk only inspects `Some` vs `None`.
    pub fn for_test(symbol_table: &'a SymbolTable, module_prefixes: &'a HashSet<String>) -> Self {
        static EMPTY_TYPES: std::sync::OnceLock<HashMap<String, Type>> = std::sync::OnceLock::new();
        static EMPTY_SET: std::sync::OnceLock<HashSet<String>> = std::sync::OnceLock::new();
        Self {
            symbol_table,
            module_prefixes,
            codegen: None,
            local_types: EMPTY_TYPES.get_or_init(HashMap::new),
            rc_wrapped: EMPTY_SET.get_or_init(HashSet::new),
            rc_wrapped_are_borrowed_refs: false,
            borrowed_params: EMPTY_SET.get_or_init(HashSet::new),
            lent_options: EMPTY_SET.get_or_init(HashSet::new),
            ret_bindings: EMPTY_SET.get_or_init(HashSet::new),
            loop_carried_params: EMPTY_SET.get_or_init(HashSet::new),
            owned_params: EMPTY_SET.get_or_init(HashSet::new),
            current_module_scope: None,
            // No builtin table on the coverage path: `Call(Builtin)`
            // resolves to `None` and the fn reports as HIR-fallback,
            // matching the pre-Wave-3a coverage walk's reach.
            mir_builtins: &[],
            bare: empty_bare_facts(),
            try_err_to_string: false,
            movable_projections: empty_addr_set(),
            taken_fields: empty_addr_set(),
            moved_roots: empty_slot_set(),
            moved_paths: &[],
            list_slot: None,
            record_alias: None,
            taken_vector: None,
            early_moves: empty_early_moves(),
            early_move: None,
            lent_elements: &[],
            self_loop: None,
            lent_rebinds: &[],
            reuse_tokens: &[],
        }
    }

    /// Construct a **program-level** walker ctx for free-standing
    /// expressions that belong to no `ResolvedFnDef` — verify cases
    /// (this wave) and, next wave, `main` / top-level statements. The
    /// MIR mirror of `EmitCtx::empty()`: carries the full
    /// `&CodegenContext` (so ctor boxing / `callee_borrow_mask` / match
    /// emission work, unlike the coverage `for_test` path which leaves
    /// `codegen` `None`), but with an **empty per-fn policy** — no
    /// params, no locals, nothing borrowed-by-default. Every name a
    /// covered arm sees is treated owned / non-Copy, exactly as
    /// `EmitCtx::empty()` does for the HIR walker on these same
    /// free-standing exprs.
    ///
    /// Shared infra: both the verify wire-up and the next-wave
    /// main/top-stmt wire-up build their `MirEmitCtx` from here, so the
    /// "no-anchor" emit policy lives in one place.
    ///
    /// `mir_builtins` is passed explicitly rather than read off
    /// `ctx.mir_program`: free-standing exprs are lowered against a
    /// *clone* of the entry program (so builtin / instantiation table
    /// growth stays local), and `Call(Builtin(id))` must resolve `id`
    /// through that grown clone's table — not the entry program's,
    /// which may lack a builtin the lowering just interned. The caller
    /// owns the clone and lends its `builtins` slice here.
    pub(super) fn program_level(
        ctx: &'a CodegenContext,
        policy: &'a MirFnEmitPolicy,
        mir_builtins: &'a [String],
    ) -> Self {
        Self {
            symbol_table: &ctx.symbol_table,
            module_prefixes: &ctx.module_prefixes,
            codegen: Some(ctx),
            local_types: &policy.local_types,
            rc_wrapped: &policy.rc_wrapped,
            rc_wrapped_are_borrowed_refs: false,
            borrowed_params: &policy.borrowed_params,
            lent_options: &policy.lent_options,
            ret_bindings: &policy.ret_bindings,
            loop_carried_params: empty_string_set(),
            owned_params: &policy.owned_params,
            current_module_scope: policy.current_module_scope.as_deref(),
            mir_builtins,
            bare: &policy.bare,
            try_err_to_string: false,
            movable_projections: &policy.movable_projections,
            taken_fields: &policy.taken_fields,
            moved_roots: &policy.moved_roots,
            moved_paths: &policy.moved_paths,
            list_slot: None,
            record_alias: None,
            taken_vector: None,
            early_moves: &policy.early_moves,
            early_move: None,
            lent_elements: &[],
            self_loop: None,
            lent_rebinds: &[],
            reuse_tokens: &[],
        }
    }

    /// Construct a borrow-aware walker ctx for the production
    /// parity gate. `policy` is the [`MirFnEmitPolicy`] recomputed
    /// per-fn from the `ResolvedFnDef` (the same inputs
    /// `build_fn_ectx_from_resolved` feeds the HIR walker), and
    /// `ctx` is the full codegen context the borrow helpers query.
    pub(super) fn for_fn(ctx: &'a CodegenContext, policy: &'a MirFnEmitPolicy) -> Self {
        Self {
            symbol_table: &ctx.symbol_table,
            module_prefixes: &ctx.module_prefixes,
            codegen: Some(ctx),
            local_types: &policy.local_types,
            rc_wrapped: &policy.rc_wrapped,
            rc_wrapped_are_borrowed_refs: false,
            borrowed_params: &policy.borrowed_params,
            lent_options: &policy.lent_options,
            ret_bindings: &policy.ret_bindings,
            loop_carried_params: empty_string_set(),
            owned_params: &policy.owned_params,
            current_module_scope: policy.current_module_scope.as_deref(),
            // The builtin table the parity gate already built into the
            // `CodegenContext`. `Call(Builtin(id))` resolves `id`
            // through it; if the ctx carries no MIR program (it always
            // does on the gate path, but be defensive) builtins just
            // won't resolve → HIR fallback.
            mir_builtins: ctx
                .mir_program
                .as_ref()
                .map(|p| p.builtins.as_slice())
                .unwrap_or(&[]),
            bare: &policy.bare,
            try_err_to_string: false,
            movable_projections: &policy.movable_projections,
            taken_fields: &policy.taken_fields,
            moved_roots: &policy.moved_roots,
            moved_paths: &policy.moved_paths,
            list_slot: None,
            record_alias: None,
            taken_vector: None,
            early_moves: &policy.early_moves,
            early_move: None,
            lent_elements: &[],
            self_loop: None,
            lent_rebinds: &[],
            reuse_tokens: &[],
        }
    }

    /// Is this local a Copy type in Rust (i64 / f64 / bool / ())?
    fn is_copy(&self, name: &str) -> bool {
        self.local_types.get(name).is_some_and(is_copy_type)
    }

    fn is_rc_wrapped(&self, name: &str) -> bool {
        self.rc_wrapped.contains(name)
    }

    fn is_borrowed_param(&self, name: &str) -> bool {
        self.borrowed_params.contains(name)
    }

    fn is_loop_carried_param(&self, name: &str) -> bool {
        self.loop_carried_params.contains(name)
    }

    pub(super) fn is_owned_param(&self, name: &str) -> bool {
        self.owned_params.contains(name)
    }
}

fn empty_slot_set() -> &'static HashSet<crate::ir::mir::LocalId> {
    static EMPTY: std::sync::OnceLock<HashSet<crate::ir::mir::LocalId>> =
        std::sync::OnceLock::new();
    EMPTY.get_or_init(HashSet::new)
}

fn empty_early_moves() -> &'static HashMap<usize, crate::ir::mir::field_moves::EarlyMove> {
    static EMPTY: std::sync::OnceLock<HashMap<usize, crate::ir::mir::field_moves::EarlyMove>> =
        std::sync::OnceLock::new();
    EMPTY.get_or_init(HashMap::new)
}

fn empty_addr_set() -> &'static HashSet<usize> {
    static EMPTY: std::sync::OnceLock<HashSet<usize>> = std::sync::OnceLock::new();
    EMPTY.get_or_init(HashSet::new)
}

fn empty_string_set() -> &'static HashSet<String> {
    static EMPTY: std::sync::OnceLock<HashSet<String>> = std::sync::OnceLock::new();
    EMPTY.get_or_init(HashSet::new)
}

/// A shared empty `FnBareFacts` (all-`Boxed`) for the coverage / test /
/// free-standing emit paths that have no per-fn unboxing facts. Returning
/// a `'static` reference keeps `MirEmitCtx` `Copy`.
fn empty_bare_facts() -> &'static crate::ir::mir::FnBareFacts {
    static EMPTY: std::sync::OnceLock<crate::ir::mir::FnBareFacts> = std::sync::OnceLock::new();
    EMPTY.get_or_init(crate::ir::mir::FnBareFacts::default)
}

/// Does `expr` evaluate to a provably-bare `i64` value (so it may be
/// emitted with native integer arithmetic rather than `AverInt` methods)?
///
/// - A `Local` whose slot the analysis proved `Bare`.
/// - An `Int` literal (an exact constant — always representable as `i64`
///   in a bare arithmetic context).
/// - A `Neg` / `Add` / `Sub` / `Mul` over bare operands WHOSE RESULT
///   INTERVAL provably fits `i64` (a tree like `n + i64::MAX` whose operands
///   are each bare but whose result leaves `i64` is NOT bare — emitting raw
///   `i64` there would silently wrap with `overflow-checks = false`).
///
/// SINGLE SOURCE OF TRUTH: this is a thin delegate to
/// [`crate::ir::mir::FnBareFacts::expr_is_bare_i64`] — the SAME interval-
/// checked predicate the analysis's `tail_value_is_bare` uses — so codegen
/// never re-decides bareness structurally and can never disagree with the
/// analysis that drove the signature.
///
/// Fail-closed: any other shape (a boxed `Local`, a call result, a
/// non-Int operand, an overflowing compound) is NOT bare, so the emit
/// keeps `AverInt`.
fn mir_expr_is_bare_i64(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> bool {
    // A value the rewrite narrowed renders an `i64` too: a match subject a
    // raw binding aliases (`match Bits.and(i, 1023) { 0 -> …; b -> b }`)
    // compares its literals as `i64`.
    matches!(expr.node, MirExpr::Unbox(_)) || ctx.bare.expr_is_bare_i64(&expr.node)
}

/// The operands of a comparison as raw `i64`s, when both are bare words, or
/// one is and the other an `Int` literal (`__packed_byte_at(b.values, i) ==
/// 44`, which the packed byte read leaves for a literal octet).
fn bare_comparison_operands(
    bop: &crate::ir::mir::MirBinOp,
    ctx: &MirEmitCtx<'_>,
) -> Option<(String, String)> {
    let literal = |e: &Spanned<MirExpr>| matches!(&e.node, MirExpr::Literal(l) if matches!(l.node, crate::ast::Literal::Int(_)));
    let (lhs, rhs) = (
        mir_expr_is_bare_i64(&bop.lhs, ctx),
        mir_expr_is_bare_i64(&bop.rhs, ctx),
    );
    if !((lhs || literal(&bop.lhs)) && (rhs || literal(&bop.rhs)) && (lhs || rhs)) {
        return None;
    }
    // A bare call (an intrinsic that reads a word) renders raw as it is.
    let raw = |e: &Spanned<MirExpr>, bare: bool| match (emit_bare_i64(e, ctx), bare) {
        (Some(word), _) => Some(word),
        (None, true) if matches!(e.node, MirExpr::Call(_)) => emit_mir_expr(e, ctx),
        (None, _) => None,
    };
    Some((raw(&bop.lhs, lhs)?, raw(&bop.rhs, rhs)?))
}

/// The answer of a comparison of two raw words that their intervals decide,
/// whatever values they hold: `lhs <= rhs` when every value of the left
/// one is at most every value of the right one, and so on. The intervals are
/// [`crate::ir::mir::FnBareFacts::proven_interval`], theorems of the
/// builtins and carriers the words are made of, never of the ranges the
/// analysis gives a parameter from its callers. Only for words computed
/// without a call of a function, which could fail to return: leaving out
/// the computation must not change what the program does. The builtins a
/// raw word is made of are total.
fn decided_comparison(bop: &crate::ir::mir::MirBinOp, ctx: &MirEmitCtx<'_>) -> Option<bool> {
    use crate::ir::interval::Bound;
    fn total(e: &MirExpr, ctx: &MirEmitCtx<'_>) -> bool {
        match e {
            MirExpr::Literal(_) | MirExpr::Local(_) | MirExpr::Project(_) => true,
            MirExpr::Neg(inner) => total(&inner.node, ctx),
            MirExpr::BinOp(b) => total(&b.node.lhs.node, ctx) && total(&b.node.rhs.node, ctx),
            MirExpr::Call(c) => {
                (ctx.bare.word_call(e).is_some() || ctx.bare.raw_op_call(e).is_some())
                    && c.node.args.iter().all(|a| total(&a.node, ctx))
            }
            _ => false,
        }
    }
    if !(total(&bop.lhs.node, ctx) && total(&bop.rhs.node, ctx)) {
        return None;
    }
    let (l, r) = (
        ctx.bare.proven_interval(&bop.lhs.node)?,
        ctx.bare.proven_interval(&bop.rhs.node)?,
    );
    let (Bound::Finite(llo), Bound::Finite(lhi), Bound::Finite(rlo), Bound::Finite(rhi)) =
        (l.lo, l.hi, r.lo, r.hi)
    else {
        return None;
    };
    // `always(a, b)`: every left value is below (or at) every right one.
    let lt = |strict: bool| match strict {
        true => (lhi < rlo)
            .then_some(true)
            .or((llo >= rhi).then_some(false)),
        false => (lhi <= rlo)
            .then_some(true)
            .or((llo > rhi).then_some(false)),
    };
    let gt = |strict: bool| match strict {
        true => (llo > rhi)
            .then_some(true)
            .or((lhi <= rlo).then_some(false)),
        false => (llo >= rhi)
            .then_some(true)
            .or((lhi < rlo).then_some(false)),
    };
    let disjoint = lhi < rlo || rhi < llo;
    let one_point = llo == lhi && rlo == rhi && llo == rlo;
    match bop.op {
        BinOp::Lt => lt(true),
        BinOp::Lte => lt(false),
        BinOp::Gt => gt(true),
        BinOp::Gte => gt(false),
        BinOp::Eq => disjoint.then_some(false).or(one_point.then_some(true)),
        BinOp::Neq => disjoint.then_some(true).or(one_point.then_some(false)),
        _ => None,
    }
}

/// Emit `expr` as a raw `i64` expression, assuming [`mir_expr_is_bare_i64`]
/// already returned `true`. Literals become the bare `{N}i64` form,
/// arithmetic uses native operators, and a bare `Local` is its plain
/// ident. `None` only if a nested operand can't render (e.g. a synthetic
/// unnamed local) — the caller then falls back to the boxed path. The bare
/// gate (`mir_expr_is_bare_i64`) already consulted the facts; `ctx` renders
/// the base of a carrier's raw field.
fn emit_bare_i64(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    match &expr.node {
        MirExpr::Literal(l) => match l.node {
            crate::ast::Literal::Int(k) => Some(format!("{}i64", k)),
            _ => None,
        },
        MirExpr::Local(local) => {
            let name = &local.node.name;
            if name.is_empty() {
                return None;
            }
            Some(aver_name_to_rust(name))
        }
        // The raw field of a carrier held as an `i64` (`emit_mir_expr`
        // renders such a read raw where the facts know it).
        MirExpr::Project(_) if ctx.bare.is_carrier_project(&expr.node) => emit_mir_expr(expr, ctx),
        // A length, read as the `i64` it is.
        MirExpr::Call(c) if ctx.bare.length_interval(&expr.node).is_some() => {
            let arg = c.node.args.first()?;
            if matches!(&arg.node, MirExpr::List(items) if items.is_empty()) {
                return Some("0i64".to_string());
            }
            // An empty literal names its element type, as the builtin does.
            let operand = mir_typed_empty_literal(arg, ctx).or_else(|| emit_mir_expr(arg, ctx))?;
            // A packed carrier's field is counted where it lies.
            let operand = packed_field_read(&operand).map_or(operand.clone(), str::to_string);
            Some(match arg.ty() {
                Some(Type::Str) if !ctx.bare.raw_ops.counts_bytes(&c.node.callee) => {
                    format!("(({operand}).chars().count() as i64)")
                }
                _ => format!("(({operand}).len() as i64)"),
            })
        }
        // A call of a function that returns a raw `i64`.
        MirExpr::Call(_) if ctx.bare.call_return_interval(&expr.node).is_some() => {
            emit_mir_expr(expr, ctx)
        }
        // A `let` block whose body renders raw.
        MirExpr::Let(l) if ctx.bare.expr_is_bare_i64(&l.node.body.node) => emit_mir_expr(expr, ctx),
        // A raw position moved by a literal, saturated at the ends of `i64`.
        MirExpr::Call(c)
            if c.node.callee == MirCallee::Intrinsic(BuiltinIntrinsic::PositionOffset) =>
        {
            position_offset(&c.node.args, ctx)
        }
        // A word read off an operand in either representation, where that
        // operand lies (see `bare_i64::WordOp` for why each fits).
        MirExpr::Call(_) if let Some((op, operand)) = ctx.bare.word_call(&expr.node) => {
            use crate::ir::mir::bare_i64::WordOp;
            let x = emit_mir_expr(operand, ctx)?;
            Some(match op {
                WordOp::SampleHash => format!("({x}).sample_hash()"),
                WordOp::Mod(k) => format!("({x}).rem_euclid_word({k}i64)"),
                WordOp::AndMask(c) => format!("((({x}).low_u64() as i64) & {c}i64)"),
                WordOp::Low(_) => format!("((({x}).low_u64() & {}u64) as i64)", op.mask()),
                WordOp::PopCount(_) => {
                    format!("((({x}).low_u64() & {}u64).count_ones() as i64)", op.mask())
                }
            })
        }
        // A builtin computed raw, when its operands are raw.
        MirExpr::Call(_)
            if ctx.bare.expr_is_bare_i64(&expr.node)
                && let Some((op, args)) = ctx.bare.raw_op_call(&expr.node) =>
        {
            use crate::ir::mir::bare_i64::RawOp;
            let a = emit_bare_i64(&args[0], ctx)?;
            // A shift or a mask by its literal count; the facts admitted
            // only counts that keep it exact.
            let count = args
                .get(1)
                .and_then(|b| op.literal_operand(&b.node).flatten());
            let b = match args.get(1) {
                Some(b) => emit_bare_i64(b, ctx)?,
                None => String::new(),
            };
            Some(match op {
                RawOp::Mod => format!("({a}).rem_euclid({b})"),
                RawOp::Div => format!("({a}).div_euclid({b})"),
                RawOp::And => format!("({a} & {b})"),
                RawOp::Or => format!("({a} | {b})"),
                RawOp::Xor => format!("({a} ^ {b})"),
                RawOp::Min => format!("({a}).min({b})"),
                RawOp::Max => format!("({a}).max({b})"),
                // The facts admit no operand of `i64::MIN`.
                RawOp::Abs => format!("({a}).abs()"),
                RawOp::Not => format!("(!{a})"),
                RawOp::Shr => format!("(({a}) >> {})", count?),
                RawOp::Shl => format!("(({a}) * {}i64)", 1i128 << count?),
                RawOp::Low => format!("(({a}) & {}i64)", (1i128 << count?) - 1),
            })
        }
        // The facts call a negation raw only when its result fits `i64`, so
        // its operand is never `i64::MIN`.
        MirExpr::Neg(inner) => Some(format!("(-{})", emit_bare_i64(inner, ctx)?)),
        MirExpr::BinOp(b) => {
            let op = match b.node.op {
                BinOp::Add => "+",
                BinOp::Sub => "-",
                BinOp::Mul => "*",
                _ => return None,
            };
            let l = emit_bare_i64(&b.node.lhs, ctx)?;
            let r = emit_bare_i64(&b.node.rhs, ctx)?;
            Some(format!("({} {} {})", l, op, r))
        }
        _ => None,
    }
}

/// `__position_offset(position, k)` as the `i64` it computes: the raw
/// position moved by the literal `k`, saturated at the ends of `i64`.
fn position_offset(args: &[Spanned<MirExpr>], ctx: &MirEmitCtx<'_>) -> Option<String> {
    let position = emit_bare_i64(&args[0], ctx)?;
    let MirExpr::Literal(offset) = &args[1].node else {
        return None;
    };
    let crate::ast::Literal::Int(offset) = offset.node else {
        return None;
    };
    Some(format!("({position}).saturating_add({offset}i64)"))
}

/// A string position for the indexed reads, as an `i64`: raw when the
/// analysis proved it bare, saturated from `AverInt` otherwise.
fn emit_string_position(arg: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if mir_expr_is_bare_i64(arg, ctx)
        && let Some(raw) = emit_bare_i64(arg, ctx)
    {
        return Some(raw);
    }
    let boxed = emit_mir_expr(arg, ctx)?;
    Some(format!("aver_rt::string_position(&{boxed})"))
}

/// Per-fn borrow policy for the MIR walker — the slice of
/// [`super::emit_ctx::EmitCtx`] the covered arms read, owned so a
/// borrowing [`MirEmitCtx`] can be built from it. Recomputed per
/// fn from the `ResolvedFnDef`, mirroring `for_fn` /
/// `for_fn_no_borrow` on `EmitCtx`.
pub(super) struct MirFnEmitPolicy {
    pub local_types: HashMap<String, Type>,
    pub rc_wrapped: HashSet<String>,
    pub borrowed_params: HashSet<String>,
    /// See [`MirEmitCtx::lent_options`]. Empty until
    /// [`Self::apply_lent_options`] runs.
    pub lent_options: HashSet<String>,
    /// See [`MirEmitCtx::ret_bindings`].
    pub ret_bindings: HashSet<String>,
    /// Collection params `own_param` proved can use the owned Rust ABI — see the
    /// `MirEmitCtx::owned_params` doc. Default empty (no own_param facts
    /// applied); populated by [`Self::apply_own_param`].
    pub owned_params: HashSet<String>,
    /// Per-`LocalId` bare-`i64` facts for this fn (the Int unboxing
    /// analysis output), owned so the borrowing `MirEmitCtx` can reference
    /// it. Default empty (all-`Boxed`); populated by
    /// [`Self::apply_bare_i64`] from the `CodegenContext`'s program-wide
    /// `BareI64Facts`.
    pub bare: crate::ir::mir::FnBareFacts,
    pub current_module_scope: Option<String>,
    /// The body's movable projections — see
    /// [`MirEmitCtx::movable_projections`]. Empty until
    /// [`Self::apply_field_moves`] runs.
    pub movable_projections: HashSet<usize>,
    /// See [`MirEmitCtx::taken_fields`].
    pub taken_fields: HashSet<usize>,
    /// See [`MirEmitCtx::moved_roots`].
    pub moved_roots: HashSet<crate::ir::mir::LocalId>,
    /// See [`MirEmitCtx::moved_paths`].
    pub moved_paths: Vec<(usize, crate::ir::mir::LocalId, Vec<String>)>,
    /// See [`MirEmitCtx::early_moves`].
    pub early_moves: HashMap<usize, crate::ir::mir::field_moves::EarlyMove>,
}

impl MirFnEmitPolicy {
    /// The empty / no-anchor borrow policy — no params, no locals,
    /// nothing borrowed-by-default. Feeds [`MirEmitCtx::program_level`]
    /// for free-standing expressions (verify cases, main / top-level
    /// statements). The MIR mirror of `EmitCtx::empty()`.
    pub(super) fn empty() -> Self {
        Self {
            local_types: HashMap::new(),
            rc_wrapped: HashSet::new(),
            borrowed_params: HashSet::new(),
            lent_options: HashSet::new(),
            ret_bindings: HashSet::new(),
            owned_params: HashSet::new(),
            bare: crate::ir::mir::FnBareFacts::default(),
            current_module_scope: None,
            movable_projections: HashSet::new(),
            taken_fields: HashSet::new(),
            moved_roots: HashSet::new(),
            moved_paths: Vec::new(),
            early_moves: HashMap::new(),
        }
    }

    /// Build the borrow policy from a `ResolvedFnDef`'s param
    /// types. `borrow_by_default` mirrors `EmitCtx::for_fn` (true)
    /// vs `EmitCtx::for_fn_no_borrow` (false, the TCO path):
    /// when false, no param is borrowed-by-default. `rc_wrapped`
    /// starts empty (set later for TCO pass-through, which the
    /// covered subset doesn't graduate).
    pub(super) fn from_resolved(
        resolved: &crate::ir::hir::ResolvedFnDef,
        scope: Option<&str>,
        borrow_by_default: bool,
    ) -> Self {
        let local_types: HashMap<String, Type> = resolved
            .params
            .iter()
            .map(|(name, ty)| (name.clone(), ty.clone()))
            .collect();
        let borrowed_params = if borrow_by_default {
            local_types
                .iter()
                .filter(|(_, ty)| should_borrow_param(ty))
                .map(|(name, _)| name.clone())
                .collect()
        } else {
            HashSet::new()
        };
        Self {
            local_types,
            rc_wrapped: HashSet::new(),
            borrowed_params,
            lent_options: HashSet::new(),
            ret_bindings: HashSet::new(),
            owned_params: HashSet::new(),
            bare: crate::ir::mir::FnBareFacts::default(),
            current_module_scope: scope.map(String::from),
            movable_projections: HashSet::new(),
            taken_fields: HashSet::new(),
            moved_roots: HashSet::new(),
            moved_paths: Vec::new(),
            early_moves: HashMap::new(),
        }
    }

    /// Record which field reads in `mir_fn`'s body may move their field
    /// out of the record local they read. The facts are addresses into
    /// this very body, so the policy must emit `mir_fn.body` itself.
    pub(super) fn apply_field_moves(
        &mut self,
        mir_fn: &crate::ir::mir::MirFn,
        builtins: &[String],
    ) {
        self.movable_projections =
            crate::ir::mir::field_moves::movable_projections(&mir_fn.body.node, builtins);
        self.moved_roots =
            crate::ir::mir::field_moves::moved_roots(&mir_fn.body.node, &self.movable_projections);
        self.moved_paths =
            crate::ir::mir::field_moves::moved_paths(&mir_fn.body.node, &self.movable_projections);
        self.early_moves = crate::ir::mir::field_moves::early_moves(&mir_fn.body.node);
    }

    /// Record which field reads of `mir_fn`'s body take their field out of
    /// a record a call is then handed whole (see
    /// [`MirEmitCtx::taken_fields`]). Addresses into this very body, as
    /// [`Self::apply_field_moves`].
    pub(super) fn apply_taken_fields(
        &mut self,
        mir_fn: &crate::ir::mir::MirFn,
        ctx: &CodegenContext,
    ) {
        self.taken_fields = crate::ir::mir::field_moves::taken_projections(
            &mir_fn.body.node,
            &ctx.rust_replaced_only_fields,
        );
    }

    /// Lend the `Option` params of `mir_fn` the lent-option analysis lends
    /// (see [`super::lent_option`]), and every `Map.get` bound to a local
    /// that only such reads use: the binding is then `map.get(&key)`, an
    /// `Option<&V>`, when nothing in its scope moves the map's root. Runs
    /// after the param facts and the field moves it reads.
    pub(super) fn apply_lent_options(
        &mut self,
        mir_fn: &crate::ir::mir::MirFn,
        ctx: &CodegenContext,
    ) {
        let flags = ctx.rust_lent_options.get(&mir_fn.fn_id);
        for (param, _) in mir_fn
            .params
            .iter()
            .zip(flags.into_iter().flatten())
            .filter(|(_, lent)| **lent)
        {
            if self.borrowed_params.contains(&param.name) {
                self.lent_options.insert(param.name.clone());
            }
        }
        let mut found = Vec::new();
        let mut borrows = Vec::new();
        {
            let emit_ctx = MirEmitCtx::for_fn(ctx, self);
            lent_lookups(&mir_fn.body.node, &mir_fn.body.node, &emit_ctx, &mut found);
            let before = found.len();
            lent_result_lookups(
                &mir_fn.body.node,
                &mir_fn.body.node,
                &emit_ctx,
                &mut found,
                &mut borrows,
            );
            self.ret_bindings.extend(found[before..].iter().cloned());
        }
        for name in found {
            self.borrowed_params.insert(name.clone());
            self.lent_options.insert(name);
        }
        // A result a borrowing version lends (see `lent_result`).
        self.ret_bindings.extend(borrows.iter().cloned());
        self.borrowed_params.extend(borrows);
    }

    /// Apply the Int "unboxing" facts to this policy: clone the per-fn
    /// `FnBareFacts` slice out of the program-wide `BareI64Facts` so the
    /// body emit and the signature emit read the SAME per-`LocalId`
    /// representation decisions. A bare `Int` param is ALSO dropped from
    /// `borrowed_params` — a bare `i64` is `Copy`, taken by value, never
    /// borrowed. Fail-closed: a fn with no facts keeps the default empty
    /// (all-`Boxed`).
    pub(super) fn apply_bare_i64(&mut self, fn_id: crate::ir::FnId, ctx: &CodegenContext) {
        if let Some(facts) = ctx.bare_i64.for_fn(fn_id) {
            self.bare = facts.clone();
        }
    }

    /// Apply the analysis facts, then restrict them to the representation
    /// tags carried by the rewritten MIR function itself. Mutual-TCO pins the
    /// shared trampoline ABI boxed, but may still retain independently proven
    /// compiler-owned codepoint binders as local `i64` slots; the trampoline
    /// arm must see exactly that restricted view when it chooses literal-match
    /// representation.
    pub(super) fn apply_rewritten_bare_i64(
        &mut self,
        mir_fn: &crate::ir::mir::MirFn,
        ctx: &CodegenContext,
    ) {
        self.apply_bare_i64(mir_fn.fn_id, ctx);
        self.bare
            .values
            .retain(|slot, _| mir_fn.repr.slot_is_bare(*slot));
        self.bare
            .carrier_slots
            .retain(|slot, _| mir_fn.repr.slot_is_bare_carrier(*slot));
        self.bare.bare_params = mir_fn.repr.bare_params.clone();
        self.bare.bare_return = mir_fn.repr.bare_return;
    }

    /// Apply the MIR ownership facts to this policy. A `Vector`/`Map` param
    /// graduates when `own_param` cleared its alias bit. A named record or
    /// `Vector`/`Map` param also graduates when the function hands it on
    /// (see [`param_handed_on`]): Rust can move the value while the caller
    /// still clones at a non-last-use call site.
    ///
    /// SOUNDNESS (the #383 corruption class): a collection param graduates
    /// only when `own_param` clears its bit after seeing every call site.
    /// Shared-arena backends require unique backing. This Rust-only second
    /// refinement requires an owned carrier instead: non-final uses clone,
    /// final uses move, and Map/Vector mutators preserve retained aliases via
    /// COW. Missing facts remain flagged and keep borrow-by-default.
    pub(super) fn apply_own_param(&mut self, mir_fn: &crate::ir::mir::MirFn, ctx: &CodegenContext) {
        let consumed = ctx.rust_owned_record_params.get(&mir_fn.fn_id);
        for (i, param) in mir_fn.params.iter().enumerate() {
            // Only collection params are candidates (the only thing
            // `own_param`'s RULE 1 ever flags). A non-collection param is
            // never owned-graduated by this pass, so leave it untouched.
            // Check the REAL `Type` (from the policy's `local_types`,
            // sourced from `ResolvedFnDef`) — the `MirParam.ty` is a
            // `format!("{ty:?}")` Debug string (`Vector(Int)`), fragile to
            // parse.
            let rust_name = aver_name_to_rust(&param.name);
            // `local_types` and `borrowed_params` hold source names (`as`,
            // not `r#as`).
            let Some(ty) = self.local_types.get(&param.name) else {
                continue;
            };
            let hands_on = param_handed_on(ty, mir_fn, i, consumed, ctx);
            // `own_param`'s `prone`/clearing both index `aliased_slots`
            // by PARAM POSITION `i` (its `(0..nparams).filter(|&i| …)`),
            // matching `MirParam.local = LocalId(i)`; match that exactly.
            //
            // Cleared bit ⟺ own_param proved the selected model's ownership
            // condition (unique arena backing or owned Rust carrier). Missing →
            // treat as flagged (conservative). Still-flagged → keep the
            // existing borrow-by-default decision (do not graduate).
            let collection_graduated = collection_graduates(ty, mir_fn, i, ctx);
            if !collection_graduated && !hands_on {
                continue;
            }
            // Graduate: owned-by-value. On the borrow-by-default path the
            // param was in `borrowed_params`; remove it. On the TCO
            // no-borrow path it was never borrowed (already `mut`-owned),
            // but it still needs to land in `owned_params` so the body's
            // clone-skip fires.
            self.borrowed_params.remove(&param.name);
            self.owned_params.insert(rust_name);
        }
    }
}

/// The names of the `Map.get` bindings in `expr` that can stay a borrow of
/// the map (see [`MirFnEmitPolicy::apply_lent_options`]); `body` is the
/// whole function body, where the name must be bound only once.
fn lent_lookups(expr: &MirExpr, body: &MirExpr, ctx: &MirEmitCtx<'_>, out: &mut Vec<String>) {
    if let MirExpr::Let(binding) = expr
        && let Some(codegen) = ctx.codegen
        && let Some((map, _)) = lent_lookup_parts(&binding.node.value.node, ctx)
        && let Some(root) = projection_root_local(&map.node)
        && matches!(binding.node.value.ty(), Some(Type::Option(inner)) if should_borrow_param(inner))
        && super::lent_option::reads_in_place(
            &binding.node.body.node,
            binding.node.binding,
            &codegen.rust_lent_options,
            false,
        )
        // Nothing moves out of a borrowed root.
        && (super::ownership::root_is_borrowed(root, ctx)
            || reads_only_borrow(&binding.node.body.node, root.slot, ctx))
        && !ctx.is_borrowed_param(&binding.node.binding_name)
        && binder_count(body, &binding.node.binding_name) == 1
    {
        out.push(binding.node.binding_name.clone());
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| lent_lookups(child, body, ctx, out));
}

/// The bindings in `expr` of a call a borrowing version can serve (see
/// [`super::lent_result`]): an `Option` one, or `Map.get` of a `&T` one,
/// that only such reads use goes to `options`, read as an `Option<&T>`; a
/// `&T` one that only borrowing reads use goes to `borrows`. Each source arg
/// of the call is a place whose root nothing in the binding's scope moves.
fn lent_result_lookups(
    expr: &MirExpr,
    body: &MirExpr,
    ctx: &MirEmitCtx<'_>,
    options: &mut Vec<String>,
    borrows: &mut Vec<String>,
) {
    if let MirExpr::Let(binding) = expr
        && let Some(codegen) = ctx.codegen
        && !ctx.is_borrowed_param(&binding.node.binding_name)
        && !binding.node.binding_name.is_empty()
        && binder_count(body, &binding.node.binding_name) == 1
    {
        // `arg_order` may have bound the call's args first, in a block.
        let (inner, value) = peel_lets(&binding.node.value.node);
        let scope = &binding.node.body.node;
        let sources_hold = |call: &MirExpr| lent_sources_hold(call, &inner, scope, codegen, ctx);
        let option_ty = matches!(binding.node.value.ty(), Some(Type::Option(inner)) if should_borrow_param(inner));
        let in_place = || {
            super::lent_option::reads_in_place(
                scope,
                binding.node.binding,
                &codegen.rust_lent_options,
                false,
            )
        };
        match super::lent_result::lent_call(value, &codegen.rust_lent_results) {
            Some((lent, _)) if lent.used && lent.option => {
                if option_ty && sources_hold(value) && in_place() {
                    options.push(binding.node.binding_name.clone());
                }
            }
            Some((lent, _)) if lent.used => {
                if binding.node.value.ty().is_some_and(should_borrow_param)
                    && sources_hold(value)
                    && (read_only_for_fields(scope, binding.node.binding)
                        || reads_only_borrow(scope, binding.node.binding, ctx))
                {
                    borrows.push(binding.node.binding_name.clone());
                }
            }
            Some(_) => {}
            None => {
                if let Some((map, _)) = lent_lookup_parts(value, ctx)
                    && super::lent_result::lent_call(&map.node, &codegen.rust_lent_results)
                        .is_some_and(|(lent, _)| lent.used && !lent.option)
                    && option_ty
                    && sources_hold(&map.node)
                    && in_place()
                {
                    options.push(binding.node.binding_name.clone());
                }
            }
        }
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        lent_result_lookups(child, body, ctx, options, borrows)
    });
}

/// Whether `expr` reads the local in `slot` only for one of its fields
/// (`r.f`): a borrow of the record serves every such read.
fn read_only_for_fields(expr: &MirExpr, slot: LocalId) -> bool {
    match expr {
        MirExpr::Local(local) => local.node.slot != slot,
        MirExpr::Project(project) if matches!(&project.node.base.node, MirExpr::Local(l) if l.node.slot == slot) => {
            true
        }
        _ => {
            let mut only = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                only = only && read_only_for_fields(child, slot);
            });
            only
        }
    }
}

/// Whether `call`, the record a field is read out of (`f(x).field`), is a
/// call a borrowing version serves where it stands: each of its source args
/// is a place whose root is borrowed, so nothing can move it while the
/// field is read, or such a call itself (see [`super::lent_result`]).
pub(super) fn inline_ret_call(call: &MirExpr, ctx: &MirEmitCtx<'_>) -> bool {
    let Some(codegen) = ctx.codegen else {
        return false;
    };
    let Some((lent, args)) = super::lent_result::lent_call(call, &codegen.rust_lent_results) else {
        return false;
    };
    if lent.option || !lent.used {
        return false;
    }
    args.iter().enumerate().all(|(i, arg)| {
        if !lent.sources.get(i).copied().unwrap_or(false) {
            return true;
        }
        match &arg.node {
            MirExpr::Local(_) | MirExpr::Project(_) => {
                place_reads_in_place(&arg.node, codegen)
                    && projection_root_local(&arg.node)
                        .is_some_and(|root| super::ownership::root_is_borrowed(root, ctx))
            }
            other => inline_ret_call(other, ctx),
        }
    })
}

/// Whether every field read on the way to a local renders as the field
/// where it lies (see [`field_read_in_place`]).
fn place_reads_in_place(expr: &MirExpr, codegen: &CodegenContext) -> bool {
    match expr {
        MirExpr::Local(_) => true,
        MirExpr::Project(project) => {
            field_read_in_place(project.node.base.ty(), codegen)
                && place_reads_in_place(&project.node.base.node, codegen)
        }
        _ => false,
    }
}

/// Whether `expr` reads a field, or a field of a field, out of a call a
/// borrowing version serves (see [`inline_ret_call`]): the read borrows, so
/// an owner clones the field and nothing moves out of it.
pub(super) fn reads_through_ret_call(expr: &MirExpr, ctx: &MirEmitCtx<'_>) -> bool {
    match expr {
        MirExpr::Project(project) => match &project.node.base.node {
            base @ MirExpr::Project(_) => reads_through_ret_call(base, ctx),
            base => inline_ret_call(base, ctx),
        },
        _ => false,
    }
}

/// Whether every source arg of the borrowing call `call` is a place, or a
/// borrowing call of its own whose sources hold, whose root `scope` does not
/// move.
fn lent_sources_hold(
    call: &MirExpr,
    inner: &[&crate::ir::mir::MirLet],
    scope: &MirExpr,
    codegen: &CodegenContext,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    let Some((lent, args)) = super::lent_result::lent_call(call, &codegen.rust_lent_results) else {
        return false;
    };
    args.iter().enumerate().all(|(i, arg)| {
        if !lent.sources.get(i).copied().unwrap_or(false) {
            return true;
        }
        if super::lent_result::lent_call(&arg.node, &codegen.rust_lent_results)
            .is_some_and(|(inner, _)| inner.used && !inner.option)
        {
            return lent_sources_hold(&arg.node, inner, scope, codegen, ctx);
        }
        // A local the block binds first: the borrow of a borrowing call, or
        // a value that ends with the block and lends nothing.
        if let MirExpr::Local(local) = &arg.node
            && let Some(bound) = inner.iter().find(|b| b.binding == local.node.slot)
        {
            return super::lent_result::lent_call(&bound.value.node, &codegen.rust_lent_results)
                .is_some_and(|(callee, _)| callee.used && !callee.option)
                && lent_sources_hold(&bound.value.node, inner, scope, codegen, ctx);
        }
        if !matches!(arg.node, MirExpr::Local(_) | MirExpr::Project(_)) {
            return false;
        }
        let Some(root) = projection_root_local(&arg.node) else {
            return false;
        };
        // No other arg of the call reads the root, so nothing moves it
        // while the borrow is taken.
        let others_read = args
            .iter()
            .enumerate()
            .any(|(j, other)| j != i && reads_local(&other.node, root.slot));
        !others_read
            && (super::ownership::root_is_borrowed(root, ctx)
                || reads_only_borrow(scope, root.slot, ctx))
    })
}

/// A binding of a call a borrowing version serves (see
/// [`lent_result_lookups`]): the call of that version, or `Map.get` of it.
fn emit_lent_result_lookup(
    binding: &crate::ir::mir::MirLet,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let name = &binding.binding_name;
    if !ctx.ret_bindings.contains(name) {
        return None;
    }
    let (inner, value) = peel_lets(&binding.value.node);
    // The block's own bindings: a borrowing call binds its borrow.
    let mut statements = Vec::new();
    let mut borrowed = ctx.borrowed_params.clone();
    for bound in &inner {
        let mut inner_ctx = *ctx;
        inner_ctx.borrowed_params = &borrowed;
        match emit_ret_call(&bound.value.node, false, &inner_ctx) {
            Some(call) => {
                statements.push(format!(
                    "let {} = {call};",
                    explicit_binding_pattern(&bound.binding_name)
                ));
                borrowed.insert(bound.binding_name.clone());
            }
            None => statements.push(emit_mir_let_statement(bound, &inner_ctx)?),
        }
    }
    let mut value_ctx = *ctx;
    value_ctx.borrowed_params = &borrowed;
    let ctx = &value_ctx;
    let option = ctx.lent_options.contains(name);
    let call = if let Some(call) = emit_ret_call(value, option, ctx) {
        call
    } else if option
        && let Some((map, key)) = lent_lookup_parts(value, ctx)
        && let Some(call) = emit_ret_call(&map.node, false, ctx)
    {
        format!("({call}).get(&{})", emit_mir_expr(key, ctx)?)
    } else {
        return None;
    };
    Some(match statements.is_empty() {
        true => call,
        false => format!("{{ {} {call} }}", statements.join(" ")),
    })
}

/// The `let`s a value opens with, and the expression they end in.
fn peel_lets(expr: &MirExpr) -> (Vec<&crate::ir::mir::MirLet>, &MirExpr) {
    let mut lets = Vec::new();
    let mut current = expr;
    while let MirExpr::Let(binding) = current {
        lets.push(&binding.node);
        current = &binding.node.body.node;
    }
    (lets, current)
}

/// The map and key of a `Map.get(map, key)`.
fn lent_lookup_parts<'a>(
    expr: &'a MirExpr,
    ctx: &MirEmitCtx<'_>,
) -> Option<(&'a Spanned<MirExpr>, &'a Spanned<MirExpr>)> {
    match mir_builtin_call_parts(expr, ctx)? {
        ("Map.get", [map, key]) => Some((map, key)),
        _ => None,
    }
}

/// `map.get(&key)` for a lookup bound to a lent local (see
/// [`MirFnEmitPolicy::apply_lent_options`]).
fn emit_lent_lookup(binding: &crate::ir::mir::MirLet, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let Some(call) = emit_lent_result_lookup(binding, ctx) {
        return Some(call);
    }
    if !ctx.lent_options.contains(&binding.binding_name) {
        return None;
    }
    let (map, key) = lent_lookup_parts(&binding.value.node, ctx)?;
    Some(format!(
        "{}.get(&{})",
        emit_mir_expr(map, ctx)?,
        emit_mir_expr(key, ctx)?
    ))
}

/// How many `let`s and patterns in `expr` bind `name`.
fn binder_count(expr: &MirExpr, name: &str) -> usize {
    let own = match expr {
        MirExpr::Let(binding) => usize::from(binding.node.binding_name == name),
        MirExpr::Match(m) => m
            .node
            .arms
            .iter()
            .map(|arm| {
                let mut names = Vec::new();
                pattern_binder_names(&arm.pattern, &mut names);
                names.iter().filter(|bound| *bound == name).count()
            })
            .sum(),
        _ => 0,
    };
    let mut count = own;
    crate::ir::mir::expr::walk_children(expr, &mut |child| count += binder_count(child, name));
    count
}

/// Whether `Vector`/`Map` param `index` of `mir_fn` takes the owned Rust ABI
/// on `own_param`'s proof (a cleared alias bit). A param the body only reads
/// through `Vector.get`, `Map.get` and the like stays borrowed: owning it
/// would only make a caller that keeps the collection clone it.
pub(super) fn collection_graduates(
    ty: &Type,
    mir_fn: &crate::ir::mir::MirFn,
    index: usize,
    ctx: &CodegenContext,
) -> bool {
    let builtins = ctx
        .mir_program
        .as_ref()
        .map(|p| p.builtins.as_slice())
        .unwrap_or(&[]);
    is_owned_collection_candidate(ty)
        && !mir_fn.aliased_slots.get(index).copied().unwrap_or(true)
        && mir_fn
            .params
            .get(index)
            .is_none_or(|param| !read_by_builtins_only(&mir_fn.body.node, param.local, builtins))
}

/// Whether every read of the local in `slot` is the collection a built-in
/// only reads (see [`builtin_only_reads`]).
fn read_by_builtins_only(expr: &MirExpr, slot: LocalId, builtins: &[String]) -> bool {
    match expr {
        MirExpr::Local(local) => local.node.slot != slot,
        MirExpr::Call(call) if builtin_only_reads(&call.node.callee, builtins) => {
            call.node.args.iter().enumerate().all(|(i, arg)| {
                (i == 0 && local_of(&arg.node).is_some_and(|local| local.slot == slot))
                    || read_by_builtins_only(&arg.node, slot, builtins)
            })
        }
        _ => {
            let mut only = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                only = only && read_by_builtins_only(child, slot, builtins);
            });
            only
        }
    }
}

/// Is this the type of a param `own_param` can prove owned — a `Vector`
/// or `Map`? These are the only param shapes `alias.rs` RULE 1 flags and
/// thus the only ones `own_param` ever clears; nothing else is a sound
/// clone-skip candidate. (`List` is an `Rc`-COW persistent list whose
/// clone is cheap and is NOT flagged by RULE 1, so it stays borrowed.)
fn is_owned_collection_candidate(ty: &Type) -> bool {
    matches!(ty, Type::Vector(_) | Type::Map(_, _))
}

/// Whether the Rust ABI takes param `index` of `mir_fn` by value because the
/// function hands the value on: its result is the param (or a record
/// successor of it, see [`result_hands_on`]), or `consumed` (the
/// [`compute_owned_record_params`] facts) says the body consumes it. Only a
/// named record or a `Vector`/`Map` param qualifies: those are the values
/// whose in-place update copies everything while a second owner lives. A
/// `List` or `Result` param qualifies when the body consumes it (a `Result`
/// whose payload a match moves on). An `Option` keeps its own lending
/// (`lent_option`).
pub(super) fn param_handed_on(
    ty: &Type,
    mir_fn: &crate::ir::mir::MirFn,
    index: usize,
    consumed: Option<&Vec<bool>>,
    ctx: &CodegenContext,
) -> bool {
    if in_lent_world() && ctx.rust_lent_spines.contains(&(mir_fn.fn_id, index)) {
        return false;
    }
    let consumed = consumed.and_then(|owned| owned.get(index)).copied() == Some(true);
    ((matches!(ty, Type::Named { .. }) || is_owned_collection_candidate(ty))
        && (consumed
            || mir_fn.params.get(index).is_some_and(|param| {
                let builtins = ctx
                    .mir_program
                    .as_ref()
                    .map_or(&[][..], |program| &program.builtins[..]);
                result_hands_on(&mir_fn.body.node, param.local, builtins)
            })))
        || (matches!(ty, Type::List(_) | Type::Result(..)) && consumed)
}

/// Does a function result hand on the value in `slot`: the local itself at
/// its last use, or a record successor whose base is `slot`?
///
/// Only result positions are transparent. A record update in a `let` value or
/// call argument does not qualify because moving its base could invalidate a
/// later read in the same function. `Construct` covers `Result.Ok(update)`;
/// branches and the body side of `Let` preserve result position. A function
/// that hands its param on in its result takes it by value: borrowed, it
/// would clone the value while the caller still holds it, so every Map and
/// Vector inside has two owners and the next in-place update copies it.
fn result_hands_on(expr: &MirExpr, slot: LocalId, builtins: &[String]) -> bool {
    let result_hands_on = |expr: &MirExpr, slot| result_hands_on(expr, slot, builtins);
    match expr {
        MirExpr::Local(local) => local.node.slot == slot && local.node.last_use,
        MirExpr::RecordUpdate(update) => {
            local_of(&update.node.base.node).is_some_and(|base| base.slot == slot)
        }
        MirExpr::RecordCreate(record) => record.node.fields.iter().any(|field| {
            match &field.value.node {
                // `R(memo = Map.set(r.memo, ..))`: the field goes on updated.
                // `R(values = List.drop(r.values, n))` reads the field where
                // it lies and makes a view of it, so the param is not taken
                // for it.
                MirExpr::Call(call) if !reads_list_in_place(&call.node.callee, builtins) => {
                    call.node.args.first().is_some_and(|target| {
                        let MirExpr::Project(project) = &target.node else {
                            return false;
                        };
                        local_of(&project.node.base.node).is_some_and(|base| {
                            base.slot == slot && base.last_use && project.node.field == field.name
                        })
                    })
                }
                // `R(st = St.update(r.st, ..))`: the rest of the field goes on
                // into the new record.
                MirExpr::RecordUpdate(update) => {
                    matches!(update.node.base.node, MirExpr::Project(_))
                        && super::ownership::projection_root_local(&update.node.base.node)
                            .is_some_and(|base| base.slot == slot)
                }
                _ => false,
            }
        }),
        MirExpr::Let(let_expr) => result_hands_on(&let_expr.node.body.node, slot),
        MirExpr::Match(match_expr) => match_expr
            .node
            .arms
            .iter()
            .any(|arm| result_hands_on(&arm.body.node, slot)),
        MirExpr::IfThenElse(branches) => {
            result_hands_on(&branches.node.then_branch.node, slot)
                || result_hands_on(&branches.node.else_branch.node, slot)
        }
        MirExpr::Return(inner)
        | MirExpr::Try(inner)
        | MirExpr::Box(inner)
        | MirExpr::Unbox(inner)
        | MirExpr::Neg(inner) => result_hands_on(&inner.node, slot),
        MirExpr::Construct(construct) => construct
            .node
            .args
            .iter()
            .any(|arg| result_hands_on(&arg.node, slot)),
        MirExpr::Tuple(items) => items.iter().any(|item| result_hands_on(&item.node, slot)),
        _ => false,
    }
}

/// The Rust-mangled names of a fn's params that use the owned Rust ABI:
/// `Vector`/`Map` params `own_param` proved (cleared `aliased_slots` bit)
/// and record or `Vector`/`Map` params the function hands on
/// ([`param_handed_on`]) — the set the non-TCO SIGNATURE emits
/// owned-by-value (`mut p: T`). The
/// `param_types` are the `ResolvedFnDef` param `(name, Type)` pairs (real
/// `Type`, not the `MirParam.ty` Debug string); the `mir_fn` supplies the
/// optimized `aliased_slots`. Computed exactly as
/// [`MirFnEmitPolicy::apply_own_param`] (same param-position indexing,
/// same RULE-1 candidate filter, same missing-bit-is-flagged default) so
/// signature and body never disagree.
pub(super) fn owned_collection_param_names(
    mir_fn: &crate::ir::mir::MirFn,
    param_types: &[(String, Type)],
    ctx: &CodegenContext,
) -> HashSet<String> {
    let consumed = ctx.rust_owned_record_params.get(&mir_fn.fn_id);
    let mut out = HashSet::new();
    for (i, (name, ty)) in param_types.iter().enumerate() {
        let hands_on = param_handed_on(ty, mir_fn, i, consumed, ctx);
        let collection_graduated = collection_graduates(ty, mir_fn, i, ctx);
        if !collection_graduated && !hands_on {
            continue;
        }
        out.insert(aver_name_to_rust(name));
    }
    out
}

/// Which record and `Vector`/`Map` params of every function the Rust backend
/// takes by value.
///
/// Such a param is borrowed by default, so a function that consumes it
/// clones it first, and while that clone is alive the caller's copy still
/// holds the Map or Vector (or every Map and Vector the record carries). A
/// later in-place update of one of them then copies it whole. A function
/// consumes a param when it updates it at its last use (a record update, or
/// the target of `Map.set`, `Map.remove` or `Vector.set`), hands it at its
/// last use to a callee that takes it by value, or moves a field out of it
/// into such a callee, an in-place collection update or a new record or
/// constructor (see [`consumes_local`]); taking such a param by value lets a chain of calls
/// move one value from caller to callee, which is what keeps the state a
/// generated loop hands an answer module uniquely owned. A caller that still
/// reads the value afterwards clones it at the call instead of the callee
/// cloning it inside, which costs the same.
///
/// The facts are a least fixpoint over the program: a callee taking a param
/// by value is what makes passing it at the last use a consumption. A
/// self-tail-recursive function borrows the params it only reads, as any
/// other function does (see [`self_loop_lends`]); a mutual tail-call group
/// keeps its borrowing wrappers and is never a by-value callee here.
///
/// A `List` param is taken by value only when every call site hands over a
/// list it no longer needs (see [`list_param_fed_owned`]): then a match at
/// its last use takes the list apart in place (`aver_list_match!`) instead
/// of copying its head and rest. A caller that keeps the list would have to
/// count a copy for the call and the match would copy both parts anyway, so
/// such a param stays borrowed. So does one some caller passes a list read
/// out of something else (see [`built_list_params`]): its nodes are shared,
/// and taking them apart would copy every head. Dropping a param changes what
/// its own callers pass on, so the set of such params shrinks until it holds.
pub(super) fn compute_owned_record_params(
    ctx: &CodegenContext,
) -> HashMap<crate::ir::FnId, Vec<bool>> {
    let Some(program) = ctx.mir_program.as_ref() else {
        return HashMap::new();
    };
    let calls = ProgramCalls::new(program);
    let built = built_list_params(program, &calls);
    let mut lists = handed_list_candidates(ctx, program);
    lists.retain(|param| built.contains(param));
    let mut thins = thin_param_candidates(ctx, program);
    loop {
        let owned = owned_params_with(ctx, program, &calls, &lists, &thins);
        let before = (lists.len(), thins.len());
        lists.retain(|&(id, index)| list_param_fed_owned(program, &calls, &owned, id, index));
        thins.retain(|&(id, index)| thin_param_fed_owned(program, &calls, &owned, id, index));
        if (lists.len(), thins.len()) == before {
            return owned;
        }
    }
}

/// The params a recursive traversal lends down its recursion, as
/// `(function, param position)`.
///
/// A function that returns a param as it is (or keeps it in the record it
/// returns) takes it by value, so that a caller at its last use moves it in.
/// In a traversal of a tree that is not what its callers have: each
/// recursive call passes a part of the node it was given, a field the match
/// on a borrowed node binds by reference, so the caller copies the part for
/// the call (a count up) and, when the callee builds a new node instead of
/// returning the part, the callee drops it again (a count down), on every
/// node the traversal visits. Lent instead, the callee copies the value only
/// where it keeps or returns it, and a node it rebuilds costs no count.
///
/// The params are read off a graph of params: an edge from param `j` of a
/// caller to param `i` of a callee when a call passes, at `i`, the caller's
/// param `j` itself or a field its match binds out of it and hands only to
/// lent params. A param is lent
/// when it lies on a cycle of that graph that takes a field somewhere, the
/// recursion of a traversal that descends. Every call within the cycle then
/// passes what it was lent or a part of it, which a by-value callee would
/// have been given as a copy; and a by-value callee copies again at every
/// use that keeps the value but the last, where a lent one copies at each
/// use that keeps it and at nothing else, so no call on the cycle copies
/// more. These params are borrowed only in the lent version of their
/// function (see [`compute_dual_fns`]); a call from off the cycle (the root
/// of a traversal) reaches the by-value version. A function used as a
/// value, `main`, a guest entry, a mutual tail-call member and a self-tail
/// loop (see [`self_loop_lends`]) keep the ABI they have.
pub(super) fn compute_lent_spines(ctx: &CodegenContext) -> HashSet<(crate::ir::FnId, usize)> {
    let Some(program) = ctx.mir_program.as_ref() else {
        return HashSet::new();
    };
    let calls = ProgramCalls::new(program);
    let mut values = HashSet::new();
    for (_, mir_fn) in program.iter() {
        collect_fn_values(&mir_fn.body.node, &mut values);
    }
    let mut candidates: HashSet<(crate::ir::FnId, usize)> = HashSet::new();
    for (id, mir_fn) in program.iter() {
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        if values.contains(&mir_fn.name)
            || mir_fn.name == "main"
            || ctx.guest_entry.as_deref() == Some(resolved.name.as_str())
            || ctx.mutual_tco_members.contains(id)
            || super::toplevel::resolved_fn_has_self_tailcall(resolved)
            || resolved.params.len() != mir_fn.params.len()
        {
            continue;
        }
        for (i, (_, ty)) in resolved.params.iter().enumerate() {
            // A sum: a record lent and then updated would copy what it holds
            // where a by-value one moves along.
            if let Type::Named { id: type_id, name } = ty
                && matches!(
                    super::representation::named_type_def(*type_id, name, ctx, None),
                    Some(crate::ast::TypeDef::Sum { .. })
                )
            {
                candidates.insert((*id, i));
            }
        }
    }
    // Edges of the param graph; one that passes a field carries the local
    // the caller's match binds it to.
    type Param = (crate::ir::FnId, usize);
    struct Edge {
        from: Param,
        to: Param,
        field: Option<(crate::ir::FnId, LocalId)>,
    }
    let mut edges: Vec<Edge> = Vec::new();
    for (caller, mir_fn) in program.iter() {
        let param_at = |slot: LocalId| {
            mir_fn
                .params
                .iter()
                .position(|p| p.local == slot)
                .filter(|&j| candidates.contains(&(*caller, j)))
        };
        for &(callee, args) in calls.of(*caller) {
            for (i, arg) in args.iter().enumerate() {
                if !candidates.contains(&(callee, i)) {
                    continue;
                }
                let MirExpr::Local(local) = &arg.node else {
                    continue;
                };
                let (from, field) = match param_at(local.node.slot) {
                    Some(j) => (j, None),
                    None => match calls
                        .bound_from
                        .get(caller)
                        .and_then(|subjects| subjects.get(&local.node.slot))
                    {
                        Some(MirExpr::Local(base)) => match param_at(base.node.slot) {
                            Some(j) => (j, Some((*caller, local.node.slot))),
                            None => continue,
                        },
                        _ => continue,
                    },
                };
                edges.push(Edge {
                    from: (*caller, from),
                    to: (callee, i),
                    field,
                });
            }
        }
    }
    let mut nodes: Vec<Param> = candidates.iter().copied().collect();
    nodes.sort();
    // A field edge holds while the caller only hands the field to lent
    // params: one it also keeps, or gives to a param taken by value, is
    // copied out of the node first, and lending that copy would only add a
    // drop. Dropping edges only shrinks the cycles, so this ends.
    loop {
        let mut graph: HashMap<Param, Vec<Param>> = HashMap::new();
        for edge in &edges {
            graph.entry(edge.from).or_default().push(edge.to);
        }
        let mut lent: HashSet<Param> = HashSet::new();
        for scc in crate::scc::tarjan_sccs(&nodes, &graph) {
            let members: HashSet<Param> = scc.iter().copied().collect();
            let descends = edges.iter().any(|edge| {
                edge.field.is_some() && members.contains(&edge.from) && members.contains(&edge.to)
            });
            if descends {
                lent.extend(members);
            }
        }
        let before = edges.len();
        edges.retain(|edge| {
            edge.field.is_none_or(|(caller, slot)| {
                program.fn_by_id(caller).is_some_and(|mir_fn| {
                    only_handed_to(&mir_fn.body.node, slot, &|callee, i| {
                        lent.contains(&(callee, i))
                    })
                })
            })
        });
        if edges.len() == before {
            return lent;
        }
    }
}

/// Whether every read of the local in `slot` within `expr` is an argument
/// of a direct call at a param `lent(callee, position)` says is lent.
fn only_handed_to(
    expr: &MirExpr,
    slot: LocalId,
    lent: &dyn Fn(crate::ir::FnId, usize) -> bool,
) -> bool {
    let is_slot = |e: &MirExpr| local_of(e).is_some_and(|local| local.slot == slot);
    let args_ok = |callee: crate::ir::FnId, args: &[Spanned<MirExpr>]| {
        args.iter().enumerate().all(|(i, arg)| {
            (is_slot(&arg.node) && lent(callee, i)) || only_handed_to(&arg.node, slot, lent)
        })
    };
    match expr {
        MirExpr::Local(local) => local.node.slot != slot,
        MirExpr::Call(call) => match call.node.callee {
            MirCallee::Fn(callee) => args_ok(callee, &call.node.args),
            _ => {
                let mut only = true;
                crate::ir::mir::expr::walk_children(expr, &mut |child| {
                    only = only && only_handed_to(child, slot, lent);
                });
                only
            }
        },
        MirExpr::TailCall(call) => args_ok(call.node.target, &call.node.args),
        _ => {
            let mut only = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                only = only && only_handed_to(child, slot, lent);
            });
            only
        }
    }
}

/// The `List` params that may be taken by value: those of a function every
/// caller reaches by a direct call, which excludes `main`, a guest entry, a
/// function used as a value and a mutual tail-call member (whose wrappers
/// keep their own ABI, see [`mutual_tco_value_params`]).
fn handed_list_candidates(
    ctx: &CodegenContext,
    program: &crate::ir::mir::MirProgram,
) -> HashSet<(crate::ir::FnId, usize)> {
    let mut values = HashSet::new();
    for (_, mir_fn) in program.iter() {
        collect_fn_values(&mir_fn.body.node, &mut values);
    }
    let mut out = HashSet::new();
    for (id, mir_fn) in program.iter() {
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        // A function used as a value is named as `own_param` names it. The
        // adapter of a function value passes every param as a direct call
        // does, so a name this misses costs a copy, never correctness.
        if values.contains(&mir_fn.name)
            || mir_fn.name == "main"
            || ctx.guest_entry.as_deref() == Some(resolved.name.as_str())
            || ctx.mutual_tco_members.contains(id)
        {
            continue;
        }
        for (i, (_, ty)) in resolved.params.iter().enumerate() {
            if matches!(ty, Type::List(_)) && i < mir_fn.params.len() {
                out.insert((*id, i));
            }
        }
    }
    out
}

/// The `List` params every call fills with a list built by `List.prepend`
/// for it (or `[]`), whose nodes the callee then holds alone. A
/// value is built when it is such a list, the result of a function whose
/// every result is built, such a param, a `let` of a built value, or the rest
/// of a built list taken apart. A greatest fixpoint: a param or a result
/// drops out when one call or one result is not built.
fn built_list_params(
    program: &crate::ir::mir::MirProgram,
    calls: &ProgramCalls<'_>,
) -> HashSet<(crate::ir::FnId, usize)> {
    struct Facts<'p> {
        params: HashSet<(crate::ir::FnId, usize)>,
        results: HashSet<crate::ir::FnId>,
        builtins: &'p [String],
    }
    /// Per function: the param index, `let` value or taken-apart list of a slot.
    enum Origin<'e> {
        Param(usize),
        Value(&'e MirExpr),
    }
    fn origins<'e>(expr: &'e MirExpr, out: &mut HashMap<LocalId, Origin<'e>>) {
        match expr {
            MirExpr::Let(binding) => {
                out.insert(
                    binding.node.binding,
                    Origin::Value(&binding.node.value.node),
                );
            }
            MirExpr::Match(m) => {
                for arm in &m.node.arms {
                    if let MirPattern::Cons { tail, .. } = arm.pattern {
                        out.insert(tail, Origin::Value(&m.node.subject.node));
                    }
                }
            }
            _ => {}
        }
        crate::ir::mir::expr::walk_children(expr, &mut |child| origins(child, out));
    }
    fn built(
        expr: &MirExpr,
        id: crate::ir::FnId,
        from: &HashMap<LocalId, Origin<'_>>,
        f: &Facts<'_>,
        depth: u32,
    ) -> bool {
        let built = |e: &MirExpr| depth < 32 && built(e, id, from, f, depth + 1);
        match expr {
            // A literal with items is one flat node, which no match moves.
            MirExpr::List(items) => items.is_empty(),
            MirExpr::Call(call) => match &call.node.callee {
                MirCallee::Fn(callee) => f.results.contains(callee),
                MirCallee::Builtin(b) => {
                    f.builtins.get(b.0 as usize).map(String::as_str) == Some("List.prepend")
                        && call.node.args.get(1).is_some_and(|tail| built(&tail.node))
                }
                _ => false,
            },
            MirExpr::Local(local) => match from.get(&local.node.slot) {
                Some(Origin::Param(i)) => f.params.contains(&(id, *i)),
                Some(Origin::Value(value)) => built(value),
                None => false,
            },
            MirExpr::Let(binding) => built(&binding.node.body.node),
            MirExpr::Match(m) => m.node.arms.iter().all(|arm| built(&arm.body.node)),
            MirExpr::IfThenElse(branches) => {
                built(&branches.node.then_branch.node) && built(&branches.node.else_branch.node)
            }
            MirExpr::TailCall(call) => f.results.contains(&call.node.target),
            _ => false,
        }
    }
    let mut from = HashMap::new();
    for (id, mir_fn) in program.iter() {
        let mut slots: HashMap<LocalId, Origin<'_>> = mir_fn
            .params
            .iter()
            .enumerate()
            .map(|(i, param)| (param.local, Origin::Param(i)))
            .collect();
        origins(&mir_fn.body.node, &mut slots);
        from.insert(*id, slots);
    }
    let mut facts = Facts {
        params: program
            .iter()
            .flat_map(|(id, mir_fn)| (0..mir_fn.params.len()).map(move |i| (*id, i)))
            .collect(),
        results: program.iter().map(|(id, _)| *id).collect(),
        builtins: &program.builtins,
    };
    loop {
        let mut params = HashSet::new();
        let mut results = HashSet::new();
        for (caller, mir_fn) in program.iter() {
            let slots = &from[caller];
            if built(&mir_fn.body.node, *caller, slots, &facts, 0) {
                results.insert(*caller);
            }
            for &(callee, args) in calls.of(*caller) {
                for (i, arg) in args.iter().enumerate() {
                    if !built(&arg.node, *caller, slots, &facts, 0) {
                        params.insert((callee, i));
                    }
                }
            }
        }
        let before = (facts.params.len(), facts.results.len());
        facts.params.retain(|param| !params.contains(param));
        facts.results.retain(|id| results.contains(id));
        if (facts.params.len(), facts.results.len()) == before {
            return facts.params;
        }
    }
}

/// A direct call: its callee and its arguments.
type FnCall<'p> = (crate::ir::FnId, &'p [Spanned<MirExpr>]);

/// The direct calls of a program, collected in one walk so that the facts
/// above and [`list_param_fed_owned`] look only at the calls they ask about
/// instead of walking every body once per function or param.
struct ProgramCalls<'p> {
    /// Per caller, every direct call in its body.
    by_caller: HashMap<crate::ir::FnId, Vec<FnCall<'p>>>,
    /// Per callee, every direct call of it: the caller and the arguments.
    by_callee: HashMap<crate::ir::FnId, Vec<FnCall<'p>>>,
    /// Per function that makes a direct call, the locals it binds to a
    /// computed value (see [`computed_locals`]).
    computed: HashMap<crate::ir::FnId, HashSet<LocalId>>,
    /// Per function that makes a direct call, the subject of the match
    /// that binds each field of a user constructor (see
    /// [`thin_param_fed_owned`]).
    bound_from: HashMap<crate::ir::FnId, HashMap<LocalId, &'p MirExpr>>,
}

impl<'p> ProgramCalls<'p> {
    fn new(program: &'p crate::ir::mir::MirProgram) -> Self {
        let mut by_caller = HashMap::new();
        let mut by_callee: HashMap<crate::ir::FnId, Vec<FnCall<'p>>> = HashMap::new();
        let mut computed = HashMap::new();
        let mut bound_from = HashMap::new();
        for (caller, mir_fn) in program.iter() {
            let mut calls = Vec::new();
            collect_fn_calls(&mir_fn.body.node, &mut calls);
            if calls.is_empty() {
                continue;
            }
            for &(callee, args) in &calls {
                by_callee.entry(callee).or_default().push((*caller, args));
            }
            let mut fresh = HashSet::new();
            computed_locals(&mir_fn.body.node, &mut fresh);
            computed.insert(*caller, fresh);
            let mut subjects = HashMap::new();
            ctor_bindings(&mir_fn.body.node, &mut subjects);
            bound_from.insert(*caller, subjects);
            by_caller.insert(*caller, calls);
        }
        ProgramCalls {
            by_caller,
            by_callee,
            computed,
            bound_from,
        }
    }

    /// Every direct call `caller` makes.
    fn of(&self, caller: crate::ir::FnId) -> &[FnCall<'p>] {
        self.by_caller.get(&caller).map_or(&[], Vec::as_slice)
    }
}

/// Every direct call in `expr`: its callee and its arguments.
fn collect_fn_calls<'e>(
    expr: &'e MirExpr,
    out: &mut Vec<(crate::ir::FnId, &'e [Spanned<MirExpr>])>,
) {
    match expr {
        MirExpr::Call(call) => {
            if let MirCallee::Fn(callee) = call.node.callee {
                out.push((callee, &call.node.args));
            }
        }
        MirExpr::TailCall(call) => out.push((call.node.target, &call.node.args)),
        _ => {}
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| collect_fn_calls(child, out));
}

pub(super) fn collect_fn_values(expr: &MirExpr, out: &mut HashSet<String>) {
    if let MirExpr::FnValue(name) = expr {
        out.insert(name.clone());
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| collect_fn_values(child, out));
}

/// Whether every direct call of `id` passes, at param `index`, a value the
/// call can move: one just computed, a list's rest bound by `[h, ..t]` or a
/// local bound by a `let` to a computed value, read for the last time, or the
/// caller's own param at its last use when `owned` takes that by value. A
/// field read, a still-live local and a borrowed param would be copied. A
/// function no code here calls keeps the borrowed ABI.
fn list_param_fed_owned(
    program: &crate::ir::mir::MirProgram,
    calls: &ProgramCalls<'_>,
    owned: &HashMap<crate::ir::FnId, Vec<bool>>,
    id: crate::ir::FnId,
    index: usize,
) -> bool {
    let Some(sites) = calls.by_callee.get(&id) else {
        return false;
    };
    sites.iter().all(|&(caller, args)| {
        let Some(mir_fn) = program.fn_by_id(caller) else {
            return false;
        };
        match args.get(index).map(|arg| &arg.node) {
            Some(MirExpr::Project(_)) | None => false,
            Some(MirExpr::Local(local)) => {
                local.node.last_use
                    && match mir_fn
                        .params
                        .iter()
                        .position(|p| p.local == local.node.slot)
                    {
                        Some(j) => owned.get(&caller).and_then(|abi| abi.get(j)) == Some(&true),
                        None => calls
                            .computed
                            .get(&caller)
                            .is_some_and(|fresh| fresh.contains(&local.node.slot)),
                    }
            }
            Some(_) => true,
        }
    })
}

/// The locals `expr` binds to a computed value: a `let` of anything but a
/// local or a field read, and a list's rest bound by `[h, ..t]`.
fn computed_locals(expr: &MirExpr, out: &mut HashSet<LocalId>) {
    match expr {
        MirExpr::Let(binding)
            if !matches!(
                binding.node.value.node,
                MirExpr::Local(_) | MirExpr::Project(_)
            ) =>
        {
            out.insert(binding.node.binding);
        }
        MirExpr::Match(m) => out.extend(m.node.arms.iter().filter_map(|arm| match arm.pattern {
            MirPattern::Cons { tail, .. } => Some(tail),
            _ => None,
        })),
        _ => {}
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| computed_locals(child, out));
}

/// The locals `expr` binds as fields of a user constructor, each with the
/// subject of the match that binds it.
fn ctor_bindings<'e>(expr: &'e MirExpr, out: &mut HashMap<LocalId, &'e MirExpr>) {
    if let MirExpr::Match(m) = expr {
        for arm in &m.node.arms {
            if let MirPattern::Ctor {
                ctor: MirCtor::User(_),
                bindings,
                ..
            } = &arm.pattern
            {
                out.extend(bindings.iter().map(|slot| (*slot, &m.node.subject.node)));
            }
        }
    }
    crate::ir::mir::expr::walk_children(expr, &mut |child| ctor_bindings(child, out));
}

/// The params of a thin sum a match may take apart (see
/// `representation::type_is_taken_apart`) that may be taken by value for
/// it: those of a function every caller reaches by a direct call, as
/// [`handed_list_candidates`] chooses them.
fn thin_param_candidates(
    ctx: &CodegenContext,
    program: &crate::ir::mir::MirProgram,
) -> HashSet<(crate::ir::FnId, usize)> {
    if reuse_level() == Reuse::Off {
        return HashSet::new();
    }
    let mut values = HashSet::new();
    for (_, mir_fn) in program.iter() {
        collect_fn_values(&mir_fn.body.node, &mut values);
    }
    let mut out = HashSet::new();
    for (id, mir_fn) in program.iter() {
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        if values.contains(&mir_fn.name)
            || mir_fn.name == "main"
            || ctx.guest_entry.as_deref() == Some(resolved.name.as_str())
            || ctx.mutual_tco_members.contains(id)
        {
            continue;
        }
        for (i, (_, ty)) in resolved.params.iter().enumerate() {
            if let Type::Named { id: type_id, .. } = ty
                && type_id
                    .is_some_and(|type_id| super::representation::type_is_taken_apart(type_id, ctx))
                && i < mir_fn.params.len()
            {
                out.insert((*id, i));
            }
        }
    }
    out
}

/// Whether every direct call of `id` passes, at param `index`, a value of a
/// thin sum the call can hand over whole, so that the callee's match holds
/// the node's only owner when the caller did: as [`list_param_fed_owned`],
/// and also a field bound out of a constructor whose match subject was
/// such a value. A caller that keeps the value (reads it again, or holds it
/// through a borrowed param) would copy the pointer, and the callee would
/// find the node shared and copy every field it binds: such a param stays
/// borrowed, which costs neither.
fn thin_param_fed_owned(
    program: &crate::ir::mir::MirProgram,
    calls: &ProgramCalls<'_>,
    owned: &HashMap<crate::ir::FnId, Vec<bool>>,
    id: crate::ir::FnId,
    index: usize,
) -> bool {
    fn handed_over(
        arg: &MirExpr,
        caller: crate::ir::FnId,
        mir_fn: &crate::ir::mir::MirFn,
        calls: &ProgramCalls<'_>,
        owned: &HashMap<crate::ir::FnId, Vec<bool>>,
    ) -> bool {
        match arg {
            MirExpr::Project(_) => false,
            MirExpr::Local(local) => {
                local.node.last_use
                    && match mir_fn
                        .params
                        .iter()
                        .position(|p| p.local == local.node.slot)
                    {
                        Some(j) => owned.get(&caller).and_then(|abi| abi.get(j)) == Some(&true),
                        None => {
                            calls
                                .computed
                                .get(&caller)
                                .is_some_and(|fresh| fresh.contains(&local.node.slot))
                                || calls
                                    .bound_from
                                    .get(&caller)
                                    .and_then(|subjects| subjects.get(&local.node.slot))
                                    .is_some_and(|subject| {
                                        handed_over(subject, caller, mir_fn, calls, owned)
                                    })
                        }
                    }
            }
            _ => true,
        }
    }
    let Some(sites) = calls.by_callee.get(&id) else {
        return false;
    };
    sites.iter().all(|&(caller, args)| {
        program.fn_by_id(caller).is_some_and(|mir_fn| {
            args.get(index)
                .is_some_and(|arg| handed_over(&arg.node, caller, mir_fn, calls, owned))
        })
    })
}

/// [`compute_owned_record_params`] for one set of `List` params allowed to be
/// taken by value, and one set of thin-sum params allowed to be taken by
/// value for a match that takes their node apart (see
/// [`thin_match_takes_fields`]).
fn owned_params_with(
    ctx: &CodegenContext,
    program: &crate::ir::mir::MirProgram,
    calls: &ProgramCalls<'_>,
    lists: &HashSet<(crate::ir::FnId, usize)>,
    thins: &HashSet<(crate::ir::FnId, usize)>,
) -> HashMap<crate::ir::FnId, Vec<bool>> {
    let mut owned: HashMap<crate::ir::FnId, Vec<bool>> = HashMap::new();
    owned.extend(mutual_tco_value_params(ctx));
    let invariants = mutual_tco_invariants(ctx);
    let invariant_of: HashMap<(crate::ir::FnId, usize), usize> = invariants
        .iter()
        .enumerate()
        .flat_map(|(k, at)| at.iter().map(move |&position| (position, k)))
        .collect();
    let mut candidates: Vec<(crate::ir::FnId, Vec<usize>)> = Vec::new();
    // A tail-call loop takes its params by value whether or not it consumes
    // them, so for these functions `consuming` starts empty and the fixpoint
    // below decides which record params the body really consumes.
    let mut loops: Vec<(crate::ir::FnId, usize)> = Vec::new();
    for (id, mir_fn) in program.iter() {
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        let mutual = ctx.mutual_tco_members.contains(id);
        if mutual || super::toplevel::resolved_fn_has_self_tailcall(resolved) {
            // A self-tail-recursive loop borrows every param it only reads
            // (see [`self_loop_lends`]); the fixpoint below takes by value
            // the ones its body consumes or its result hands on.
            // A guest entry keeps the owned signature its host calls.
            let guest = ctx.guest_entry.as_deref() == Some(resolved.name.as_str());
            let lends = |i: usize| {
                !mutual
                    && !guest
                    && (should_borrow_param(&resolved.params[i].1) || lent_string(ctx, *id, i))
                    && mir_fn.params.get(i).is_some()
            };
            if !mutual {
                let abi: Vec<bool> = (0..resolved.params.len())
                    .map(|i| {
                        let slot = mir_fn.params[i].local;
                        !lends(i)
                            || result_hands_on(&mir_fn.body.node, slot, &program.builtins)
                            || builtin_takes_local(&mir_fn.body.node, slot, &program.builtins)
                            || unwrapped_at_last_use(&mir_fn.body.node, slot)
                    })
                    .collect();
                owned.insert(*id, abi);
            }
            loops.push((*id, resolved.params.len()));
            let open: Vec<usize> = (0..resolved.params.len())
                .filter(|&i| {
                    (lends(i)
                        || matches!(resolved.params[i].1, Type::Named { .. })
                        || (mutual && invariant_of.contains_key(&(*id, i))))
                        && mir_fn.params.get(i).is_some()
                })
                .collect();
            if !open.is_empty() {
                candidates.push((*id, open));
            }
            continue;
        }
        let by_value = owned_collection_param_names(mir_fn, &resolved.params, ctx);
        let mut abi = Vec::with_capacity(resolved.params.len());
        let mut open = Vec::new();
        for (i, (name, ty)) in resolved.params.iter().enumerate() {
            let taken = !should_borrow_param(ty) || by_value.contains(&aver_name_to_rust(name));
            if !taken
                && (matches!(ty, Type::Named { .. } | Type::Result(..) | Type::List(_))
                    || is_owned_collection_candidate(ty)
                    || lists.contains(&(*id, i)))
                && mir_fn.params.get(i).is_some()
            {
                open.push(i);
            }
            abi.push(taken);
        }
        owned.insert(*id, abi);
        if !open.is_empty() {
            candidates.push((*id, open));
        }
    }
    let movable: HashMap<crate::ir::FnId, HashSet<usize>> = candidates
        .iter()
        .filter_map(|(id, _)| {
            program.fn_by_id(*id).map(|mir_fn| {
                (
                    *id,
                    crate::ir::mir::field_moves::movable_projections(
                        &mir_fn.body.node,
                        &program.builtins,
                    ),
                )
            })
        })
        .collect();
    let in_place = crate::ir::mir::field_moves::in_place_collection_params(program);
    let mut consuming = owned.clone();
    for (id, len) in &loops {
        let returns = |i: usize| {
            program.fn_by_id(*id).is_some_and(|mir_fn| {
                mir_fn.params.get(i).is_some_and(|param| {
                    result_hands_on(&mir_fn.body.node, param.local, &program.builtins)
                })
            })
        };
        consuming.insert(*id, (0..*len).map(returns).collect());
    }
    // A mutual invariant some member already consumes is taken by value
    // across its group (see [`mutual_tco_invariants`]).
    let take_invariant =
        |k: usize,
         owned: &mut HashMap<crate::ir::FnId, Vec<bool>>,
         consuming: &mut HashMap<crate::ir::FnId, Vec<bool>>| {
            for &(member, index) in &invariants[k] {
                for facts in [owned.get_mut(&member), consuming.get_mut(&member)]
                    .into_iter()
                    .flatten()
                {
                    if let Some(fact) = facts.get_mut(index) {
                        *fact = true;
                    }
                }
            }
        };
    for (k, at) in invariants.iter().enumerate() {
        if at
            .iter()
            .any(|(member, index)| consuming.get(member).and_then(|f| f.get(*index)) == Some(&true))
        {
            take_invariant(k, &mut owned, &mut consuming);
        }
    }
    // Whether a param consumes its value reads only the facts of the
    // functions its body calls, so after the first round only the callers of
    // a function that just graduated a param are looked at again.
    let candidate_of: HashMap<crate::ir::FnId, usize> = candidates
        .iter()
        .enumerate()
        .map(|(k, (id, _))| (*id, k))
        .collect();
    let mut pending: Vec<usize> = (0..candidates.len()).collect();
    loop {
        let mut graduated = Vec::new();
        for &k in &pending {
            let (id, open) = &candidates[k];
            let Some(mir_fn) = program.fn_by_id(*id) else {
                continue;
            };
            for &i in open {
                if consuming[id][i] {
                    continue;
                }
                let consumption = Consumption {
                    slot: mir_fn.params[i].local,
                    fn_id: *id,
                    param: i,
                    codegen: ctx,
                    owned: &owned,
                    consuming: &consuming,
                    movable: &movable[id],
                    in_place: &in_place,
                    builtins: &program.builtins,
                    takes_list_apart: lists.contains(&(*id, i)),
                    takes_node_apart: thins.contains(&(*id, i)),
                };
                if consumes_local(&mir_fn.body.node, &consumption) {
                    graduated.push((*id, i));
                }
            }
        }
        if graduated.is_empty() {
            break;
        }
        // A mutual invariant one member consumes is taken by value by the
        // whole group, so the callers of every member look again.
        let mut changed: Vec<crate::ir::FnId> = graduated.iter().map(|(id, _)| *id).collect();
        for &(id, i) in &graduated {
            if let Some(&k) = invariant_of.get(&(id, i)) {
                changed.extend(invariants[k].iter().map(|(member, _)| *member));
            }
        }
        pending = changed
            .iter()
            .flat_map(|id| calls.by_callee.get(id).into_iter().flatten())
            .filter_map(|(caller, _)| candidate_of.get(caller).copied())
            .collect();
        pending.sort_unstable();
        pending.dedup();
        for (id, i) in graduated {
            if let Some(facts) = consuming.get_mut(&id) {
                facts[i] = true;
            }
            if let Some(&k) = invariant_of.get(&(id, i)) {
                take_invariant(k, &mut owned, &mut consuming);
            }
            // A mutual tail-call group otherwise keeps the wrapper ABI it
            // was given.
            if !ctx.mutual_tco_members.contains(&id)
                && let Some(abi) = owned.get_mut(&id)
            {
                abi[i] = true;
            }
        }
    }
    owned
}

/// Whether `expr` hands the local in `slot` itself to a built-in, an
/// intrinsic or a function value. Their Rust forms take their arguments as
/// they are written (a list builder by value, for one), so a loop param read
/// there stays owned.
fn builtin_takes_local(expr: &MirExpr, slot: LocalId, builtins: &[String]) -> bool {
    let direct = match expr {
        MirExpr::Call(call) => {
            !matches!(call.node.callee, MirCallee::Fn(_))
                && call.node.args.iter().enumerate().any(|(i, arg)| {
                    local_of(&arg.node).is_some_and(|local| local.slot == slot)
                        && !(i == 0 && builtin_only_reads(&call.node.callee, builtins))
                        && !reads_argument_in_place(&call.node.callee, i, builtins)
                })
        }
        _ => false,
    };
    let mut found = direct;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || builtin_takes_local(child, slot, builtins);
    });
    found
}

/// Whether `expr` matches the local in `slot` at its last use against an
/// `Option` or `Result` arm that binds the payload. Matched by value, the
/// payload moves out; matched through a borrow, the whole value is cloned
/// first, so a loop keeps such a param by value.
fn unwrapped_at_last_use(expr: &MirExpr, slot: LocalId) -> bool {
    if let MirExpr::Match(m) = expr
        && local_of(&m.node.subject.node).is_some_and(|l| l.slot == slot && l.last_use)
        && m.node.arms.iter().any(|arm| {
            matches!(&arm.pattern, MirPattern::Ctor { ctor: MirCtor::Builtin(_), bindings, .. }
                if !bindings.is_empty())
        })
    {
        return true;
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || unwrapped_at_last_use(child, slot);
    });
    found
}

/// Whether `callee` is a list built-in that reads the list it is given first
/// through a borrow and makes its result as a view or a count of it
/// (`List.drop`, `List.take`, `List.len`).
fn reads_list_in_place(callee: &MirCallee, builtins: &[String]) -> bool {
    let MirCallee::Builtin(id) = callee else {
        return false;
    };
    matches!(
        builtins.get(id.0 as usize).map(String::as_str),
        Some("List.drop" | "List.take" | "List.len")
    )
}

/// Whether `callee` is a built-in that only reads the collection it is given
/// first and takes it borrowed as it is (`Vector.get(v, i)` on
/// `v: &AverVector`).
pub(super) fn builtin_only_reads(callee: &MirCallee, builtins: &[String]) -> bool {
    let MirCallee::Builtin(id) = callee else {
        return false;
    };
    matches!(
        builtins.get(id.0 as usize).map(String::as_str),
        Some("Vector.get" | "Vector.len" | "List.len" | "Map.get" | "Map.has" | "Map.len")
    )
}

/// The `String` params of a function that is not a tail-call loop which its
/// body only reads in place: as the text a string built-in reads
/// (`String.len(s)`, `String.slice(s, ..)`, an indexed read) or as an operand
/// of `==` or `!=`. Rust borrows them (`s: &AverStr`), so a caller that keeps
/// the string lends it instead of counting a copy for every call.
pub(super) fn lent_string_params(
    mir_fn: &crate::ir::mir::MirFn,
    params: &[(String, Type)],
    builtins: &[String],
) -> HashSet<String> {
    params
        .iter()
        .zip(&mir_fn.params)
        .filter(|((_, ty), param)| {
            matches!(ty, Type::Str)
                && reads_string_in_place(&mir_fn.body.node, param.local, builtins)
        })
        .map(|((name, _), _)| aver_name_to_rust(name))
        .collect()
}

/// [`lent_string_params`] as the whole program decided it (see
/// [`compute_lent_strings`]): also the params handed on to a param of another
/// function that lends it. Falls back to the function's own body where the
/// program facts were not computed.
pub(super) fn lent_string_params_in(
    ctx: &CodegenContext,
    mir_fn: &crate::ir::mir::MirFn,
    params: &[(String, Type)],
    builtins: &[String],
) -> HashSet<String> {
    let Some(facts) = ctx.rust_lent_strings.get(&mir_fn.fn_id) else {
        return lent_string_params(mir_fn, params, builtins);
    };
    params
        .iter()
        .zip(facts)
        .filter(|(_, lent)| **lent)
        .map(|((name, _), _)| aver_name_to_rust(name))
        .collect()
}

/// Which `String` params each function only reads in place, the program
/// over: as [`lent_string_params`] reads one body, and besides handed to a
/// param that is lent itself, of another function or, unchanged in its own
/// place, of the loop's next step. A loop that only reads its text then
/// takes it as `&AverStr`, and the functions that only pass the text on to
/// it lend theirs too, where each call counted a copy of the string and
/// dropped it again. Starts from every `String` param and drops the ones a
/// body reads otherwise until none changes, so a cycle of functions that
/// only pass a string around lends it the whole way. Mutual tail-call groups
/// and a guest entry keep the ABI they have.
pub(super) fn compute_lent_strings(ctx: &CodegenContext) -> HashMap<crate::ir::FnId, Vec<bool>> {
    let Some(program) = ctx.mir_program.as_ref() else {
        return HashMap::new();
    };
    let mut lent: HashMap<crate::ir::FnId, Vec<bool>> = HashMap::new();
    for (id, mir_fn) in program.iter() {
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        if ctx.mutual_tco_members.contains(id)
            || ctx.guest_entry.as_deref() == Some(resolved.name.as_str())
            || resolved.params.len() != mir_fn.params.len()
        {
            continue;
        }
        let flags: Vec<bool> = resolved
            .params
            .iter()
            .map(|(_, ty)| matches!(ty, Type::Str))
            .collect();
        if flags.iter().any(|f| *f) {
            lent.insert(*id, flags);
        }
    }
    loop {
        let mut dropped = Vec::new();
        for (id, flags) in &lent {
            let Some(mir_fn) = program.fn_by_id(*id) else {
                continue;
            };
            for (i, flag) in flags.iter().enumerate() {
                if !*flag {
                    continue;
                }
                let lent_at = |callee: crate::ir::FnId, j: usize, tail: bool| {
                    if tail && callee == *id {
                        return j == i;
                    }
                    lent.get(&callee)
                        .and_then(|f| f.get(j))
                        .copied()
                        .unwrap_or(false)
                };
                if !reads_string_in_place_by(
                    &mir_fn.body.node,
                    mir_fn.params[i].local,
                    &program.builtins,
                    &lent_at,
                ) {
                    dropped.push((*id, i));
                }
            }
        }
        if dropped.is_empty() {
            break;
        }
        for (id, i) in dropped {
            if let Some(f) = lent.get_mut(&id).and_then(|f| f.get_mut(i)) {
                *f = false;
            }
        }
    }
    lent
}

/// Whether `callee` reads the text it is given first in place, and its other
/// arguments as they are (see [`lent_string_params`]): a string built-in, or
/// an indexed read, which reads the hidden `String.Index` second in place too.
fn reads_text_in_place(callee: &MirCallee, builtins: &[String]) -> bool {
    match callee {
        MirCallee::Builtin(id) => matches!(
            builtins.get(id.0 as usize).map(String::as_str),
            Some(
                "String.len"
                    | "String.byteLength"
                    | "String.charAt"
                    | "String.slice"
                    | "String.startsWith"
                    | "String.endsWith"
                    | "String.contains"
                    | "String.split"
                    | "String.trim"
                    | "String.toLower"
                    | "String.toUpper"
            )
        ),
        // The code of a one-character string, which a match on such
        // literals compares (`aver_rt::str_code1(&s)`).
        MirCallee::Intrinsic(intrinsic) => matches!(
            intrinsic,
            BuiltinIntrinsic::StrCode1
                | BuiltinIntrinsic::StrCode1Lower
                | BuiltinIntrinsic::StrCode1Upper
                | BuiltinIntrinsic::StrIndexBuild
                | BuiltinIntrinsic::StrIndexCharAt
                | BuiltinIntrinsic::StrIndexCodeAt
                | BuiltinIntrinsic::StrIndexSlice
                | BuiltinIntrinsic::StrIndexLen
        ),
        _ => false,
    }
}

/// Whether the argument at `position` of `callee` is read in place: the
/// text of [`reads_text_in_place`], or the index an indexed read takes
/// second (`&{index}` in each of their Rust forms).
fn reads_argument_in_place(callee: &MirCallee, position: usize, builtins: &[String]) -> bool {
    let indexed = matches!(
        callee,
        MirCallee::Intrinsic(
            BuiltinIntrinsic::StrIndexCharAt
                | BuiltinIntrinsic::StrIndexCodeAt
                | BuiltinIntrinsic::StrIndexSlice
                | BuiltinIntrinsic::StrIndexLen
        )
    );
    (position == 0 && reads_text_in_place(callee, builtins)) || (position == 1 && indexed)
}

/// Whether every read of the `String` local in `slot` within `expr` is one
/// [`lent_string_params`] allows.
fn reads_string_in_place(expr: &MirExpr, slot: LocalId, builtins: &[String]) -> bool {
    reads_string_in_place_by(expr, slot, builtins, &|_, _, _| false)
}

/// [`reads_string_in_place`], where the local may also be handed to param
/// `j` of `callee` when `lent_at(callee, j, tail)` says that param is lent;
/// `tail` tells a tail call.
fn reads_string_in_place_by(
    expr: &MirExpr,
    slot: LocalId,
    builtins: &[String],
    lent_at: &dyn Fn(crate::ir::FnId, usize, bool) -> bool,
) -> bool {
    let is_slot = |e: &MirExpr| local_of(e).is_some_and(|local| local.slot == slot);
    let recur = |e: &MirExpr| reads_string_in_place_by(e, slot, builtins, lent_at);
    match expr {
        MirExpr::Local(local) => local.node.slot != slot,
        // A branch of `(a, b)!` runs on another thread.
        MirExpr::IndependentProduct(_) => false,
        MirExpr::Call(call) if reads_text_in_place(&call.node.callee, builtins) => call
            .node
            .args
            .iter()
            .enumerate()
            .all(|(i, arg)| (i == 0 && is_slot(&arg.node)) || recur(&arg.node)),
        MirExpr::Call(call) if matches!(call.node.callee, MirCallee::Fn(_)) => {
            let MirCallee::Fn(callee) = call.node.callee else {
                return false;
            };
            call.node.args.iter().enumerate().all(|(j, arg)| {
                (is_slot(&arg.node) && lent_at(callee, j, false)) || recur(&arg.node)
            })
        }
        MirExpr::TailCall(call) => call.node.args.iter().enumerate().all(|(j, arg)| {
            (is_slot(&arg.node) && lent_at(call.node.target, j, true)) || recur(&arg.node)
        }),
        MirExpr::BinOp(op) if matches!(op.node.op, BinOp::Eq | BinOp::Neq) => {
            [&op.node.lhs, &op.node.rhs]
                .iter()
                .all(|side| is_slot(&side.node) || recur(&side.node))
        }
        // A match of the string against literals only compares it, unless an
        // arm binds the whole string by name.
        MirExpr::Match(m) if is_slot(&m.node.subject.node) => m.node.arms.iter().all(|arm| {
            matches!(
                arm.pattern,
                MirPattern::Wildcard | MirPattern::Literal(crate::ast::Literal::Str(_))
            ) && recur(&arm.body.node)
        }),
        _ => {
            let mut only = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                only = only && recur(child);
            });
            only
        }
    }
}

/// Whether the `String` a pattern binds into `slot` is read only in place in
/// `body` (see [`lent_string_params`]), where it may also be handed to a
/// lent param of another function: the arm then borrows it out of the node
/// (`let s = &fields.1;`) instead of counting a copy (an atomic increment and
/// decrement on a node that every thread may share). A tail call takes its
/// args by value, so a string handed to one is copied.
fn string_binding_read_in_place(body: &MirExpr, slot: LocalId, ctx: &MirEmitCtx<'_>) -> bool {
    let Some(codegen) = ctx.codegen else {
        return false;
    };
    reads_string_in_place_by(body, slot, ctx.mir_builtins, &|callee, j, tail| {
        !tail && lent_string(codegen, callee, j)
    })
}

/// Whether `String` param `index` of `fn_id` is lent (see
/// [`compute_lent_strings`]).
fn lent_string(ctx: &CodegenContext, fn_id: crate::ir::FnId, index: usize) -> bool {
    ctx.rust_lent_strings
        .get(&fn_id)
        .and_then(|facts| facts.get(index))
        .copied()
        .unwrap_or(false)
}

/// Whether lone self-tail-recursive function `fn_id` borrows param `index`.
///
/// The loop rebinds its params on every step, so it used to take each one by
/// value, and a caller that kept the value cloned it at the call. A param the
/// loop only reads (it is never consumed, see [`consumes_local`], and the
/// result does not hand it on) is borrowed instead: `p: &T`, rebound to a
/// borrow of the next value, which the loop keeps in a slot of its own when
/// the step computes it (`p = &__p_hold`). The caller lends its value, and a
/// chain of callers that only passed it on no longer takes it by value.
pub(super) fn self_loop_lends(ctx: &CodegenContext, fn_id: crate::ir::FnId, index: usize) -> bool {
    !ctx.mutual_tco_members.contains(&fn_id)
        && ctx.resolved_program.fn_by_id(fn_id).is_some_and(|fd| {
            super::toplevel::resolved_fn_has_self_tailcall(fd)
                && fd.params.get(index).is_some_and(|(_, ty)| {
                    should_borrow_param(ty) || lent_string(ctx, fn_id, index)
                })
        })
        && ctx
            .rust_owned_record_params
            .get(&fn_id)
            .and_then(|abi| abi.get(index))
            .is_some_and(|by_value| !by_value)
}

/// Whether lone self-tail-recursive function `fn_id` walks param `index` from
/// a root it holds.
///
/// A loop that descends a sum (`fnOf(e) = match e App(_, f, _) -> fnOf(f);
/// _ -> e`) takes the value by value because it returns it, and rebinding the
/// param to a part copied the part and dropped the node it came out of: one
/// count up and one down on every step. Such a param keeps its by-value ABI,
/// but the loop holds the value it was given as a root and walks it by
/// borrow, the way a lent loop does: a step rebinds the borrow to a part, and
/// returning the param hands the root back when the loop never stepped, or
/// copies the part it reached. The param qualifies when the body consumes it
/// nowhere but in its result and every step passes it unchanged or a part a
/// match on it binds.
pub(super) fn self_loop_roots(
    ctx: &CodegenContext,
    mir_fn: &crate::ir::mir::MirFn,
    index: usize,
) -> bool {
    if ctx.mutual_tco_members.contains(&mir_fn.fn_id) || self_loop_lends(ctx, mir_fn.fn_id, index) {
        return false;
    }
    let Some(fd) = ctx.resolved_program.fn_by_id(mir_fn.fn_id) else {
        return false;
    };
    let Some(param) = mir_fn.params.get(index) else {
        return false;
    };
    let is_sum = fd.params.get(index).is_some_and(|(_, ty)| {
        matches!(ty, Type::Named { id, name } if matches!(
            super::representation::named_type_def(*id, name, ctx, None),
            Some(crate::ast::TypeDef::Sum { .. })
        ))
    });
    let mut steps = false;
    super::toplevel::resolved_fn_has_self_tailcall(fd)
        && is_sum
        && walked_only(&mir_fn.body.node, param.local, mir_fn.fn_id, index, true)
        && steps_to_parts(
            &mir_fn.body.node,
            param.local,
            mir_fn.fn_id,
            index,
            &HashSet::new(),
            &mut steps,
        )
        && steps
}

/// Whether `expr` uses the param in `slot` only as a loop walks it: as the
/// subject of a match, passed unchanged at `index` to a self tail call to
/// `fn_id`, or returned in tail position (`tail`).
fn walked_only(
    expr: &MirExpr,
    slot: LocalId,
    fn_id: crate::ir::FnId,
    index: usize,
    tail: bool,
) -> bool {
    let is_slot = |e: &MirExpr| matches!(e, MirExpr::Local(local) if local.node.slot == slot);
    match expr {
        MirExpr::Local(local) => local.node.slot != slot || tail,
        MirExpr::Match(m) => {
            (is_slot(&m.node.subject.node)
                || walked_only(&m.node.subject.node, slot, fn_id, index, false))
                && m.node
                    .arms
                    .iter()
                    .all(|arm| walked_only(&arm.body.node, slot, fn_id, index, tail))
        }
        MirExpr::IfThenElse(branches) => {
            walked_only(&branches.node.cond.node, slot, fn_id, index, false)
                && walked_only(&branches.node.then_branch.node, slot, fn_id, index, tail)
                && walked_only(&branches.node.else_branch.node, slot, fn_id, index, tail)
        }
        MirExpr::Let(let_expr) => {
            walked_only(&let_expr.node.value.node, slot, fn_id, index, false)
                && walked_only(&let_expr.node.body.node, slot, fn_id, index, tail)
        }
        MirExpr::TailCall(tc) if tail && tc.node.target == fn_id => {
            tc.node.args.iter().enumerate().all(|(i, arg)| {
                (i == index && is_slot(&arg.node))
                    || walked_only(&arg.node, slot, fn_id, index, false)
            })
        }
        _ => {
            let mut ok = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                ok = ok && walked_only(child, slot, fn_id, index, false);
            });
            ok
        }
    }
}

/// Whether every self tail call to `fn_id` in `expr` passes, at `index`, the
/// param in `slot` itself or a part a match on it binds (`parts`, the
/// binders of the enclosing arms of such matches). `steps` is set when one
/// passes a part.
fn steps_to_parts(
    expr: &MirExpr,
    slot: LocalId,
    fn_id: crate::ir::FnId,
    index: usize,
    parts: &HashSet<LocalId>,
    steps: &mut bool,
) -> bool {
    match expr {
        MirExpr::TailCall(tc) if tc.node.target == fn_id => {
            let arg_ok = match tc.node.args.get(index).map(|arg| &arg.node) {
                Some(MirExpr::Local(local)) if local.node.slot == slot => true,
                Some(MirExpr::Local(local)) if parts.contains(&local.node.slot) => {
                    *steps = true;
                    true
                }
                _ => false,
            };
            arg_ok
                && tc.node.args.iter().enumerate().all(|(i, arg)| {
                    i == index || steps_to_parts(&arg.node, slot, fn_id, index, parts, steps)
                })
        }
        MirExpr::Match(m) if matches!(&m.node.subject.node, MirExpr::Local(local) if local.node.slot == slot) => {
            m.node.arms.iter().all(|arm| {
                let mut bound = Vec::new();
                pattern_binder_slots(&arm.pattern, &mut bound);
                let mut inner = parts.clone();
                inner.extend(bound.into_iter().map(|(slot, _)| slot));
                steps_to_parts(&arm.body.node, slot, fn_id, index, &inner, steps)
            })
        }
        _ => {
            let mut ok = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                ok = ok && steps_to_parts(child, slot, fn_id, index, parts, steps);
            });
            ok
        }
    }
}

/// Which params of each mutual tail-call member its wrapper takes by value.
///
/// Every arm of the trampoline holds its params by value, so a wrapper that
/// borrows a record or collection has to clone it into the trampoline's
/// state, and while the caller's copy lives every in-place update of a Map
/// in it copies the Map. Taken by value, a caller at its last use moves the
/// value in and nothing is cloned; a caller that keeps it clones at the call
/// instead of in the wrapper, which costs the same. The group's invariants
/// (params every member hands on unchanged) start borrowed: the trampoline
/// reads them through `&T` for the whole run and never needs its own copy.
/// One that some member consumes (see [`mutual_tco_invariants`]) is taken
/// by value by every member instead, once the ownership fixpoint finds it.
fn mutual_tco_value_params(ctx: &CodegenContext) -> HashMap<crate::ir::FnId, Vec<bool>> {
    let members: Vec<&crate::ir::hir::ResolvedFnDef> = ctx
        .mutual_tco_members
        .iter()
        .filter_map(|id| ctx.resolved_program.fn_by_id(*id))
        .collect();
    let mut out = HashMap::new();
    for group in crate::call_graph::tailcall_scc_components_resolved(&members) {
        let invariants = super::toplevel::compute_resolved_rc_params(&group);
        let invariant_names: HashSet<&str> = invariants
            .iter()
            .filter_map(|&i| group[0].params.get(i).map(|(name, _)| name.as_str()))
            .collect();
        for fd in &group {
            let by_value = fd
                .params
                .iter()
                .map(|(name, ty)| {
                    should_borrow_param(ty) && !invariant_names.contains(name.as_str())
                })
                .collect();
            out.insert(fd.fn_id, by_value);
        }
    }
    out
}

/// The invariants of every mutual tail-call group that are not Copy, one
/// entry each: where every member of the group holds it, by position.
///
/// Such an invariant is read through `&T` for the whole run, so a member
/// that consumes it (writes it in place, hands it to a by-value callee or
/// returns it) has to copy it. The ownership fixpoint takes one that some
/// member consumes by value in every member instead: it then travels in the
/// trampoline's state and moves from bounce to bounce like any other param,
/// and the member that consumes it owns it. An invariant some bounce still
/// reads after handing it on (`b(s, n - 1, s.size)`) is left out: carried by
/// value, every such bounce would copy it, where the borrow copies it once,
/// at the exit that consumes it.
fn mutual_tco_invariants(ctx: &CodegenContext) -> Vec<Vec<(crate::ir::FnId, usize)>> {
    let Some(program) = ctx.mir_program.as_ref() else {
        return Vec::new();
    };
    let members: Vec<&crate::ir::hir::ResolvedFnDef> = ctx
        .mutual_tco_members
        .iter()
        .filter_map(|id| ctx.resolved_program.fn_by_id(*id))
        .collect();
    let mut out = Vec::new();
    for group in crate::call_graph::tailcall_scc_components_resolved(&members) {
        for index in super::toplevel::compute_resolved_rc_params(&group) {
            let Some((name, _)) = group[0].params.get(index) else {
                continue;
            };
            let at: Vec<(crate::ir::FnId, usize)> = group
                .iter()
                .filter_map(|fd| {
                    let position = fd.params.iter().position(|(other, _)| other == name)?;
                    Some((fd.fn_id, position))
                })
                .collect();
            let position: HashMap<crate::ir::FnId, usize> = at.iter().copied().collect();
            let moves = |mir_fn: &crate::ir::mir::MirFn| {
                let mut calls = Vec::new();
                collect_fn_calls(&mir_fn.body.node, &mut calls);
                calls.iter().all(|&(target, args)| {
                    position.get(&target).is_none_or(|&index| {
                        matches!(args.get(index).map(|arg| &arg.node),
                            Some(MirExpr::Local(local)) if local.node.last_use)
                    })
                })
            };
            if at.len() == group.len()
                && group
                    .iter()
                    .all(|fd| program.fn_by_id(fd.fn_id).is_some_and(moves))
            {
                out.push(at);
            }
        }
    }
    out
}

/// Whether mutual tail-call member `fn_id` takes param `index`, which would
/// otherwise be borrowed, by value (see [`mutual_tco_value_params`]).
pub(super) fn mutual_param_by_value(
    ctx: &CodegenContext,
    fn_id: crate::ir::FnId,
    index: usize,
) -> bool {
    ctx.mutual_tco_members.contains(&fn_id)
        && ctx
            .rust_owned_record_params
            .get(&fn_id)
            .and_then(|params| params.get(index))
            .copied()
            .unwrap_or(false)
}

/// What [`consumes_local`] reads besides the expression: the by-value
/// callee positions so far, the body's movable projections, the Map/Vector
/// params updated in place and the builtin names.
struct Consumption<'a> {
    slot: LocalId,
    /// The function and the index of the param being decided.
    fn_id: crate::ir::FnId,
    param: usize,
    codegen: &'a CodegenContext,
    owned: &'a HashMap<crate::ir::FnId, Vec<bool>>,
    /// The by-value positions whose callee consumes the value: `owned`
    /// without the positions a tail-call loop takes by value only for its
    /// loop.
    consuming: &'a HashMap<crate::ir::FnId, Vec<bool>>,
    movable: &'a HashSet<usize>,
    in_place: &'a HashMap<crate::ir::FnId, Vec<bool>>,
    builtins: &'a [String],
    /// Whether a `List` local taken apart at its last use (see
    /// [`list_match_takes_apart`]) counts as consumed: only for a param
    /// [`list_param_fed_owned`] admits.
    takes_list_apart: bool,
    /// Whether a match that takes the node of the local apart and builds on
    /// it (see [`thin_match_takes_fields`]) counts as consuming it: only for
    /// a param [`thin_param_fed_owned`] admits.
    takes_node_apart: bool,
}

/// Whether `expr` consumes the local in `slot`: updates it as the base of a
/// record update that reads it for the last time, passes it at its last use
/// as the target of `Map.set`, `Map.remove` or `Vector.set` (including the
/// self-keep `Option.withDefault(Vector.set(v, ..), v)`) or to a callee
/// position `owned` says is by value (for a Map/Vector, one the callee also
/// updates in place), or moves a field out of it into a by-value record
/// param, a Map/Vector param updated in place, or the target of `Map.set`,
/// `Map.remove` or `Vector.set`, or stores it at its last use, or moves a
/// record, Map or Vector field out of it, into a record, constructor, tuple,
/// list or a built-in that keeps it (the element of `Vector.set`, the key or
/// value of `Map.set`, the head of `List.prepend`). A param returned bare is taken by value before this runs (see
/// [`result_hands_on`]).
fn consumes_local(expr: &MirExpr, cx: &Consumption<'_>) -> bool {
    let slot = cx.slot;
    let last_use_of =
        |arg: &MirExpr| local_of(arg).is_some_and(|local| local.slot == slot && local.last_use);
    let moves_field = |arg: &Spanned<MirExpr>| {
        matches!(arg.node, MirExpr::Project(_))
            && cx.movable.contains(&(&arg.node as *const MirExpr as usize))
            && super::ownership::projection_root_local(&arg.node)
                .is_some_and(|root| root.slot == slot)
    };
    let fact = |facts: &HashMap<crate::ir::FnId, Vec<bool>>, callee, index: usize| {
        facts
            .get(&callee)
            .and_then(|abi| abi.get(index))
            .copied()
            .unwrap_or(false)
    };
    // A field is worth moving into a record param the callee consumes, or
    // into a Map/Vector param it updates in place; a param that only reads
    // the field gains nothing from owning it, and borrowing the record and
    // cloning the field costs less than the caller cloning the record.
    let takes_field = |callee, index: usize, arg: &Spanned<MirExpr>| match arg.ty() {
        Some(Type::Named { .. }) => fact(cx.consuming, callee, index),
        Some(Type::Map(..) | Type::Vector(_)) => {
            fact(cx.owned, callee, index) && fact(cx.in_place, callee, index)
        }
        _ => false,
    };
    // The local itself, at its last use, is worth handing to a by-value
    // record param; a Map/Vector param must also be updated in place, for
    // the same reason as a field above.
    let takes_local = |callee, index: usize, arg: &Spanned<MirExpr>| match arg.ty() {
        Some(Type::Map(..) | Type::Vector(_)) => {
            fact(cx.owned, callee, index) && fact(cx.in_place, callee, index)
        }
        _ => fact(cx.owned, callee, index),
    };
    let hands_over = |callee: crate::ir::FnId, args: &[Spanned<MirExpr>]| {
        args.iter().enumerate().any(|(index, arg)| {
            (last_use_of(&arg.node) && takes_local(callee, index, arg))
                || (moves_field(arg) && takes_field(callee, index, arg))
        })
    };
    let builtin = |callee: &MirCallee| match callee {
        MirCallee::Builtin(id) => cx.builtins.get(id.0 as usize).map(String::as_str),
        _ => None,
    };
    // A built-in that keeps a value it is given (the element `Vector.set`
    // stores, the key and value of `Map.set`, the head `List.prepend` puts in
    // a node) owns it: the local at its last use, which a borrowed param
    // would have to clone, or a record field moved out of it.
    let stores = |arg: &Spanned<MirExpr>| {
        last_use_of(&arg.node)
            || (moves_field(arg)
                && matches!(
                    arg.ty(),
                    Some(Type::Named { .. } | Type::Map(..) | Type::Vector(_))
                ))
    };
    match expr {
        MirExpr::Call(call) => {
            let handed = match call.node.callee {
                MirCallee::Fn(callee) => hands_over(callee, &call.node.args),
                MirCallee::Builtin(_) => match builtin(&call.node.callee) {
                    Some(name @ ("Map.set" | "Map.remove" | "Vector.set")) => {
                        call.node
                            .args
                            .first()
                            .is_some_and(|target| moves_field(target) || last_use_of(&target.node))
                            || (name != "Map.remove" && call.node.args.iter().skip(1).any(stores))
                    }
                    // `List.prepend(x, rest)` keeps `x` in the new node,
                    // and grows `rest` itself when it is handed over at its
                    // last use: a list of octets built by prepending writes
                    // the byte past its end, which a borrowed `rest` cannot.
                    Some("List.prepend") => {
                        call.node.args.first().is_some_and(stores)
                            || call
                                .node
                                .args
                                .get(1)
                                .is_some_and(|rest| last_use_of(&rest.node))
                    }
                    // The self-keep fusion `Option.withDefault(Vector.set(v,
                    // ..), v)` updates `v` in place and reads it last in the
                    // default, so the update's own read is not the last one.
                    Some("Option.withDefault") => {
                        // `Some(last_use)` when `arg` reads the local.
                        let reads_slot = |arg: &MirExpr| {
                            local_of(arg)
                                .filter(|local| local.slot == slot)
                                .map(|local| local.last_use)
                        };
                        match call.node.args.as_slice() {
                            [update, default] => match &update.node {
                                MirExpr::Call(inner)
                                    if builtin(&inner.node.callee) == Some("Vector.set") =>
                                {
                                    match (
                                        inner.node.args.first().and_then(|t| reads_slot(&t.node)),
                                        reads_slot(&default.node),
                                    ) {
                                        (Some(target), Some(kept)) => target || kept,
                                        _ => false,
                                    }
                                }
                                _ => false,
                            },
                            _ => false,
                        }
                    }
                    _ => false,
                },
                _ => false,
            };
            handed
                || call
                    .node
                    .args
                    .iter()
                    .any(|arg| consumes_local(&arg.node, cx))
        }
        MirExpr::TailCall(call) => {
            hands_over(call.node.target, &call.node.args)
                || call
                    .node
                    .args
                    .iter()
                    .any(|arg| consumes_local(&arg.node, cx))
        }
        // `match Vector.set(v, i, x)` that moves `v` (see `local_set_moves`).
        MirExpr::Match(m)
            if crate::ir::mir::field_moves::local_vector_set_match(&m.node, cx.builtins)
                .is_some_and(|set| set_moves_local(&m.node, &set, slot)) =>
        {
            true
        }
        // A match on the local at its last use moves the parts its arms
        // bind out of it: a Map, Vector or record part an arm consumes (a
        // Map or Vector updated in place, a record stored or handed to a
        // by-value param) consumes the local, as a field moved out of it
        // would; so a function that unwraps a `Result` it was given and
        // keeps what it holds takes the `Result` by value. A list it takes
        // apart is consumed as a whole.
        MirExpr::Match(m) if last_use_of(&m.node.subject.node) => {
            (cx.takes_list_apart && list_match_takes_apart(&m.node))
                || (cx.takes_node_apart && thin_match_takes_fields(&m.node, cx))
                || m.node.arms.iter().any(|arm| {
                    let mut binders = Vec::new();
                    moved_parts(&arm.pattern, cx.codegen, &mut binders);
                    binders.into_iter().any(|binder| {
                        matches!(
                            read_type(&arm.body.node, binder),
                            Some(Type::Map(..) | Type::Vector(_) | Type::Named { .. })
                        ) && consumes_local(
                            &arm.body.node,
                            &Consumption {
                                slot: binder,
                                ..*cx
                            },
                        )
                    }) || consumes_local(&arm.body.node, cx)
                })
        }
        // An update keeps the values it is given as a record does: the
        // local at its last use stored in a field (`P.update(q, out = out)`).
        MirExpr::RecordUpdate(update) => {
            (local_of(&update.node.base.node).is_some_and(|base| base.slot == slot)
                && crate::ir::mir::field_moves::update_base_is_final(&update.node))
                || consumes_local(&update.node.base.node, cx)
                || update.node.updates.iter().any(|field| {
                    last_use_of(&field.value.node) || consumes_local(&field.value.node, cx)
                })
        }
        _ => {
            // A record, constructor, tuple or list keeps what it is given:
            // the local at its last use, or a record, Map or Vector field
            // moved out of it, which a borrowed param would have to clone.
            let parts: Vec<&Spanned<MirExpr>> = match expr {
                MirExpr::RecordCreate(record) => record
                    .node
                    .fields
                    .iter()
                    .map(|field| &field.value)
                    .collect(),
                MirExpr::Construct(ctor) => ctor.node.args.iter().collect(),
                MirExpr::Tuple(items) | MirExpr::List(items) => items.iter().collect(),
                _ => Vec::new(),
            };
            let mut found = parts.iter().any(|part| {
                last_use_of(&part.node)
                    || (moves_field(part)
                        && matches!(
                            part.ty(),
                            Some(Type::Named { .. } | Type::Map(..) | Type::Vector(_))
                        ))
            });
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                found = found || consumes_local(child, cx);
            });
            found
        }
    }
}

/// Whether a match on the local at its last use takes the fields out of
/// the node of a thin sum and builds a node of the sum in its place (see
/// [`takes_from_subject`]), which consumes the local as a field moved out
/// of it would: every arm matches a constructor of the sum or `_`, and some
/// arm applies a constructor of the sum and reads every field it binds
/// where an owned value is needed (see [`owns_every_binding`]), asked with
/// the by-value facts so far. Taken by value, the param's node is then
/// taken apart in place and its memory built on; borrowed, every field the
/// arm binds would be cloned and the node kept by the caller. A function
/// that only reads the value (a sum, a search) keeps borrowing it: taking
/// it by value would cost its callers a copy of the pointer and the arms a
/// copy of each field for nothing.
fn thin_match_takes_fields(m: &MirMatch, cx: &Consumption<'_>) -> bool {
    if reuse_level() == Reuse::Off {
        return false;
    }
    let program = cx.codegen.mir_program.as_ref();
    // The borrow mask of a callee as `param_borrow_mask` will give it once
    // the facts are final: a param that should be borrowed and is not taken
    // by value so far, or a lent string. The param being decided is taken
    // as by value: were it, a field handed to it would be an owned read,
    // which is what makes it so (a map over a tree hands each subtree to
    // the function itself).
    let mask = |id: crate::ir::FnId| {
        let Some(resolved) = cx.codegen.resolved_program.fn_by_id(id) else {
            return Vec::new();
        };
        let lent = program
            .and_then(|program| program.fn_by_id(id))
            .filter(|_| !cx.codegen.mutual_tco_members.contains(&id))
            .map(|mir_fn| lent_string_params_in(cx.codegen, mir_fn, &resolved.params, cx.builtins))
            .unwrap_or_default();
        resolved
            .params
            .iter()
            .enumerate()
            .map(|(i, (name, ty))| {
                let by_value = (id == cx.fn_id && i == cx.param)
                    || cx
                        .owned
                        .get(&id)
                        .and_then(|abi| abi.get(i))
                        .copied()
                        .unwrap_or(false);
                (should_borrow_param(ty) && !by_value) || lent.contains(&aver_name_to_rust(name))
            })
            .collect()
    };
    let facts = BorrowFacts {
        mask: &mask,
        movable: cx.movable,
        builtins: cx.builtins,
        codegen: Some(cx.codegen),
    };
    thin_match_takes(m, &facts, true)
}

/// The locals `pattern` binds by moving them out of an owned subject: the
/// whole value, the parts of a tuple, of an `Option` or `Result` and of a
/// user constructor that keeps its fields inline. A list pattern and a
/// constructor whose fields sit in a thin node clone what they bind.
fn moved_parts(pattern: &MirPattern, ctx: &CodegenContext, out: &mut Vec<LocalId>) {
    match pattern {
        MirPattern::Bind(slot, _) => out.push(*slot),
        MirPattern::Tuple(items) => items.iter().for_each(|item| moved_parts(item, ctx, out)),
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(_),
            bindings,
            ..
        } => out.extend(bindings.iter().copied()),
        MirPattern::Ctor {
            ctor: MirCtor::User(ctor_id),
            bindings,
            ..
        } => {
            let id = ctx.symbol_table.ctor_entry(*ctor_id).owning_type;
            if !super::representation::type_is_thin(id, ctx) {
                out.extend(bindings.iter().copied());
            }
        }
        MirPattern::Cons { .. }
        | MirPattern::Wildcard
        | MirPattern::Literal(_)
        | MirPattern::EmptyList => {}
    }
}

/// The legacy representation-backed `Tcp.Connection` carrier maps to its
/// flat root alias. Capability-owned represented records such as
/// `Terminal.Size` take the ordinary module-qualified path below.
fn builtin_dotted_record_rename(type_name: &str) -> Option<&'static str> {
    match type_name {
        "Tcp.Connection" => Some("Tcp_Connection"),
        _ => None,
    }
}

/// Mirror of `RustSourceCallCtx::resolve_module_call` in
/// `toplevel.rs`: find the longest registered module prefix
/// inside a dotted name. Returns `(prefix, suffix)` on hit,
/// `None` when no registered prefix matches.
fn resolve_module_call<'a>(
    dotted: &'a str,
    module_prefixes: &HashSet<String>,
) -> Option<(&'a str, &'a str)> {
    let mut best: Option<(&str, &str)> = None;
    for (dot_idx, _) in dotted.match_indices('.') {
        let prefix = &dotted[..dot_idx];
        let suffix = &dotted[dot_idx + 1..];
        if module_prefixes.contains(prefix)
            && best.is_none_or(|existing| prefix.len() > existing.0.len())
        {
            best = Some((prefix, suffix));
        }
    }
    best
}

/// Resolve a bare record `type_name` (`"Note"`) to the Rust path that
/// names its struct. For a type defined in a `depends`-ed module the
/// symbol table carries a scoped [`TypeKey`] (`scope = "Apps.Notepad.
/// Store"`), so the canonical name is dotted and routes through
/// [`resolve_module_call`] to the module-mangled path
/// (`crate::aver_generated::apps::notepad::store::Note`). For an
/// entry-scope type (`scope = None`) the canonical name is bare and
/// no qualification is needed, so this returns `None` and the caller
/// keeps the verbatim name (resolved in scope by the entry module's
/// own `use`).
///
/// This is the verify-test-path sibling of the `Construct(User)`
/// emit's module-path mangling: a `RecordCreate`/`RecordUpdate` of a
/// cross-module type inside a `#[cfg(test)]` verify module has no
/// glob `use` bringing the dep type into scope, so the reference must
/// be fully qualified. Reuses [`resolve_module_call`] +
/// [`module_prefix_to_rust_path`], the same helpers the runtime
/// cross-module ctor / fn-ref emit uses.
///
/// Identity comes only from `MirRecordCreate.type_id` (the resolver's precise
/// handle — robust against two dep modules sharing a bare type name). A node
/// without identity keeps its source spelling; codegen never searches the
/// whole program by bare name.
fn qualify_record_type(
    type_id: Option<crate::ir::TypeId>,
    _type_name: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let entry = ctx.symbol_table.type_entry_if_present(type_id?)?;
    let canonical = entry.key.canonical();
    let (prefix, suffix) = resolve_module_call(&canonical, ctx.module_prefixes)?;
    Some(format!(
        "{}::{}",
        module_prefix_to_rust_path(prefix),
        suffix
    ))
}

/// Pick the Rust type name for a `RecordCreate` / `RecordUpdate`.
/// Precedence, mirroring HIR's verbatim-type-name shape plus the
/// new cross-module qualification:
///  1. built-in dotted record rename (`Tcp.Connection` →
///     `Tcp_Connection`),
///  2. module-qualified path for a `depends`-ed user record (so a
///     verify-test reference compiles without a glob `use`),
///  3. the verbatim source `type_name` (entry-scope records, in
///     scope via the entry module's own `use`).
fn mir_record_rust_type(
    type_id: Option<crate::ir::TypeId>,
    type_name: &str,
    ctx: &MirEmitCtx<'_>,
) -> String {
    if let Some(renamed) = builtin_dotted_record_rename(type_name) {
        return renamed.to_string();
    }
    if let Some(qualified) = qualify_record_type(type_id, type_name, ctx) {
        return qualified;
    }
    type_name.to_string()
}

/// Does this nominal type carry its `List<Int>` inhabitants as packed
/// bytes? A `Some(false)` and a `None` emit differently — `None` means the
/// question could not be answered, and the caller must refuse rather than
/// pick a representation.
///
/// The answer comes from the type's identity. When the identity is missing
/// the bare source name is a usable key ONLY while it misses the packed
/// table: `packed_sequence_layout_table` drops a name two modules disagree
/// about, so a name that is absent from it is absent for every declaration
/// of that name in the program, and "not packed" is the one answer it can
/// have. A name that HITS the table with no identity behind it is the
/// dangerous direction: the value would be re-typed as `PackedU8` on the
/// strength of a string, and the emitted `.to_int_list()` does not exist on
/// anything else. That is answered `None`, never `Some(true)`.
/// Whether a field read of a value of `base` renders as the field where it
/// lies (`r.f`): not out of a carrier held as a raw word, nor out of a packed
/// octet record, both of which convert the field as they read it.
pub(super) fn field_read_in_place(base: Option<&Type>, codegen: &CodegenContext) -> bool {
    let Some(Type::Named { id, name }) = base else {
        return true;
    };
    if super::carrier::storage_of(codegen, *id).is_some() {
        return false;
    }
    let bare = match id {
        Some(id) => codegen.symbol_table.type_entry(*id).key.name.clone(),
        None => name.rsplit('.').next().unwrap_or(name).to_string(),
    };
    !super::uses_packed(codegen, &bare)
}

fn packed_u8_carrier(
    type_id: Option<crate::ir::TypeId>,
    type_name: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<bool> {
    let Some(codegen) = ctx.codegen else {
        return Some(false);
    };
    if let Some(id) = type_id {
        let bare = ctx.symbol_table.type_entry(id).key.name.as_str();
        return Some(super::uses_packed(codegen, bare));
    }
    let bare = type_name.rsplit('.').next().unwrap_or(type_name);
    if super::uses_packed(codegen, bare) {
        return None;
    }
    Some(false)
}

/// The refusal text for a representation question the backend could not
/// answer. Loud by construction: a recorded `compile_error!` fails
/// `aver compile --target rust` with the type named, where guessing used to
/// emit a method call on a value that has no such method and say nothing.
fn unresolved_packed_carrier(type_name: &str, ctx: &MirEmitCtx<'_>) -> String {
    let message = format!(
        "the type `{type_name}` here has no resolved identity, and a type of that \
         name is stored as packed bytes — the Rust backend will not guess a value's \
         representation from its name; qualify the type or name its module in \
         `depends [...]`"
    );
    match ctx.codegen {
        // The program wrote a type name that resolves to nothing here, and
        // the sentence says how to fix the source — a `Program` refusal,
        // not a gap in this backend.
        Some(codegen) => super::toplevel::emit_program_refusal_expr(codegen, message),
        None => message,
    }
}

/// The values `aver_rt::AverInt` holds in its word (`INLINE_MIN..=
/// INLINE_MAX` in `aver-rt/src/int.rs`). A literal outside them is a heap
/// integer every time `AverInt::from_i64` builds it.
pub(super) const AVERINT_INLINE: std::ops::RangeInclusive<i64> = -(1 << 62)..=(1 << 62) - 1;

/// A comparison of a boxed `Int` with an `Int` literal outside
/// [`AVERINT_INLINE`] (a smart constructor's `n < 4611686018427387904`):
/// `AverInt::cmp_i64` compares with the machine integer, which is never
/// built as an `AverInt`. `None` for any other comparison, and when both
/// sides are raw, which compare as `i64` anyway.
fn emit_wide_literal_comparison(
    bop: &crate::ir::mir::MirBinOp,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let wide = |e: &MirExpr| match e {
        MirExpr::Literal(l) => match l.node {
            crate::ast::Literal::Int(k) if !AVERINT_INLINE.contains(&k) => Some(k),
            _ => None,
        },
        _ => None,
    };
    // `k < x` is `x > k`.
    let (value, k, op) = match (wide(&bop.lhs.node), wide(&bop.rhs.node)) {
        (None, Some(k)) => (&bop.lhs, k, bop.op),
        (Some(k), None) => (
            &bop.rhs,
            k,
            match bop.op {
                BinOp::Lt => BinOp::Gt,
                BinOp::Gt => BinOp::Lt,
                BinOp::Lte => BinOp::Gte,
                BinOp::Gte => BinOp::Lte,
                op => op,
            },
        ),
        _ => return None,
    };
    if mir_expr_is_bare_i64(value, ctx) {
        return None;
    }
    let test = match op {
        BinOp::Eq => "is_eq",
        BinOp::Neq => "is_ne",
        BinOp::Lt => "is_lt",
        BinOp::Lte => "is_le",
        BinOp::Gt => "is_gt",
        BinOp::Gte => "is_ge",
        BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div => return None,
    };
    let value = emit_mir_expr(value, ctx)?;
    Some(format!("({value}).cmp_i64({k}i64).{test}()"))
}

/// `value`, a `List<Int>`, as the packed carrier of the field it goes
/// into; the field's type says the width.
fn pack_u8_list(value: String) -> String {
    format!(
        "aver_rt::into_packed({value}).expect(\"proof-packed construction escaped its refinement gate\")"
    )
}

/// Is this record a refinement carrier the backend holds as a raw machine
/// integer (`codegen::rust::carrier`)? Decided by the type's identity: a
/// record without one is not.
fn i64_carrier_record(type_id: Option<crate::ir::TypeId>, ctx: &MirEmitCtx<'_>) -> bool {
    carrier_storage(type_id, ctx).is_some()
}

/// The machine integer a carrier's field is stored in
/// ([`super::carrier::storage_for`]), or `None` for any other record.
fn carrier_storage(
    type_id: Option<crate::ir::TypeId>,
    ctx: &MirEmitCtx<'_>,
) -> Option<&'static str> {
    super::carrier::storage_of(ctx.codegen?, type_id)
}

/// The field a carrier is built with, stored as `storage`, from the `i64`
/// of a value that renders raw (or that the rewrite narrowed with `Unbox`),
/// or of any other `AverInt` narrowed here. Outside a rewritten body (a
/// verify case) every value is an `AverInt`; the smart constructor's bound
/// keeps the narrowing from failing, and a verify case, which may build a
/// carrier from any value, has its narrowing checked.
fn emit_carrier_field(
    value: &Spanned<MirExpr>,
    storage: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let word = if mir_expr_is_bare_i64(value, ctx) {
        emit_bare_i64(value, ctx).or_else(|| emit_mir_expr(value, ctx))?
    } else {
        let emitted = emit_mir_expr(value, ctx)?;
        match value.node {
            MirExpr::Unbox(_) => emitted,
            _ => format!("({emitted}).to_i64().expect(\"Int out of i64 range\")"),
        }
    };
    Some(super::carrier::narrowed(
        &word,
        storage,
        ctx.try_err_to_string,
    ))
}

/// `[]`, `{}` or `Option.None` spelled with its stamped element type, for
/// the positions where nothing lets rustc infer it: the operand of a
/// collection builtin (`List.len([])` is `AverList::empty().len()`) and
/// both sides of `[] == []`, and the value of a `let` binding. `None` for
/// any other expression, or when the stamp is not concrete. Elsewhere the
/// bare form stays.
fn mir_typed_empty_literal(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    let ty = expr.ty().filter(|ty| type_is_fully_concrete(ty))?;
    let rust = |ty: &Type| match ctx.codegen {
        Some(codegen) => super::types::type_to_rust_scoped(ty, codegen, ctx.current_module_scope),
        None => super::types::type_to_rust(ty),
    };
    match (&expr.node, ty) {
        (MirExpr::List(items), Type::List(_)) if items.is_empty() => {
            Some(format!("<{}>::empty()", rust(ty)))
        }
        (MirExpr::MapLiteral(entries), Type::Map(_, _)) if entries.is_empty() => {
            Some(format!("<{}>::new()", rust(ty)))
        }
        (MirExpr::Construct(ctor), Type::Option(inner))
            if matches!(ctor.node.ctor, MirCtor::Builtin(BuiltinCtor::OptionNone)) =>
        {
            Some(format!("None::<{}>", rust(inner)))
        }
        _ => None,
    }
}

fn type_is_int_list(ty: Option<&Type>) -> bool {
    matches!(ty, Some(Type::List(inner)) if **inner == Type::Int)
}

fn type_is_int_vector(ty: Option<&Type>) -> bool {
    matches!(ty, Some(Type::Vector(inner)) if **inner == Type::Int)
}

/// How many fns the MIR walker can emit
/// standalone vs how many need HIR fallback. Pre-wire-up signal
/// so callers can track walker reach across the shipped corpus
/// without altering the codegen path.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct CoverageReport {
    /// Total fn count in the lowered program.
    pub total: usize,
    /// Fns whose entire body the walker emits standalone
    /// (no `None` anywhere in the recursive walk).
    pub mir_covered: usize,
    /// Fns the walker can't emit — the recursive walk hit at
    /// least one variant that returned `None`. Caller would
    /// fall back to the HIR walker in a wire-up.
    pub hir_fallback: usize,
}

impl CoverageReport {
    /// Walker reach as a percentage of total fns. `0.0` when
    /// the program is empty (no fns lowered).
    pub fn ratio(&self) -> f64 {
        if self.total == 0 {
            0.0
        } else {
            self.mir_covered as f64 / self.total as f64
        }
    }
}

/// Walk every fn in `program` and report walker reach. For each
/// fn, calls [`emit_mir_expr`] on the body and counts
/// `Some` / `None`. Suitable for `--explain-mir-coverage`–style
/// diagnostics; the codegen path itself is untouched.
pub fn coverage_report(program: &MirProgram, emit_ctx: &MirEmitCtx<'_>) -> CoverageReport {
    coverage_report_with_blockers(program, emit_ctx).0
}

/// Same reach measurement as [`coverage_report`], plus a histogram
/// of the *first* construct that blocked each HIR-fallback fn.
///
/// For every fn the walker can't emit, `first_blocker` does the same
/// recursive `emit_mir_expr`-shaped walk but, instead of building a
/// string, returns a stable label for the first `MirExpr` variant /
/// `MirCallee` kind that would have returned `None`. Counting those
/// labels gives a per-wave roadmap: "lower `Match` next" reads
/// straight off the dominant bucket. The returned map is keyed by
/// label and ordered (BTreeMap) for deterministic report output.
///
/// This is diagnostic-only — it does not touch the production emit
/// path, and the walk is the exact mirror of [`emit_mir_expr`] so the
/// blocker it names is the one the wired-up backend would hit.
pub fn coverage_report_with_blockers(
    program: &MirProgram,
    emit_ctx: &MirEmitCtx<'_>,
) -> (
    CoverageReport,
    std::collections::BTreeMap<&'static str, usize>,
) {
    let mut report = CoverageReport::default();
    let mut blockers: std::collections::BTreeMap<&'static str, usize> =
        std::collections::BTreeMap::new();
    for (_, mir_fn) in program.iter() {
        report.total += 1;
        if emit_mir_expr(&mir_fn.body, emit_ctx).is_some() {
            report.mir_covered += 1;
        } else {
            report.hir_fallback += 1;
            let label = first_blocker(&mir_fn.body, emit_ctx).unwrap_or("Unknown");
            *blockers.entry(label).or_insert(0) += 1;
        }
    }
    (report, blockers)
}

/// Recursively find the first construct that makes [`emit_mir_expr`]
/// return `None` for `expr`, and name it with a stable label. Returns
/// `None` only when the whole subtree emits cleanly (the caller treats
/// that as "no blocker"). The traversal order matches
/// `emit_mir_expr`'s argument-evaluation order exactly so the label
/// pins the *same* node the emit walk would have bailed on.
fn first_blocker(expr: &Spanned<MirExpr>, emit_ctx: &MirEmitCtx<'_>) -> Option<&'static str> {
    // Leaf check: if this node emits cleanly on its own, no blocker
    // lives at-or-below it.
    if emit_mir_expr(expr, emit_ctx).is_some() {
        return None;
    }
    // The node (or one of its children) blocks. Recurse into children
    // first so we report the deepest / leftmost actual blocker, not the
    // wrapper that merely propagated a child's `None`.
    match &expr.node {
        MirExpr::Neg(inner) | MirExpr::Return(inner) | MirExpr::Try(inner) => {
            first_blocker(inner, emit_ctx).or(Some(label_for(&expr.node)))
        }
        MirExpr::BinOp(b) => first_blocker(&b.node.lhs, emit_ctx)
            .or_else(|| first_blocker(&b.node.rhs, emit_ctx))
            .or(Some("BinOp")),
        MirExpr::Call(c) => {
            // `Fn`, `Builtin`, `Intrinsic` and `LocalSlot` callees can all
            // emit cleanly (Wave 3a graduated the pure builtins +
            // intrinsics; W6/Stage-0 graduated the first-class `LocalSlot`
            // fn-pointer call), so recurse into the args first and only
            // report the callee kind when every arg emits but the call as a
            // whole still returned `None` (an effectful / unresolved
            // builtin, or a shape the walker can't render).
            for a in &c.node.args {
                if let Some(b) = first_blocker(a, emit_ctx) {
                    return Some(b);
                }
            }
            match &c.node.callee {
                MirCallee::Builtin(_) => Some("Call(Builtin)"),
                MirCallee::Intrinsic(_) => Some("Call(Intrinsic)"),
                MirCallee::Fn(_) => Some("Call(Fn)"),
                MirCallee::LocalSlot { .. } => Some("Call(LocalSlot)"),
            }
        }
        MirExpr::TailCall(tc) => {
            for a in &tc.node.args {
                if let Some(b) = first_blocker(a, emit_ctx) {
                    return Some(b);
                }
            }
            Some("TailCall")
        }
        MirExpr::Tuple(items) | MirExpr::List(items) => {
            for item in items {
                if let Some(b) = first_blocker(item, emit_ctx) {
                    return Some(b);
                }
            }
            Some(label_for(&expr.node))
        }
        MirExpr::MapLiteral(entries) => {
            for (k, v) in entries {
                if let Some(b) = first_blocker(k, emit_ctx) {
                    return Some(b);
                }
                if let Some(b) = first_blocker(v, emit_ctx) {
                    return Some(b);
                }
            }
            Some("MapLiteral")
        }
        MirExpr::Let(l) => first_blocker(&l.node.value, emit_ctx)
            .or_else(|| first_blocker(&l.node.body, emit_ctx))
            .or(Some("Let(synthetic)")),
        MirExpr::Project(p) => first_blocker(&p.node.base, emit_ctx).or(Some("Project")),
        MirExpr::RecordCreate(r) => {
            for f in &r.node.fields {
                if let Some(b) = first_blocker(&f.value, emit_ctx) {
                    return Some(b);
                }
            }
            Some("RecordCreate(builtin/Tcp)")
        }
        MirExpr::RecordUpdate(u) => {
            if let Some(b) = first_blocker(&u.node.base, emit_ctx) {
                return Some(b);
            }
            for f in &u.node.updates {
                if let Some(b) = first_blocker(&f.value, emit_ctx) {
                    return Some(b);
                }
            }
            Some("RecordUpdate(builtin/Tcp)")
        }
        MirExpr::Construct(c) => {
            for a in &c.node.args {
                if let Some(b) = first_blocker(a, emit_ctx) {
                    return Some(b);
                }
            }
            Some("Construct")
        }
        MirExpr::IfThenElse(ite) => first_blocker(&ite.node.cond, emit_ctx)
            .or_else(|| first_blocker(&ite.node.then_branch, emit_ctx))
            .or_else(|| first_blocker(&ite.node.else_branch, emit_ctx))
            .or(Some("IfThenElse")),
        MirExpr::Match(m) => {
            if let Some(b) = first_blocker(&m.node.subject, emit_ctx) {
                return Some(b);
            }
            for arm in &m.node.arms {
                if let Some(b) = first_blocker(&arm.body, emit_ctx) {
                    return Some(b);
                }
            }
            // Subject + every arm body emit cleanly, yet the Match as a
            // whole returned `None` — the blocker is the match shape
            // itself (an untranslatable pattern, or a dispatch shape the
            // walker can't reproduce byte-identically yet).
            Some("Match")
        }
        // Variants `emit_mir_expr` never recurses into (it returns
        // `None` immediately): they are themselves the blocker.
        other => Some(label_for(other)),
    }
}

/// Stable histogram label for a `MirExpr` variant. Kept short and
/// variant-named so the report reads as a worklist.
fn label_for(expr: &MirExpr) -> &'static str {
    match expr {
        MirExpr::Literal(_) => "Literal",
        MirExpr::Local(_) => "Local(synthetic)",
        MirExpr::Let(_) => "Let(synthetic)",
        MirExpr::Call(_) => "Call",
        MirExpr::TailCall(_) => "TailCall",
        MirExpr::BinOp(_) => "BinOp",
        MirExpr::Neg(_) => "Neg",
        MirExpr::Match(_) => "Match",
        MirExpr::Construct(_) => "Construct",
        MirExpr::RecordCreate(_) => "RecordCreate",
        MirExpr::RecordUpdate(_) => "RecordUpdate",
        MirExpr::Project(_) => "Project",
        MirExpr::IfThenElse(_) => "IfThenElse",
        MirExpr::Try(_) => "Try",
        MirExpr::List(_) => "List",
        MirExpr::Tuple(_) => "Tuple",
        MirExpr::MapLiteral(_) => "MapLiteral",
        MirExpr::InterpolatedStr(_) => "InterpolatedStr",
        MirExpr::IndependentProduct(_) => "IndependentProduct",
        MirExpr::Return(_) => "Return",
        MirExpr::FnValue(_) => "FnValue",
        MirExpr::Box(_) => "Box",
        MirExpr::Unbox(_) => "Unbox",
        MirExpr::IntWord(_) => "IntWord",
    }
}

/// Try to emit Rust source for `expr` directly from MIR.
/// Returns `None` for any variant outside the renderable subset — the
/// signal for the caller to emit a hard codegen diagnostic (the
/// verify-only Oracle/trace residual).
///
/// The per-fn borrow policy (`local_types` / `rc_wrapped` /
/// `borrowed_params`) is threaded through the [`MirEmitCtx`] so the
/// clone / borrow / `Arc::new` decisions are correct for the fn whose
/// body this renders. This is the sole Rust runtime codegen walker.
pub(super) fn emit_mir_expr(expr: &Spanned<MirExpr>, emit_ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let Some(code) = int_tree::hoisted(expr).or_else(|| int_tree::try_emit(expr, emit_ctx)) {
        return Some(code);
    }
    match &expr.node {
        MirExpr::Literal(lit) => {
            // The MIR const-fold pass collapses `Neg(Literal(273.15))`
            // → `Literal(-273.15)`. HIR never folds — it keeps the
            // `Neg` node and emits `(-273.15f64)` (the `Neg` arm's
            // `(-{inner})` wrapper). Re-introduce that wrapper for a
            // negative numeric literal at expression position so the
            // folded form matches HIR byte-for-byte. (Literal *patterns*
            // don't reach here — they translate to `ResolvedPattern` and
            // emit through the shared `emit_pattern` / dispatch path.)
            match &lit.node {
                // A negative folded Int literal emits the already-signed
                // value directly: `emit_literal` produces
                // `AverInt::from_i64(-N)` (a `const fn`), and `AverInt` has
                // no std `Neg`, so the old `(-{lit})` re-wrap would not
                // compile. `from_i64` accepts `i64::MIN` verbatim, so no
                // `checked_neg` guard is needed.
                crate::ast::Literal::Int(_) => Some(emit_literal(&lit.node)),
                crate::ast::Literal::Float(f) if f.is_sign_negative() => Some(format!(
                    "(-{})",
                    emit_literal(&crate::ast::Literal::Float(-f))
                )),
                _ => Some(emit_literal(&lit.node)),
            }
        }
        MirExpr::Local(_) | MirExpr::Project(_)
            if let Some(name) = record_alias_for(&expr.node, emit_ctx) =>
        {
            Some(name.to_string())
        }
        MirExpr::Local(spanned_local) => {
            let name = &spanned_local.node.name;
            if name.is_empty() {
                // Synthetic locals (intermediate stmt-chain
                // effectful expressions) carry no source name —
                // the Rust backend can't emit them as idents.
                // Caller falls back to HIR.
                return None;
            }
            Some(aver_name_to_rust(name))
        }
        // A negation the facts call raw: native over its raw operand.
        MirExpr::Neg(_)
            if mir_expr_is_bare_i64(expr, emit_ctx)
                && let Some(raw) = emit_bare_i64(expr, emit_ctx) =>
        {
            Some(raw)
        }
        MirExpr::Neg(inner) => {
            // `Int` negation is `AverInt::neg()` (non-wrapping; `-i64::MIN`
            // promotes to `Big`). `Float` negation keeps the raw `-`. The
            // const-fold pass usually collapses `Neg(Literal)` to a folded
            // literal (handled in the `Literal` arm), so a real `Neg` here is
            // over a non-literal operand carrying an `Int` stamp; an Int
            // literal inner (no stamp) emits an `AverInt`, which also needs
            // `.neg()` (there is no `-` on `AverInt`).
            let inner_is_int = ty_is_int(inner.ty())
                || matches!(
                    &inner.node,
                    MirExpr::Literal(l)
                        if matches!(
                            l.node,
                            crate::ast::Literal::Int(_) | crate::ast::Literal::BigInt(_)
                        )
                );
            let code = emit_mir_expr(inner, emit_ctx)?;
            if inner_is_int {
                Some(format!("{}.neg()", code))
            } else {
                Some(format!("(-{})", code))
            }
        }
        MirExpr::BinOp(spanned_binop) => {
            let bop = &spanned_binop.node;
            if let Some(fused) = mir_emit_slice_equality(bop, emit_ctx) {
                return Some(fused);
            }
            if let Some(compared) = emit_wide_literal_comparison(bop, emit_ctx) {
                return Some(compared);
            }
            let typed = matches!(bop.op, BinOp::Eq | BinOp::Neq)
                .then(|| {
                    Some((
                        mir_typed_empty_literal(&bop.lhs, emit_ctx)?,
                        mir_typed_empty_literal(&bop.rhs, emit_ctx)?,
                    ))
                })
                .flatten();
            let (l, r) = match typed {
                Some(pair) => pair,
                None => (
                    emit_mir_expr(&bop.lhs, emit_ctx)?,
                    emit_mir_expr(&bop.rhs, emit_ctx)?,
                ),
            };
            // `Int` arithmetic lowers to the non-wrapping `AverInt` methods
            // (`+ - *` → `.add/.sub/.mul(&rhs)`, `/` → `.div_trunc(&rhs)`),
            // since `AverInt` has no operator-trait impls. Comparisons stay
            // raw operators (`AverInt` derives `PartialEq`/`PartialOrd`).
            // Detected from the operand stamps: arithmetic over `Int`
            // operands carries an `Int` stamp on both sides.
            let int_arith = matches!(bop.op, BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div)
                && (ty_is_int(bop.lhs.ty()) || ty_is_int(bop.rhs.ty()));
            if int_arith {
                // Int unboxing: emit native integer arithmetic ONLY when the
                // WHOLE result is proven bare `i64`. SOUNDNESS (BUG 2): the
                // gate is `mir_expr_is_bare_i64(expr)` — the interval-checked
                // predicate over the ENTIRE `Add`/`Sub`/`Mul` tree, NOT a
                // per-operand check. `n + i64::MAX` has each operand bare but
                // a result interval OUTSIDE `i64`, so it fails this gate and
                // falls through to the boxed `AverInt` path below (which
                // converts each bare operand via `from_i64`). A missing fact
                // also keeps the boxed path. For `Add`/`Sub`/`Mul` we check
                // the whole expression; `Div` is not modelled by the interval
                // analysis (raw `/` over `Int` is a source type error — the
                // builtin is `Int.div`), so it keeps the per-operand check
                // plus the zero-divisor trap.
                let whole_bare = match bop.op {
                    BinOp::Add | BinOp::Sub | BinOp::Mul => mir_expr_is_bare_i64(expr, emit_ctx),
                    BinOp::Div => {
                        mir_expr_is_bare_i64(&bop.lhs, emit_ctx)
                            && mir_expr_is_bare_i64(&bop.rhs, emit_ctx)
                    }
                    _ => false,
                };
                if whole_bare
                    && let Some(lb) = emit_bare_i64(&bop.lhs, emit_ctx)
                    && let Some(rb) = emit_bare_i64(&bop.rhs, emit_ctx)
                {
                    match bop.op {
                        BinOp::Add => return Some(format!("({} + {})", lb, rb)),
                        BinOp::Sub => return Some(format!("({} - {})", lb, rb)),
                        BinOp::Mul => return Some(format!("({} * {})", lb, rb)),
                        BinOp::Div => {
                            // Truncating `/` over `i64`, keeping the
                            // zero-divisor trap (the `AverInt::div_trunc`
                            // parity). Bind the divisor once so it is
                            // evaluated a single time.
                            let divisor = generated_ident("d");
                            return Some(format!(
                                "{{ let {divisor} = {rb}; if {divisor} == 0i64 {{ panic!(\"divide by zero\") }} else {{ ({lb}) / {divisor} }} }}"
                            ));
                        }
                        _ => {}
                    }
                }
                // Mixed-representation boundary: this is the boxed
                // `AverInt` arithmetic path, but ONE operand may be a bare
                // `i64` (e.g. `acc * n` where `acc` stays boxed and `n`
                // went bare). ETAP-2 SLICE 1: the bare→`AverInt` boundary is
                // now an EXPLICIT `Box(n)` node the rewrite inserted, so
                // `emit_mir_expr` already produced the `from_i64(n)` text for
                // `l` / `r` — no codegen-side coercion here.
                let method = match bop.op {
                    BinOp::Add => "add",
                    BinOp::Sub => "sub",
                    BinOp::Mul => "mul",
                    // Raw `/` over `Int` is a type error in source (Int.div
                    // is the builtin), so this is normally unreachable; if a
                    // bare `Div` does reach here it takes the truncating
                    // semantics of the `/` operator. `div_trunc` returns
                    // `Option` (None only on zero divisor); a bare `/` over
                    // ℤ otherwise can't fail, so `.expect` mirrors the
                    // runtime trap a zero divisor would raise.
                    BinOp::Div => {
                        return Some(format!(
                            "{}.div_trunc(&{}).expect(\"divide by zero\")",
                            l, r
                        ));
                    }
                    _ => unreachable!("int_arith only set for Add/Sub/Mul/Div"),
                };
                return Some(match int_operand_given_up(&bop.lhs, &bop.rhs, emit_ctx) {
                    Some(GivenUp::Lhs) => format!("{}.{}_owned(&{})", l, method, r),
                    Some(GivenUp::Rhs) => {
                        let l = detach_borrow_before_later_move(l, &bop.lhs, &[&bop.rhs], emit_ctx);
                        format!("{}.{}_owned_rhs({})", l, method, r)
                    }
                    None => {
                        let l = detach_borrow_before_later_move(l, &bop.lhs, &[&bop.rhs], emit_ctx);
                        format!("{}.{}(&{})", l, method, r)
                    }
                });
            }
            // Int unboxing: a comparison (`==`, `<`, `<=`, `>`, `>=`, `!=`)
            // between two proven-bare `i64` operands emits a raw operator
            // over `i64` (rather than `&AverInt == &AverInt`). `AverInt`
            // derives `PartialEq`/`PartialOrd`, and so does `i64`, so the
            // boxed path below also works — but on a bare subject the boxed
            // path would compare a bare `i64` against an `AverInt`, a type
            // error. So when both sides are bare we MUST take the raw path.
            if matches!(
                bop.op,
                BinOp::Eq | BinOp::Neq | BinOp::Lt | BinOp::Gt | BinOp::Lte | BinOp::Gte
            ) && let Some((lb, rb)) = bare_comparison_operands(bop, emit_ctx)
            {
                if let Some(answer) = decided_comparison(bop, emit_ctx) {
                    return Some(answer.to_string());
                }
                let op = match bop.op {
                    BinOp::Eq => "==",
                    BinOp::Neq => "!=",
                    BinOp::Lt => "<",
                    BinOp::Gt => ">",
                    BinOp::Lte => "<=",
                    BinOp::Gte => ">=",
                    _ => unreachable!(),
                };
                return Some(format!("({} {} {})", lb, op, rb));
            }
            let op_str = match bop.op {
                BinOp::Add => "+",
                BinOp::Sub => "-",
                BinOp::Mul => "*",
                BinOp::Div => "/",
                BinOp::Eq => "==",
                BinOp::Neq => "!=",
                BinOp::Lt => "<",
                BinOp::Gt => ">",
                BinOp::Lte => "<=",
                BinOp::Gte => ">=",
            };
            // Read type stamps to disambiguate
            // numeric `+` from `AverStr` concat. Same shape HIR
            // walker takes via `ectx.expr_is_numeric`. HIR's
            // disambiguation is `expr_is_numeric(lhs) ||
            // expr_is_numeric(rhs)` → plain add; otherwise the
            // `AverStr` concat path, where the LHS is run through
            // `maybe_clone` (it's consumed by `Add`, the RHS is
            // borrowed via `&` for `Add<&AverStr>`). Mirror that
            // exactly so Str + Str matches byte-for-byte.
            //
            // GENUINE DIVERGENCE (Wave 4 boundary — left on HIR
            // fallback by design): the MIR walker reads the operand's
            // *type stamp* (correct for let-bound locals + match
            // bindings + user-fn-call returns), while HIR's
            // `expr_is_numeric` reads `ectx.local_types`, which only
            // carries *params*. So for `left + right` where `left` /
            // `right` are `Int`s bound by `let left = leftRes?` (not
            // params), HIR misclassifies them as non-numeric and emits
            // the concat-shaped `(left + &right)`; MIR correctly emits
            // `(left + right)`. Both COMPILE and produce identical
            // results (`i64: Add<&i64>` exists in std), so neither is
            // unsound — MIR is just cleaner. Matching HIR here would
            // mean deliberately ignoring MIR's correct stamps, so these
            // fns (`applyEvalOp`, `validateAndCombine[NoOp]`, `size`,
            // `sumDirect`, `countS`'s `&str` deref, …) stay on HIR
            // fallback. The eventual HIR retirement fixes HIR (give it
            // let-local types), not MIR.
            if matches!(bop.op, BinOp::Add)
                && !ty_is_numeric(bop.lhs.ty())
                && !ty_is_numeric(bop.rhs.ty())
            {
                let l = materialize_owned(l, &bop.lhs.node, emit_ctx);
                Some(format!("({} + &{})", l, r))
            } else if matches!(bop.op, BinOp::Eq | BinOp::Neq) {
                // A comparison borrows both operands for the call to
                // `PartialEq`/`PartialOrd`, like the arithmetic receiver.
                let l = detach_borrow_before_later_move(l, &bop.lhs, &[&bop.rhs], emit_ctx);
                // HIR derefs `AverStr` (Rc<str>) to `&str` when one
                // side is a string literal, since `Rc<str>` doesn't
                // impl `PartialEq<&str>`. Mirror that so string
                // equality matches.
                Some(mir_emit_equality(bop, &l, &r, op_str, emit_ctx))
            } else {
                let l = detach_borrow_before_later_move(l, &bop.lhs, &[&bop.rhs], emit_ctx);
                Some(format!("({} {} {})", l, op_str, r))
            }
        }
        // A builtin computed on raw `i64` operands renders raw wherever
        // the facts say so; the rewrite boxed it where it meets a general
        // `Int`.
        MirExpr::Call(_)
            if emit_ctx.bare.raw_op_call(&expr.node).is_some()
                && mir_expr_is_bare_i64(expr, emit_ctx) =>
        {
            emit_bare_i64(expr, emit_ctx)
        }
        // So does a length: the rewrite boxed it wherever it meets a general
        // `Int`, so anywhere else it is the `i64` it reads (a `let` slot, a
        // comparison).
        MirExpr::Call(_) if emit_ctx.bare.length_interval(&expr.node).is_some() => {
            emit_bare_i64(expr, emit_ctx)
        }
        // So does a word read off a boxed operand (`bare_i64::WordOp`).
        MirExpr::Call(_) if emit_ctx.bare.word_call(&expr.node).is_some() => {
            emit_bare_i64(expr, emit_ctx)
        }
        MirExpr::Call(spanned_call) => {
            let call = &spanned_call.node;
            match &call.callee {
                MirCallee::Fn(fn_id) => {
                    // Resolve canonical name through the same
                    // symbol table the HIR walker uses, then emit
                    // the call exactly as HIR's
                    // `emit_named_function_call` does: each arg goes
                    // through `borrow_arg` (when the callee's i-th
                    // param is borrowed-by-default `&T`) or
                    // `clone_arg` (owned), and the module-qualified
                    // head is path-mangled via `resolve_module_call`.
                    let name = emit_ctx.symbol_table.fn_entry(*fn_id).key.canonical();
                    if spanned_call.lazy.is_deferred()
                        && let Some(codegen) = emit_ctx.codegen
                        && let Some(sum) = super::representation::deferred_sum(*fn_id, codegen)
                        && codegen
                            .rust_lazy_sums
                            .contains(&crate::codegen::common::backend_type_def_key(codegen, sum))
                    {
                        let knows = spanned_call
                            .lazy
                            .knowing()
                            .and_then(|k| super::knowing::used(codegen, *fn_id, &k.law));
                        return emit_deferred_call(
                            &name, *fn_id, &call.args, knows, codegen, emit_ctx,
                        );
                    }
                    if let Some(code) =
                        emit_carrier_ctor_on_word(&name, *fn_id, &call.args, emit_ctx)
                    {
                        return Some(code);
                    }
                    emit_named_call_to(&name, Some(*fn_id), &call.args, emit_ctx)
                }
                // Resolve the interned dotted name and dispatch. Every host
                // operation is capability-backed; the remaining builtin
                // table is pure.
                // An out-of-range id (a lowering-invariant violation we
                // tolerate defensively) returns `None` → HIR fallback.
                MirCallee::Builtin(id) => {
                    let name = emit_ctx.mir_builtins.get(id.0 as usize)?.as_str();
                    if let Some(operation) = emit_ctx
                        .codegen
                        .and_then(|codegen| codegen.capabilities.operation(name))
                    {
                        return emit_mir_capability_call(operation, &call.args, emit_ctx);
                    }
                    emit_mir_builtin_call(name, &call.args, emit_ctx)
                }
                // Wave 3a: the 5 deforestation intrinsics (buffer build
                // + `__to_str`). Args are by-value (no clone / borrow),
                // mirroring `emit_builtin_call_inner`'s intrinsic arms.
                // The Rust backend deforests differently, so a buffered
                // fn's MIR shape may not byte-match HIR — the parity
                // gate then falls back safely.
                MirCallee::Intrinsic(intrinsic) => emit_mir_intrinsic_call(
                    *intrinsic,
                    &call.args,
                    expr.ty(),
                    mir_expr_is_bare_i64(expr, emit_ctx),
                    emit_ctx,
                ),
                // First-class fn value held in a slot — calling a `Fn(..)`
                // param. Post-#379 the slot holds a plain fn-pointer (no
                // closures / `dyn Fn` — `Type::Fn` is param-only), so this
                // emits the direct call-by-name `name(args…)`. Mirror of
                // HIR's `CallPlan::Dynamic` (`emit_fn_call_with_options`):
                // the head is `aver_name_to_rust(name)` and every arg goes
                // through `clone_arg`.
                MirCallee::LocalSlot { name, .. } => {
                    let func = aver_name_to_rust(name);
                    let mut arg_strs = Vec::with_capacity(call.args.len());
                    for a in &call.args {
                        arg_strs.push(mir_clone_arg(
                            emit_mir_expr(a, emit_ctx)?,
                            &a.node,
                            emit_ctx,
                        ));
                    }
                    Some(format!("{}({})", func, arg_strs.join(", ")))
                }
            }
        }
        MirExpr::Return(inner) => {
            let code = emit_mir_expr(inner, emit_ctx)?;
            Some(format!(
                "return {}",
                materialize_owned(code, &inner.node, emit_ctx)
            ))
        }
        MirExpr::TailCall(spanned_tc) => {
            // Tail call outside a self-TCO loop
            // emits as a regular function call — mirror of HIR's
            // `ResolvedExpr::TailCall` outside-loop branch
            // (which the resolver leaves intact and the emitter
            // routes through `emit_named_function_call`). When
            // the surrounding fn IS in a TCO loop, HIR rewrites
            // it to `continue` + param assigns — the walker
            // can't see that without `ectx`, so the wire-up
            // layer's parity check is the safety net (mismatch
            // → fall back to HIR).
            let tc = &spanned_tc.node;
            let name = emit_ctx.symbol_table.fn_entry(tc.target).key.canonical();
            emit_named_call_to(&name, Some(tc.target), &tc.args, emit_ctx)
        }
        MirExpr::Try(inner) => {
            // `value?` propagation. `?` (the `Try` trait) is implemented
            // for an owned `Result<T, E>`, not a borrowed `&Result`. When
            // the inner is a borrowed-by-default `Result`-typed param
            // (`fn foldNote(acc: &Result<…>, …)` then `acc?`), append `?`
            // to a *cloned* owned value rather than the `&Result` read —
            // otherwise rustc rejects `&Result` as not implementing
            // `Try`. `mir_clone_arg` produces the right owning shape
            // (`.clone()` for a borrowed param, `(*x).clone()` for an
            // rc-wrapped pass-through), and leaves an owned last-use local
            // a bare move — exactly what `?` consumes. Mirror of HIR's
            // `ErrorProp` once the inner is in an owning position.
            //
            // Verify-case ctx (`try_err_to_string`): the enclosing
            // `#[test]` fn returns `Result<(), String>` while the operand
            // errors with a generated type (`AverStr`, a user error
            // struct/enum, …) that has no `From` into `String` — a bare
            // `?` fails E0277. Debug-format the error at the `?` boundary
            // so every generated error shape converts.
            let inner_code = emit_mir_expr(inner, emit_ctx)?;
            let owned = mir_clone_arg(inner_code, &inner.node, emit_ctx);
            if emit_ctx.try_err_to_string {
                Some(format!(
                    "{}.map_err(|err| format!(\"{{:?}}\", err))?",
                    owned
                ))
            } else {
                Some(format!("{}?", owned))
            }
        }
        MirExpr::Tuple(items) => {
            // `(a, b, c)` tuple literal. Mirror
            // of HIR's `ResolvedExpr::Tuple` emit — each element
            // routed through `clone_arg` for ownership.
            let mut parts = Vec::with_capacity(items.len());
            for item in items {
                parts.push(mir_clone_arg(
                    emit_mir_expr(item, emit_ctx)?,
                    &item.node,
                    emit_ctx,
                ));
            }
            Some(format!("({})", parts.join(", ")))
        }
        MirExpr::List(items) => {
            // `[a, b, c]` list literal. Mirror
            // of HIR's `ResolvedExpr::List` — empty case folds
            // to `aver_rt::AverList::empty()`, non-empty to
            // `from_vec(vec![...])` with `clone_arg` elements.
            let list_type = if type_is_int_list(expr.ty()) {
                "aver_rt::AverIntList"
            } else {
                "aver_rt::AverList"
            };
            if items.is_empty() {
                return Some(format!("{list_type}::empty()"));
            }
            let mut parts = Vec::with_capacity(items.len());
            for item in items {
                parts.push(mir_clone_arg(
                    emit_mir_expr(item, emit_ctx)?,
                    &item.node,
                    emit_ctx,
                ));
            }
            // `[x]` is one `Prepend` node onto `[]`: one allocation, where a
            // vector, its buffer and the node over them are three. A
            // `List<Int>` keeps `from_vec`, which packs a byte as a byte.
            if let [item] = parts.as_slice()
                && list_type == "aver_rt::AverList"
            {
                return Some(format!(
                    "aver_rt::AverList::prepend_owned({item}, aver_rt::AverList::empty())"
                ));
            }
            // Longer ones move into one block from an array: the block and
            // the node over it, without a vector's buffer to copy and free.
            if list_type == "aver_rt::AverList" {
                return Some(format!(
                    "aver_rt::AverList::from_array([{}])",
                    parts.join(", ")
                ));
            }
            Some(format!("{list_type}::from_vec(vec![{}])", parts.join(", ")))
        }
        MirExpr::MapLiteral(entries) => {
            // `{"k" => v, …}` map literal.
            // Mirror of HIR's `ResolvedExpr::MapLiteral` — empty
            // → `HashMap::new()`, non-empty →
            // `vec![(k, v), …].into_iter().collect::<HashMap<_, _>>()`,
            // keys + values routed through `clone_arg`.
            if entries.is_empty() {
                return Some("HashMap::new()".to_string());
            }
            let mut parts = Vec::with_capacity(entries.len());
            for (k, v) in entries {
                let key_str = mir_clone_arg(emit_mir_expr(k, emit_ctx)?, &k.node, emit_ctx);
                let val_str = mir_clone_arg(emit_mir_expr(v, emit_ctx)?, &v.node, emit_ctx);
                parts.push(format!("({}, {})", key_str, val_str));
            }
            Some(format!(
                "vec![{}].into_iter().collect::<HashMap<_, _>>()",
                parts.join(", ")
            ))
        }
        MirExpr::Let(spanned_let) => {
            // `let binding = value; body` →
            // Rust block-expression `{ let x @ _ = value; body }`.
            // A discarded intermediate (an effectful `Stmt::Expr` at
            // non-tail position, or a `_ = effect()` discard) carries
            // `binding_name.is_empty()` — there's no source ident to
            // bind, so the value is emitted as a bare statement
            // (`{ value; body }`), evaluated for its effect with the
            // result dropped. Mirror of HIR's discarded-`Stmt::Expr`
            // shape.
            let let_node = &spanned_let.node;
            // ETAP-2 SLICE 1: the binding-crossing representation BOUNDARY
            // (defect esc_match — a raw value bound into a boxed slot) is now
            // an EXPLICIT `Box`/`Unbox` node the `bare_i64_rewrite` pass
            // wrapped the value in. Codegen lowers it via the `Box`/`Unbox`
            // arms — no `from_i64` decision here. It still RENDERS a bare
            // binding's value raw (representation): a `i64` binding takes a
            // native `i64` literal / leaf / arithmetic.
            let value = if let Some(lookup) = emit_lent_lookup(let_node, emit_ctx) {
                lookup
            } else if emit_ctx.bare.is_bare(let_node.binding) {
                emit_bare_i64(&let_node.value, emit_ctx)
                    .or_else(|| emit_mir_expr(&let_node.value, emit_ctx))?
            } else {
                // The binding is an owning position — see
                // [`emit_mir_binding_value`].
                emit_mir_binding_value(&let_node.value, emit_ctx)?
            };
            let body = emit_mir_expr(&let_node.body, emit_ctx)?;
            if let_node.binding_name.is_empty() {
                Some(format!("{{ {}; {} }}", value, body))
            } else {
                let name = explicit_binding_pattern(&let_node.binding_name);
                Some(format!("{{ let {} = {}; {} }}", name, value, body))
            }
        }
        MirExpr::Project(spanned_proj) => {
            // `base.field` projection. Mirror of
            // HIR's `ResolvedLeafOp::FieldAccess` emit shape —
            // emit_expr(base) + "." + aver_name_to_rust(field).
            // No clone insertion here; the HIR walker handles
            // that via `maybe_clone` at outer call sites.
            let proj = &spanned_proj.node;
            // A cross-module first-class fn reference used as a value
            // (`HttpServer.listen(port, Apps.Notepad.Routes.handleRequest)`)
            // lowers to a `Project` chain over a `FnValue` head
            // (`Project(Project(FnValue("Apps"), "Notepad"), "Routes"), "handleRequest")`)
            // because the resolver leaves the leading segment an `Ident`
            // and the rest dotted `Attr`. Collapse such a chain back to
            // the canonical dotted name and, when it names a registered
            // module-qualified symbol, emit the path-mangled static ref
            // (`crate::aver_generated::apps::notepad::routes::handleRequest`)
            // exactly as the `MirCallee::Fn` call path does — instead of
            // the verbatim `Apps.Notepad.Routes.handleRequest` field
            // access, which is not a valid Rust path. The HIR walker saw
            // this as a single `StaticRef(full_name)`; on MIR the chain is
            // re-flattened here.
            if let Some(dotted) = crate::ir::mir::expr::static_path(&expr.node)
                && (dotted == "BranchPath.Root"
                    || resolve_module_call(&dotted, emit_ctx.module_prefixes).is_some())
                && !reads_field_of_module_binding(&dotted, emit_ctx)
            {
                return Some(emit_mir_static_ref(&dotted, emit_ctx));
            }
            // A field of a call a borrowing version serves reads the field
            // through its borrow (see [`reads_through_ret_call`]).
            let base = match inline_ret_call(&proj.base.node, emit_ctx) {
                true => emit_ret_call(&proj.base.node, false, emit_ctx)?,
                false => emit_mir_expr(&proj.base, emit_ctx)?,
            };
            // A field read before the call its record was moved into (see
            // [`emit_early_move_match`]).
            let early = emit_ctx.early_move.and_then(|(slot, fields)| {
                local_of(&proj.base.node)
                    .filter(|local| local.slot == slot)
                    .and_then(|_| fields.iter().find(|(field, _)| *field == proj.field))
                    .map(|(_, name)| name.clone())
            });
            let projected = match early {
                Some(name) => name,
                None => format!("{}.{}", base, aver_name_to_rust(&proj.field)),
            };
            if takes_field(&expr.node, emit_ctx) {
                return Some(format!("std::mem::take(&mut {projected})"));
            }
            let Some(Type::Named { id, name }) = proj.base.ty() else {
                return Some(projected);
            };
            // A carrier held as a raw `i64`: the read is raw where the facts
            // know it (the rewrite boxed it wherever it meets a general
            // `Int`), and boxed here anywhere else.
            if let Some(storage) = carrier_storage(*id, emit_ctx) {
                let raw = super::carrier::widened(&projected, storage);
                return Some(match emit_ctx.bare.is_carrier_project(&expr.node) {
                    true => raw,
                    false => format!("aver_rt::AverInt::from_i64({raw})"),
                });
            }
            match packed_u8_carrier(*id, name, emit_ctx) {
                // A field read at its last use hands its carrier over, so a
                // body no one else holds stays unshared (`Bytes.concat` onto
                // an accumulator grows it in place).
                Some(true) if super::ownership::moves_when_owned(&expr.node, emit_ctx) => {
                    Some(format!("aver_rt::AverIntList::from_packed({projected})"))
                }
                Some(true) => Some(format!("({projected}).to_int_list()")),
                Some(false) => Some(projected),
                None => Some(unresolved_packed_carrier(name, emit_ctx)),
            }
        }
        MirExpr::RecordCreate(spanned_rec) => {
            // `T { field = v, … }` record literal.
            // Mirror of HIR's `ResolvedExpr::RecordCreate` emit
            // shape exactly — HIR reads the source-level
            // `type_name` string (verbatim on `MirRecordCreate`)
            // and only special-cases `Tcp.Connection` → the
            // re-exported `Tcp_Connection` struct. Fields route
            // through `clone_arg`.
            let rec = &spanned_rec.node;
            let rust_type = mir_record_rust_type(rec.type_id, &rec.type_name, emit_ctx);
            let Some(packed_u8) = packed_u8_carrier(rec.type_id, &rec.type_name, emit_ctx) else {
                return Some(unresolved_packed_carrier(&rec.type_name, emit_ctx));
            };
            let carrier = carrier_storage(rec.type_id, emit_ctx);
            let mut parts = Vec::with_capacity(rec.fields.len());
            for f in &rec.fields {
                if let Some(storage) = carrier {
                    let val = emit_carrier_field(&f.value, storage, emit_ctx)?;
                    parts.push(format!("{}: {}", aver_name_to_rust(&f.name), val));
                    continue;
                }
                let mut val = match emit_owned_record_field_successor(None, f, emit_ctx) {
                    Some(val) => val,
                    None => {
                        mir_clone_arg(emit_mir_expr(&f.value, emit_ctx)?, &f.value.node, emit_ctx)
                    }
                };
                if packed_u8 {
                    val = pack_u8_list(val);
                }
                parts.push(format!("{}: {}", aver_name_to_rust(&f.name), val));
            }
            if record_is_boxed(rec.type_id, &rec.type_name, emit_ctx) {
                let (open, close) = super::representation::record_literal_ends(
                    &rust_type,
                    true,
                    record_is_counted(rec.type_id, &rec.type_name, emit_ctx),
                );
                return Some(format!("{open} {} {close}", parts.join(", ")));
            }
            Some(format!("{} {{ {} }}", rust_type, parts.join(", ")))
        }
        MirExpr::RecordUpdate(spanned_upd) => {
            // `T.update(base, field = v, …)` →
            // `{type_name} { field: value, …, ..base }`. Same
            // verbatim-type-name + Tcp.Connection rename as
            // RecordCreate; base + updates route through
            // `clone_arg`.
            let upd = &spanned_upd.node;
            let rust_type = mir_record_rust_type(upd.type_id, &upd.type_name, emit_ctx);
            let Some(packed_u8) = packed_u8_carrier(upd.type_id, &upd.type_name, emit_ctx) else {
                return Some(unresolved_packed_carrier(&upd.type_name, emit_ctx));
            };
            let (parts, moved_replaced_field) = emit_update_parts(upd, packed_u8, emit_ctx)?;
            // A specialized field successor partially moves the replaced
            // field from an owned record. The `..base` update then moves only
            // the remaining fields, which Rust permits. Cloning `base` here
            // would both be unnecessary and fail after the partial move.
            let emitted_base = emit_mir_expr(&upd.base, emit_ctx)?;
            let owned_final_base = local_of(&upd.base.node)
                .is_some_and(|base| super::ownership::root_is_owned(base, emit_ctx))
                && crate::ir::mir::field_moves::update_base_is_final(upd);
            // The base's last reads are in the new values and none of them
            // takes a field the update keeps: the values run first, then the
            // base moves, instead of being copied before them.
            let owned_final_base = owned_final_base || values_end_base(upd, emit_ctx);
            if record_is_boxed(upd.type_id, &upd.type_name, emit_ctx) {
                let base = if moved_replaced_field || owned_final_base {
                    emitted_base.clone()
                } else {
                    mir_clone_arg(emitted_base.clone(), &upd.base.node, emit_ctx)
                };
                let moved = base == emitted_base;
                if record_is_counted(upd.type_id, &upd.type_name, emit_ctx) {
                    let record = format!("{rust_type}__Fields");
                    let moved = moved || values_end_base(upd, emit_ctx);
                    return emit_counted_record_update(upd, &record, parts, moved, &base, emit_ctx);
                }
                if !moved && values_end_base(upd, emit_ctx) {
                    // The base's last reads are in the new values, and none
                    // of them moves a field the update keeps: run the
                    // values, then move the base into a binding and write
                    // there, instead of copying it first.
                    let depth = emit_ctx.record_alias.map_or(0, |alias| alias.depth + 1);
                    let name = format!("__record{depth}");
                    let values: String = parts
                        .iter()
                        .enumerate()
                        .map(|(i, (_, value))| format!("let __field{i} = {value}; "))
                        .collect();
                    let writes: String = parts
                        .iter()
                        .enumerate()
                        .map(|(i, (field, _))| format!("{name}.{field} = __field{i}; "))
                        .collect();
                    return Some(format!(
                        "{{ {values}let mut {name} = {emitted_base}; {writes}{name} }}"
                    ));
                }
                let record = format!("{rust_type}__Fields");
                return emit_boxed_record_update(upd, &record, parts, moved, &base, emit_ctx);
            }
            if owned_final_base
                && !moved_replaced_field
                && local_of(&upd.base.node)
                    .is_some_and(|base| base.last_use && !emit_ctx.moved_roots.contains(&base.slot))
            {
                // The base read is the record's last use, so no new field
                // value reads it, and no field read moved any of it. Move
                // the record, then assign each field: the replaced value
                // drops at once instead of staying in a partially moved
                // local until the end of the function.
                let assigns: String = parts
                    .iter()
                    .map(|(field, value)| format!("__updated.{field} = {value}; "))
                    .collect();
                return Some(format!(
                    "{{ let mut __updated = {emitted_base}; {assigns}__updated }}"
                ));
            }
            // A final base whose new field values move fields out of it
            // (`T.update(s, window = f(s.window.created))`) moves after them;
            // those values only ever move fields this update replaces.
            let base = if moved_replaced_field || owned_final_base {
                emitted_base.clone()
            } else {
                mir_clone_arg(emitted_base.clone(), &upd.base.node, emit_ctx)
            };
            let parts: Vec<String> = parts
                .iter()
                .map(|(field, value)| format!("{field}: {value}"))
                .collect();
            // Aver evaluates the base before the new field values, and the
            // last-use facts follow that order: in
            // `T.update(f(x), a = x)` the `x` in the field is the last read,
            // so it moves. Rust evaluates `..base` after the fields, so a
            // base that is not a moved place is bound first, where Aver
            // evaluates it. A moved place (`..s`, `..s.walk`) stays last:
            // Rust moves only the fields the new values left, which the
            // field-move facts already account for.
            if update_base_runs_before_fields(upd, base != emitted_base, emit_ctx) {
                return Some(format!(
                    "{{ let __base = {}; {} {{ {}, ..__base }} }}",
                    base,
                    rust_type,
                    parts.join(", ")
                ));
            }
            Some(format!(
                "{} {{ {}, ..{} }}",
                rust_type,
                parts.join(", "),
                base
            ))
        }
        MirExpr::Construct(spanned_ctor) => {
            // Built-in ctors emit Result / Option wrappers; user
            // ctors resolve through the symbol table for
            // module-qualified path mangling. Both mirror HIR's
            // `clone_arg` on every arg.
            let con = &spanned_ctor.node;
            match con.ctor {
                MirCtor::Builtin(builtin) => {
                    let (name, takes_arg) = match builtin {
                        BuiltinCtor::ResultOk => ("Ok", true),
                        BuiltinCtor::ResultErr => ("Err", true),
                        BuiltinCtor::OptionSome => ("Some", true),
                        BuiltinCtor::OptionNone => ("None", false),
                    };
                    if !takes_arg {
                        // `Option.None` — no args, no parens.
                        return Some(name.to_string());
                    }
                    let mut args = Vec::with_capacity(con.args.len());
                    for a in &con.args {
                        args.push(mir_clone_arg(
                            emit_mir_expr(a, emit_ctx)?,
                            &a.node,
                            emit_ctx,
                        ));
                    }
                    Some(format!("{}({})", name, args.join(", ")))
                }
                MirCtor::User(ctor_id) => {
                    // Resolve `CtorId` → owning type → variant name
                    // via the symbol table, then route the
                    // qualified type name through
                    // `resolve_module_call` for module-path
                    // mangling.
                    let ctor_entry = emit_ctx.symbol_table.ctor_entry(ctor_id);
                    let variant_name = ctor_entry.name.clone();
                    let type_entry = emit_ctx.symbol_table.type_entry(ctor_entry.owning_type);
                    let qualified = type_entry.key.canonical();
                    let mut args = Vec::with_capacity(con.args.len());
                    for a in &con.args {
                        args.push(mir_clone_arg(
                            emit_mir_expr(a, emit_ctx)?,
                            &a.node,
                            emit_ctx,
                        ));
                    }
                    let args_str = args.join(", ");
                    // HIR emits a nullary variant as a unit variant
                    // (`E::Point`, no parens). Mirror that so
                    // zero-arg ctors match.
                    let head = if let Some((prefix, suffix)) =
                        resolve_module_call(&qualified, emit_ctx.module_prefixes)
                    {
                        format!("{}::{}", module_prefix_to_rust_path(prefix), suffix)
                    } else {
                        qualified
                    };
                    // A thin sum's constructor is a function taking the
                    // struct of its fields (see `representation::is_thin_sum`);
                    // one without fields is a constant, written as an enum's.
                    // The coverage walk has no codegen context and only asks
                    // whether this renders.
                    let thin = emit_ctx.codegen.is_some_and(|cg| {
                        super::representation::type_is_thin(ctor_entry.owning_type, cg)
                    });
                    if con.args.is_empty() {
                        Some(format!("{}::{}", head, variant_name))
                    } else if thin {
                        // The struct's fields sit where `field_layout` put
                        // them; the arguments are evaluated as declared.
                        let positions = emit_ctx
                            .codegen
                            .and_then(|cg| super::field_layout::of_ctor_id(ctor_id, cg));
                        let payload = super::field_layout::construction(
                            &format!("{head}__{variant_name}"),
                            &args,
                            positions,
                        );
                        // The node is built in the memory of an enclosing
                        // arm's token that fits it, when one is in scope
                        // (see [`MirEmitCtx::reuse_tokens`]).
                        let tokens: Vec<String> = emit_ctx
                            .reuse_tokens
                            .iter()
                            .filter(|(id, _)| *id == ctor_entry.owning_type)
                            .map(|(_, name)| format!("&{name}"))
                            .collect();
                        match tokens.is_empty() {
                            true => Some(format!("{head}::{variant_name}({payload})")),
                            false => Some(format!(
                                "{head}::new_in([{}], {payload})",
                                tokens.join(", ")
                            )),
                        }
                    } else {
                        Some(format!("{}::{}({})", head, variant_name, args_str))
                    }
                }
            }
        }
        MirExpr::IfThenElse(spanned_ite) => emit_mir_if_then_else(&spanned_ite.node, emit_ctx),
        MirExpr::Match(spanned_match) => emit_mir_match(&spanned_match.node, emit_ctx),
        MirExpr::IndependentProduct(spanned_ip) => {
            emit_mir_independent_product(&spanned_ip.node, emit_ctx)
        }
        // A fn referenced as a *value* (`callWith(dbl)` passes `dbl`).
        // Post-#379, a fn value only ever enters through a `Fn(..)` param,
        // so the name is always a plain fn name — but mirror HIR's
        // `ResolvedLeafOp::StaticRef` in full (incl. the variant-vs-fn
        // refinement + module-path mangling) so the emit is byte-identical.
        // The VM does the same (`compile_ident` → `symbol_ref`).
        MirExpr::FnValue(name) => Some(emit_mir_static_ref(name, emit_ctx)),
        // ETAP-2 representation boundaries (inserted by the
        // `bare_i64::rewrite_for_rust` MIR->MIR pass). Codegen no longer
        // DECIDES where a boundary goes — the rewrite already inserted it —
        // it just lowers the node:
        //   Box(x)   — x evaluates to a raw `i64`; box it into `AverInt`.
        //   Unbox(x) — x evaluates to an `AverInt`; narrow to raw `i64`
        //              via the checked `to_i64()` (the analysis proved the
        //              value fits, so the `expect` never fires).
        MirExpr::Box(inner) => {
            // A length is raw only in its `i64` form; the builtin's own
            // rendering is the boxed one.
            let raw = match emit_ctx.bare.length_interval(&inner.node) {
                Some(_) => emit_bare_i64(inner, emit_ctx)?,
                None => emit_mir_expr(inner, emit_ctx)?,
            };
            Some(format!("aver_rt::AverInt::from_i64({})", raw))
        }
        MirExpr::Unbox(inner) => {
            let boxed = emit_mir_expr(inner, emit_ctx)?;
            // A branch narrowed as a whole is parenthesized.
            let boxed = match inner.node {
                MirExpr::Match(_) | MirExpr::IfThenElse(_) => format!("({boxed})"),
                _ => boxed,
            };
            Some(format!(
                "{}.to_i64().expect(\"Int out of i64 range\")",
                boxed
            ))
        }
        _ => None,
    }
}

/// Emit a persistent Map successor by partially moving the field replaced by
/// an owned record update.
///
/// `Store.update(store, values = Map.set(store.values, ...))` may become
/// `Store { values: store.values.insert_owned(...), ..store }`: the explicit
/// `values` initializer consumes that field, while Rust's struct-update tail
/// moves only the remaining fields. The exact same-field guard is load-bearing;
/// moving `store.values` to initialize a *different* field would leave
/// `..store` needing an already-moved field.
/// The new field values of `T.update(base, …)` as `(field, value)`, and
/// whether a value took its field out of the base (an owned successor).
fn emit_update_parts(
    upd: &crate::ir::mir::MirRecordUpdate,
    packed_u8: bool,
    ctx: &MirEmitCtx<'_>,
) -> Option<(Vec<(String, String)>, bool)> {
    let mut parts = Vec::with_capacity(upd.updates.len());
    let mut moved_replaced_field = false;
    let carrier = carrier_storage(upd.type_id, ctx);
    for f in &upd.updates {
        if let Some(storage) = carrier {
            parts.push((
                aver_name_to_rust(&f.name),
                emit_carrier_field(&f.value, storage, ctx)?,
            ));
            continue;
        }
        let update_base = local_of(&upd.base.node).map(|base| base.slot);
        let val = match emit_owned_record_field_successor(update_base, f, ctx) {
            Some(val) => {
                moved_replaced_field = true;
                val
            }
            None => mir_clone_arg(emit_mir_expr(&f.value, ctx)?, &f.value.node, ctx),
        };
        let val = if packed_u8 { pack_u8_list(val) } else { val };
        parts.push((aver_name_to_rust(&f.name), val));
    }
    Some((parts, moved_replaced_field))
}

/// Whether `T.update(base, …)` may move its base after running the new
/// values instead of copying it: the base is an owned local whose last reads
/// are inside the values, all through fields, and no read there that may move
/// takes a field the update keeps. Rust then moves the rest of the base, the
/// boxed record takes the values in place (`emit_boxed_record_update`), or a
/// counted record reads it where it moved (`emit_counted_record_update`).
fn values_end_base(upd: &crate::ir::mir::MirRecordUpdate, ctx: &MirEmitCtx<'_>) -> bool {
    let Some(base) = local_of(&upd.base.node) else {
        return false;
    };
    if !super::ownership::root_is_owned(base, ctx) || i64_carrier_record(upd.type_id, ctx) {
        return false;
    }
    let replaced: Vec<&str> = upd.updates.iter().map(|f| f.name.as_str()).collect();
    fn walk(
        expr: &MirExpr,
        slot: crate::ir::mir::LocalId,
        replaced: &[&str],
        ctx: &MirEmitCtx<'_>,
        last: &mut bool,
        bad: &mut bool,
    ) {
        if let Some((root, last_use, path)) = crate::ir::mir::field_moves::projection_root(expr)
            && root == slot
        {
            *last = *last || last_use;
            let movable = ctx
                .movable_projections
                .contains(&(expr as *const MirExpr as usize));
            let keeps = path.first().is_none_or(|f| !replaced.contains(&f.as_str()));
            *bad = *bad || path.is_empty() || (movable && keeps);
            return;
        }
        crate::ir::mir::expr::walk_children(expr, &mut |child| {
            walk(child, slot, replaced, ctx, last, bad)
        });
    }
    let (mut last, mut bad) = (false, false);
    for field in &upd.updates {
        walk(
            &field.value.node,
            base.slot,
            &replaced,
            ctx,
            &mut last,
            &mut bad,
        );
    }
    last && !bad
}

/// Whether this field read takes its field out of the record, leaving the
/// empty list (see [`MirEmitCtx::taken_fields`]): the record is a `mut`
/// param taken by value, held as a plain struct, and the field is stored as
/// the list it is.
pub(super) fn takes_field(expr: &MirExpr, ctx: &MirEmitCtx<'_>) -> bool {
    let MirExpr::Project(project) = expr else {
        return false;
    };
    if !ctx
        .taken_fields
        .contains(&(expr as *const MirExpr as usize))
        || super::ownership::through_counted(expr, ctx)
    {
        return false;
    }
    let Some(root) = local_of(&project.node.base.node) else {
        return false;
    };
    let Some(Type::Named { id, name }) = project.node.base.ty() else {
        return false;
    };
    super::ownership::root_is_owned(root, ctx)
        && ctx.is_owned_param(&aver_name_to_rust(&root.name))
        && carrier_storage(*id, ctx).is_none()
        && packed_u8_carrier(*id, name, ctx) == Some(false)
}

/// Whether the record type of a literal or update is kept behind a `Box`
/// (see [`super::representation::is_boxed_record`]).
pub(super) fn record_is_boxed(
    id: Option<crate::ir::TypeId>,
    name: &str,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    ctx.codegen.is_some_and(|cg| {
        super::representation::type_is_boxed_record(id, name, cg, ctx.current_module_scope)
    })
}

/// Whether the record type of a literal or update is kept behind a counted
/// pointer (see [`super::representation::is_counted_record`]).
pub(super) fn record_is_counted(
    id: Option<crate::ir::TypeId>,
    name: &str,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    ctx.codegen.is_some_and(|cg| {
        super::representation::type_is_counted_record(id, name, cg, ctx.current_module_scope)
    })
}

/// `T.update(base, f = v, …)` of a record behind a counted pointer. The
/// record is turned into a `Box` of its own once (`Counted::into_box`,
/// which copies the fields only when another owner shares them), the new
/// values are written and fields moved through that `Box` as for a record
/// that is always boxed, and the `Box` is turned back (`Counted::from_box`),
/// all in the same node when the update held the only owner:
/// - a base that moves (`moved`, the record's last use, or its last reads
///   are in the values, see [`values_end_base`]) is bound first, and the
///   values read it there, unless a field of it moved out earlier or a
///   value reads the local that holds it as a whole;
/// - a base that is copied is bound after the values, which read the
///   original;
/// - otherwise the fields go into a new node.
fn emit_counted_record_update(
    upd: &crate::ir::mir::MirRecordUpdate,
    record: &str,
    parts: Vec<(String, String)>,
    moved: bool,
    base: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let depth = ctx.record_alias.map_or(0, |alias| alias.depth + 1);
    let name = format!("__record{depth}");
    let in_box = |base: &str, parts: &[(String, String)]| {
        format!(
            "{{ let mut {name} = aver_rt::Counted::into_box({base}); {}aver_rt::Counted::from_box({name}) }}",
            write_fields(&name, parts)
        )
    };
    let place = crate::ir::mir::field_moves::projection_root(&upd.base.node);
    let holder = projection_root_local(&upd.base.node);
    if let (Some((root, _, path)), Some(holder), true) = (place, holder, moved) {
        // An owned parameter that holds the record is written where it is,
        // as for a record that is always boxed: a move out of the place on
        // another branch does not reach here.
        let in_param = ctx.is_owned_param(&aver_name_to_rust(&holder.name));
        if !moved_before_or_beside(upd, root, &path, !in_param, ctx) {
            let alias = RecordAlias {
                place: &upd.base.node,
                name: &name,
                depth,
                outer: ctx.record_alias,
            };
            let inner = MirEmitCtx {
                record_alias: Some(&alias),
                ..*ctx
            };
            // A value that reads the record whole (`k = f(r.st)`) reads the
            // counted record, not the `Box`: it and every value before it
            // run first, as emitted outside the alias, so the order stays.
            let before = upd
                .updates
                .iter()
                .rposition(|field| reads_place_whole(&field.value.node, root, &path))
                .map_or(0, |i| i + 1);
            // The copies the perf notes name are those of the values this
            // emits: the ones before `before` as `parts` rendered them, the
            // rest as rendered inside the alias.
            let values = |range: std::ops::Range<usize>| {
                upd.updates[range].iter().map(|field| &field.value.node)
            };
            let outer = super::perf_notes::take_copies(values(0..before), ctx);
            super::perf_notes::take_copies(values(before..upd.updates.len()), ctx);
            let (inside, _) = emit_update_parts(upd, false, &inner)?;
            super::perf_notes::take_copies(values(0..before), ctx);
            super::perf_notes::put_copies(outer, ctx);
            // The base moves as it is emitted outside the alias.
            let base = emit_mir_expr(&upd.base, ctx)?;
            if before == 0 {
                return Some(in_box(&base, &inside));
            }
            let value = |i: usize| match i < before {
                true => &parts[i].1,
                false => &inside[i].1,
            };
            let early: String = (0..before)
                .map(|i| format!("let __field{i} = {}; ", value(i)))
                .collect();
            let late: String = (before..parts.len())
                .map(|i| format!("let __field{i} = {}; ", value(i)))
                .collect();
            let writes: String = parts
                .iter()
                .enumerate()
                .map(|(i, (field, _))| format!("{name}.{field} = __field{i}; "))
                .collect();
            return Some(format!(
                "{{ {early}let mut {name} = aver_rt::Counted::into_box({base}); {late}{writes}aver_rt::Counted::from_box({name}) }}"
            ));
        }
        let fields: Vec<String> = parts.iter().map(|(f, v)| format!("{f}: {v}")).collect();
        return Some(format!(
            "aver_rt::Counted::new({record} {{ {}, ..aver_rt::Counted::into_inner({base}) }})",
            fields.join(", ")
        ));
    }
    if moved {
        // A computed base: its own node, bound before the values.
        return Some(in_box(base, &parts));
    }
    // A copied base: the values read the original, then the copy is
    // written.
    let values: String = parts
        .iter()
        .enumerate()
        .map(|(i, (_, value))| format!("let __field{i} = {value}; "))
        .collect();
    let writes: String = parts
        .iter()
        .enumerate()
        .map(|(i, (field, _))| format!("{name}.{field} = __field{i}; "))
        .collect();
    Some(format!(
        "{{ {values}let mut {name} = aver_rt::Counted::into_box({base}); {writes}aver_rt::Counted::from_box({name}) }}"
    ))
}

/// Every new value of an update run before any field of `target` is
/// written, since a value may read the old value of another replaced field.
fn write_fields(target: &str, parts: &[(String, String)]) -> String {
    match parts {
        [(field, value)] => format!("{target}.{field} = {value}; "),
        _ => {
            let values: String = parts
                .iter()
                .enumerate()
                .map(|(i, (_, value))| format!("let __field{i} = {value}; "))
                .collect();
            let writes: String = parts
                .iter()
                .enumerate()
                .map(|(i, (field, _))| format!("{target}.{field} = __field{i}; "))
                .collect();
            values + &writes
        }
    }
}

/// Whether the place an update's base names moved out before the update,
/// or a new value reads the local holding it as a whole (see
/// [`reads_record_holder`]): the base cannot then be bound for the values
/// to read it there. A field under the place never moved out: the place
/// holds a counted record, which gives out its fields only by reference.
fn moved_before_or_beside(
    upd: &crate::ir::mir::MirRecordUpdate,
    root: crate::ir::mir::LocalId,
    path: &[String],
    moves_count: bool,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    fn addresses(expr: &MirExpr, out: &mut HashSet<usize>) {
        out.insert(expr as *const MirExpr as usize);
        crate::ir::mir::expr::walk_children(expr, &mut |child| addresses(child, out));
    }
    let mut inside = HashSet::from([&upd.base.node as *const MirExpr as usize]);
    for field in &upd.updates {
        addresses(&field.value.node, &mut inside);
    }
    let moved_before = moves_count
        && ctx.moved_paths.iter().any(|(addr, slot, moved)| {
            *slot == root && moved.as_slice() == path && !inside.contains(addr)
        });
    moved_before
        || upd
            .updates
            .iter()
            .any(|field| reads_record_holder(&field.value.node, root, path))
}

/// Whether `expr` reads the place `root.path` itself, as a whole record.
fn reads_place_whole(expr: &MirExpr, root: crate::ir::mir::LocalId, path: &[String]) -> bool {
    if let Some((slot, _, read)) = crate::ir::mir::field_moves::projection_root(expr) {
        return slot == root && read == path;
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || reads_place_whole(child, root, path);
    });
    found
}

/// Whether `expr` is a place an enclosing update has bound under a name of
/// its own (see [`RecordAlias`]), which holds the record in a `Box`.
pub(super) fn is_record_alias(expr: &MirExpr, ctx: &MirEmitCtx<'_>) -> bool {
    record_alias_for(expr, ctx).is_some()
}

/// `T.update(base, f = v, …)` of a boxed record. A base that is cloned or
/// computed is a box of its own: its fields are written in turn. A base
/// that moves (`moved`, the record's last use) keeps its box, which takes
/// the new values in place:
/// - a record held by an owned parameter (a `mut` binding) is written
///   where it is, after the values run, as Rust's `..base` would;
/// - any other moves into a binding first, and the values read it there,
///   unless a field of it moved out earlier or a value reads the local
///   that holds it as a whole;
/// - otherwise the fields go into a new box.
fn emit_boxed_record_update(
    upd: &crate::ir::mir::MirRecordUpdate,
    record: &str,
    parts: Vec<(String, String)>,
    moved: bool,
    base: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let depth = ctx.record_alias.map_or(0, |alias| alias.depth + 1);
    let name = format!("__record{depth}");
    // Every value runs before any field is written, since a value may
    // read the old value of another replaced field.
    let write = |target: &str, parts: &[(String, String)]| match parts {
        [(field, value)] => format!("{target}.{field} = {value}; "),
        _ => {
            let values: String = parts
                .iter()
                .enumerate()
                .map(|(i, (_, value))| format!("let __field{i} = {value}; "))
                .collect();
            let writes: String = parts
                .iter()
                .enumerate()
                .map(|(i, (field, _))| format!("{target}.{field} = __field{i}; "))
                .collect();
            values + &writes
        }
    };
    let in_binding = |parts: &[(String, String)]| {
        format!(
            "{{ let mut {name} = {base}; {}{name} }}",
            write(&name, parts)
        )
    };
    let place = crate::ir::mir::field_moves::projection_root(&upd.base.node);
    let holder = projection_root_local(&upd.base.node);
    let (Some((root, _, path)), Some(holder)) = (place.filter(|_| moved), holder) else {
        return Some(in_binding(&parts));
    };
    if ctx.is_owned_param(&aver_name_to_rust(&holder.name)) {
        return Some(format!("{{ {}{base} }}", write(base, &parts)));
    }
    fn addresses(expr: &MirExpr, out: &mut HashSet<usize>) {
        out.insert(expr as *const MirExpr as usize);
        crate::ir::mir::expr::walk_children(expr, &mut |child| addresses(child, out));
    }
    let mut inside = HashSet::from([&upd.base.node as *const MirExpr as usize]);
    for field in &upd.updates {
        addresses(&field.value.node, &mut inside);
    }
    let moved_before = ctx.moved_paths.iter().any(|(addr, slot, moved)| {
        *slot == root && moved.starts_with(&path) && !inside.contains(addr)
    });
    let beside = upd
        .updates
        .iter()
        .any(|field| reads_record_holder(&field.value.node, root, &path));
    if !moved_before && !beside {
        let alias = RecordAlias {
            place: &upd.base.node,
            name: &name,
            depth,
            outer: ctx.record_alias,
        };
        let inner = MirEmitCtx {
            record_alias: Some(&alias),
            ..*ctx
        };
        // The values are emitted again inside the alias: the copies the
        // perf notes name are that render's.
        super::perf_notes::take_copies(upd.updates.iter().map(|f| &f.value.node), ctx);
        let (parts, _) = emit_update_parts(upd, false, &inner)?;
        return Some(in_binding(&parts));
    }
    let fields: Vec<String> = parts.iter().map(|(f, v)| format!("{f}: {v}")).collect();
    Some(format!(
        "Box::new({record} {{ {}, ..*{base} }})",
        fields.join(", ")
    ))
}

/// Whether `expr` reads the local `root` other than through `path` or a
/// path beside it: as a whole, or through a field `path` lies under.
pub(super) fn reads_record_holder(
    expr: &MirExpr,
    root: crate::ir::mir::LocalId,
    path: &[String],
) -> bool {
    if let Some((slot, _, read)) = crate::ir::mir::field_moves::projection_root(expr) {
        return slot == root && read.len() < path.len() && path.starts_with(&read);
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || reads_record_holder(child, root, path);
    });
    found
}

/// The name an enclosing boxed-record update bound `expr` to, when `expr`
/// is the place it moved (see [`RecordAlias`]).
fn record_alias_for<'a>(expr: &MirExpr, ctx: &MirEmitCtx<'a>) -> Option<&'a str> {
    let mut alias = ctx.record_alias;
    while let Some(a) = alias {
        if same_place(expr, a.place) {
            return Some(a.name);
        }
        alias = a.outer;
    }
    None
}

fn same_place(a: &MirExpr, b: &MirExpr) -> bool {
    match (a, b) {
        (MirExpr::Local(x), MirExpr::Local(y)) => x.node.slot == y.node.slot,
        (MirExpr::Project(x), MirExpr::Project(y)) => {
            x.node.field == y.node.field && same_place(&x.node.base.node, &y.node.base.node)
        }
        _ => false,
    }
}

fn emit_owned_record_field_successor(
    required_base: Option<LocalId>,
    field: &crate::ir::mir::MirRecordField,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let MirExpr::Call(call) = &field.value.node else {
        return None;
    };
    let MirCallee::Builtin(builtin) = call.node.callee else {
        return None;
    };
    let name = ctx
        .mir_builtins
        .get(builtin.0 as usize)
        .map(String::as_str)?;
    if !matches!(name, "Map.set" | "Map.remove") {
        return None;
    }

    let target = call.node.args.first()?;
    let MirExpr::Project(project) = &target.node else {
        return None;
    };
    let target_base = local_of(&project.node.base.node)?;
    if required_base.is_some_and(|base| target_base.slot != base)
        || !ctx.is_owned_param(&target_base.name)
        || !target_base.last_use
        || project.node.field != field.name
    {
        return None;
    }

    // A record behind a counted pointer gives out its map only by
    // reference; an update reads it through a `Box` of its own instead.
    if super::ownership::through_counted(&target.node, ctx) {
        return None;
    }
    let receiver = emit_mir_expr(target, ctx)?;
    match name {
        "Map.set" if call.node.args.len() == 3 => {
            let key = mir_clone_arg(
                emit_mir_expr(&call.node.args[1], ctx)?,
                &call.node.args[1].node,
                ctx,
            );
            let value = mir_clone_arg(
                emit_mir_expr(&call.node.args[2], ctx)?,
                &call.node.args[2].node,
                ctx,
            );
            Some(format!("{}.insert_owned({}, {})", receiver, key, value))
        }
        "Map.remove" if call.node.args.len() == 2 => {
            let key = emit_mir_expr(&call.node.args[1], ctx)?;
            Some(format!("{}.remove_owned(&{})", receiver, key))
        }
        _ => None,
    }
}

/// Emit one program-defined or standard capability call through the
/// native provider registry generated for this Rust artifact.
///
/// Policy parity with the VM: when the project carries an `aver.toml`
/// policy (and the replay runtime is not the active door), an operation
/// in a policy-guarded namespace (`Http.`/`Disk.`/`Env.`) checks its
/// first String argument through `aver_policy` BEFORE the provider
/// invoke. The check runs on the encoded `ProviderValue` so the
/// argument is still evaluated exactly once.
fn emit_mir_capability_call(
    operation: &crate::capability::CapabilityOperation,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    // An operation generic over a key carries the concrete type this program
    // pinned it to. Generated Rust names real types everywhere, so the
    // instantiation happens here rather than at the provider, and the
    // generated codec for that key type is emitted beside the program's own.
    // Reading the key walks the whole program, and `Wait.poll` is the one
    // operation that has one, so the ordinary call never pays for it.
    let key = (!operation.type_params.is_empty())
        .then(|| ctx.codegen.and_then(super::wait_key_type))
        .flatten();
    let operation = &crate::capability::work::instantiate_operation(operation, key.as_ref());
    let return_type = match ctx.codegen {
        Some(codegen) => super::types::type_to_rust_scoped(
            &operation.return_type,
            codegen,
            ctx.current_module_scope,
        ),
        None => super::types::type_to_rust(&operation.return_type),
    };
    let minted = operation
        .minted_resource
        .as_deref()
        .map(|name| format!("Some({name:?})"))
        .unwrap_or_else(|| "None".to_string());
    let expected = operation.return_type.display();

    // The policy door only exists when the project renders `aver_policy`
    // and the replay runtime is not the active wrap.
    let policy_helper = ctx
        .codegen
        .filter(|codegen| codegen.policy.is_some() && !codegen.emit_replay_runtime)
        .and_then(|_| super::builtins::policy_check_helper(&operation.canonical_name));

    let mut owned_args = Vec::with_capacity(args.len());
    for arg in args {
        owned_args.push(mir_clone_arg(emit_mir_expr(arg, ctx)?, &arg.node, ctx));
    }
    let owned_arg_types = operation
        .params
        .iter()
        .map(|(_, ty)| match ctx.codegen {
            Some(codegen) => {
                super::types::type_to_rust_scoped(ty, codegen, ctx.current_module_scope)
            }
            None => super::types::type_to_rust(ty),
        })
        .collect::<Vec<_>>();

    let job_kind = (operation.canonical_name.ends_with(".begin")
        || operation.canonical_name.ends_with(".take"))
        && ctx.codegen.is_some_and(|codegen| {
            crate::capability::work::is_job_kind(&codegen.capabilities, &operation.module)
        });
    let native_begin = job_kind && operation.canonical_name.ends_with(".begin");
    let native_take = job_kind && operation.canonical_name.ends_with(".take");
    let invoke_with = |names: &[String]| {
        let freezes = ctx.codegen.is_some_and(|codegen| codegen.rust_freezes);
        let encoded = names
            .iter()
            .map(|name| match (native_begin, freezes) {
                // The first task begun here freezes what it holds (see
                // `aver_rt::freeze`): a place in the code, a flag of its own.
                (true, true) => format!(
                    "crate::provider_support::encode_work_task_frozen({name}, {:?}, {{ static __FROZEN_TASK: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false); &__FROZEN_TASK }}, |__task, __f| {{ #[allow(unused_imports)] use aver_rt::freeze::{{ViaFreeze as _, ViaSkip as _}}; let _ = (&aver_rt::freeze::Probe(__task)).freeze_into(__f); }})",
                    operation.module
                ),
                (true, false) => format!(
                    "crate::provider_support::encode_work_task({name}, {:?})",
                    operation.module
                ),
                _ => format!(
                    "crate::provider_support::encode({name}, {:?})",
                    operation.module
                ),
            })
            .collect::<Vec<_>>()
            .join(", ");
        if native_take {
            return format!(
                "{{ let answer: {} = crate::provider_support::invoke_work_take({:?}, {:?}, vec![{}], {:?}); answer }}",
                return_type, operation.module, operation.canonical_name, encoded, expected
            );
        }
        format!(
            "crate::provider_support::invoke::<{}>({:?}, {:?}, vec![{}], {}, {:?})",
            return_type, operation.module, operation.canonical_name, encoded, minted, expected
        )
    };

    if let Some(helper) = policy_helper.filter(|_| !owned_args.is_empty()) {
        // Argument 0 is evaluated, encoded once, policy-checked as the
        // encoded String, then moved into the invoke vec — one value
        // from one evaluation, exactly like the builtin seam's shared
        // temp. It skips `encode` on the invoke because it is already
        // a `ProviderValue`.
        let names = (0..owned_args.len())
            .map(|index| generated_ident(&format!("provider_arg{index}")))
            .collect::<Vec<_>>();
        let policy_path = generated_ident("policy_path");
        let mut lines = vec!["{".to_string()];
        lines.push("    crate::cancel_checkpoint_now();".to_string());
        for ((name, value), ty) in names.iter().zip(&owned_args).zip(&owned_arg_types) {
            lines.push(format!("    let {name}: {ty} = {value};"));
        }
        lines.push(format!(
            "    let {} = crate::provider_support::encode({}, {:?});",
            names[0], names[0], operation.module
        ));
        lines.push(format!(
            "    if let aver_rt::provider::ProviderValue::String({policy_path}) = &{} {{ {}({:?}, {policy_path}).expect(\"aver.toml policy violation\"); }}",
            names[0], helper, operation.canonical_name,
        ));
        let mut invoke_args = vec![names[0].clone()];
        invoke_args.extend(names[1..].iter().map(|name| {
            format!(
                "crate::provider_support::encode({name}, {:?})",
                operation.module
            )
        }));
        lines.push(format!(
            "    crate::provider_support::invoke::<{}>({:?}, {:?}, vec![{}], {}, {:?})",
            return_type,
            operation.module,
            operation.canonical_name,
            invoke_args.join(", "),
            minted,
            expected
        ));
        lines.push("}".to_string());
        return Some(lines.join("\n"));
    }

    if !operation.is_effectful()
        || !ctx
            .codegen
            .is_some_and(|codegen| codegen.emit_replay_runtime)
    {
        let names = (0..owned_args.len())
            .map(|index| generated_ident(&format!("provider_arg{index}")))
            .collect::<Vec<_>>();
        let mut lines = vec!["{".to_string()];
        // Effectful provider calls cross a host boundary, so they take
        // the same cancel checkpoint every effectful builtin takes —
        // without it, a cancelled `!`/`?!` branch could no longer
        // interrupt a service that moved onto a provider.
        if operation.is_effectful() {
            lines.push("    crate::cancel_checkpoint_now();".to_string());
        }
        for ((name, value), ty) in names.iter().zip(&owned_args).zip(&owned_arg_types) {
            lines.push(format!("    let {name}: {ty} = {value};"));
        }
        lines.push(format!("    {}", invoke_with(&names)));
        lines.push("}".to_string());
        return Some(lines.join("\n"));
    }

    let replay = operation.replay?.as_str();
    let names = (0..owned_args.len())
        .map(|index| generated_ident(&format!("provider_arg{index}")))
        .collect::<Vec<_>>();
    let json_args = names
        .iter()
        .map(|name| format!("crate::aver_replay::ReplayValue::to_replay_json(&{name})"))
        .collect::<Vec<_>>()
        .join(", ");
    let mut lines = vec!["{".to_string()];
    for ((name, value), ty) in names.iter().zip(&owned_args).zip(&owned_arg_types) {
        lines.push(format!("    let {name}: {ty} = {value};"));
    }
    lines.push("    crate::cancel_checkpoint_now();".to_string());
    lines.push(format!(
        "    crate::aver_replay::invoke_capability_effect({:?}, {:?}, crate::aver_replay::effect_args({:?}, || vec![{}]), || {})",
        operation.canonical_name,
        replay,
        operation.canonical_name,
        json_args,
        invoke_with(&names)
    ));
    lines.push("}".to_string());
    Some(lines.join("\n"))
}

/// `Lib.greeting.text`: a field of a binding another module exposes. Its
/// base is the static ref (the binding's getter) and the field an ordinary
/// projection of it.
fn reads_field_of_module_binding(dotted: &str, ctx: &MirEmitCtx<'_>) -> bool {
    let Some(cg) = ctx.codegen else {
        return false;
    };
    resolve_module_call(dotted, ctx.module_prefixes).is_some_and(|(prefix, rest)| {
        rest.split_once('.')
            .is_some_and(|(head, _)| cg.is_module_binding(Some(prefix), head))
    })
}

/// Mirror of HIR's `ResolvedLeafOp::StaticRef` emit
/// (`src/codegen/rust/expr.rs`): a fn / variant referenced as a value.
/// Refines a dotted name that resolves to a known user-defined variant to
/// the Rust enum-variant form (`Shape::Point`); otherwise emits the
/// module-mangled fn reference (`Fibonacci::fib`) or the bare
/// `aver_name_to_rust(name)`. `Option.None` / `None` collapse to `None`.
///
/// `is_user_type` needs the full `CodegenContext`; on the coverage /
/// test path (`codegen` is `None`) the variant refinement is skipped —
/// the parity gate isn't active there, so the conservative fn-reference
/// shape is fine (coverage only inspects `Some` vs `None`).
fn emit_mir_static_ref(name: &str, ctx: &MirEmitCtx<'_>) -> String {
    // A module-level binding of the module being emitted is answered by its
    // getter (`emit_module_binding_getters`).
    if let Some(cg) = ctx.codegen
        && cg.is_module_binding(ctx.current_module_scope, name)
    {
        return format!("{}()", module_binding_getter(name));
    }
    // A binding another module exposes, read as `Module.name`: that
    // module's own getter.
    if let Some(cg) = ctx.codegen
        && let Some((prefix, bare)) = resolve_module_call(name, ctx.module_prefixes)
        && cg.is_module_binding(Some(prefix), bare)
    {
        return format!(
            "{}::{}()",
            module_prefix_to_rust_path(prefix),
            module_binding_getter(bare)
        );
    }
    if name == "Option.None" || name == "None" {
        return "None".to_string();
    }
    // `BranchPath.Root` is the canonical-root nullary value (Oracle
    // structural addressing). It lowers to a `FnValue` rather than a
    // call, so it surfaces here — emit the `aver_rt` root constructor.
    if name == "BranchPath.Root" {
        return "aver_rt::BranchPath::root()".to_string();
    }
    if let Some((type_name, variant_name)) = name.rsplit_once('.')
        && let Some(cg) = ctx.codegen
    {
        let is_user = |n: &str| crate::codegen::common::is_user_type(n, cg);
        if is_user(type_name) {
            return if let Some((prefix, _)) = resolve_module_call(name, ctx.module_prefixes) {
                let module_path = module_prefix_to_rust_path(prefix);
                let bare_type = type_name
                    .rsplit_once('.')
                    .map(|(_, t)| t)
                    .unwrap_or(type_name);
                format!("{}::{}::{}", module_path, bare_type, variant_name)
            } else {
                format!("{}::{}", type_name, variant_name)
            };
        }
        if let Some((_, bare_type)) = type_name.rsplit_once('.')
            && is_user(bare_type)
        {
            return if let Some((prefix, _)) = resolve_module_call(name, ctx.module_prefixes) {
                let module_path = module_prefix_to_rust_path(prefix);
                format!("{}::{}::{}", module_path, bare_type, variant_name)
            } else {
                format!("{}::{}", bare_type, variant_name)
            };
        }
    }
    let static_ref = if let Some((prefix, bare)) = resolve_module_call(name, ctx.module_prefixes) {
        let module_path = module_prefix_to_rust_path(prefix);
        format!("{}::{}", module_path, aver_name_to_rust(bare))
    } else {
        aver_name_to_rust(name)
    };

    adapt_first_class_fn_ref(name, static_ref, ctx)
}

/// Adapt a user function's optimized Rust ABI to Aver's canonical `Fn` ABI.
///
/// A source-level `Fn(Shape) -> Int` is a value-taking function pointer:
/// `fn(Shape) -> AverInt`. Ordinary generated Rust functions deliberately use
/// borrow-by-default and therefore expose `fn(&Shape) -> AverInt` internally.
/// Passing that function item directly produces E0308 even though both sides
/// have the same Aver signature (issue #952).
///
/// A non-capturing closure is itself coercible to a plain fn pointer, so use it
/// as a zero-state ABI adapter whenever the target borrows at least one
/// parameter. The closure owns canonical arguments and lends only the positions
/// required by the target's internal signature. Scalar-only and self-TCO
/// functions keep the bare function item fast path.
fn adapt_first_class_fn_ref(name: &str, static_ref: String, ctx: &MirEmitCtx<'_>) -> String {
    let Some(cg) = ctx.codegen else {
        return static_ref;
    };
    let lookup = if name.contains('.') {
        name.to_string()
    } else if let Some(scope) = ctx.current_module_scope {
        format!("{scope}.{name}")
    } else {
        name.to_string()
    };
    let Some(fn_id) = crate::codegen::common::fn_id_for_dotted_name(cg, &lookup)
        .or_else(|| crate::codegen::common::fn_id_for_dotted_name(cg, name))
    else {
        return static_ref;
    };
    let Some(resolved) = cg.resolved_program.fn_by_id(fn_id) else {
        return static_ref;
    };

    // A lone self-TCO function borrows only the params its loop lends (see
    // [`self_loop_lends`]); mutual-TCO members have borrow-by-default public
    // wrappers.
    let borrow_mask = super::expr::param_borrow_mask(fn_id, resolved, cg);
    if !borrow_mask.iter().any(|borrowed| *borrowed) {
        return static_ref;
    }

    let params: Vec<String> = (0..resolved.params.len())
        .map(|i| generated_ident(&format!("aver_fn_arg{i}")))
        .collect();
    let args: Vec<String> = params
        .iter()
        .zip(borrow_mask)
        .enumerate()
        .map(|(i, (param, borrowed))| {
            if super::lent_option::is_lent(&cg.rust_lent_options, fn_id, i) {
                format!("{param}.as_ref()")
            } else if borrowed {
                format!("&{param}")
            } else {
                param.clone()
            }
        })
        .collect();
    format!(
        "|{}| {}({})",
        params.join(", "),
        static_ref,
        args.join(", ")
    )
}

/// Render one free-standing `verify`-case expression through the MIR
/// walker. `resolved` is the already-lifted `ResolvedExpr`. Lowers it via
/// `lower_top_level_value` against a clone of the entry `MirProgram` (the
/// same isolation the VM uses for top-level statements: builtin /
/// instantiation table growth stays local to the clone), then emits it
/// with a **program-level** [`MirEmitCtx`] (no params / locals — verify
/// exprs have no fn anchor).
///
/// Returns `None` when the expr is outside the lowerable subset OR the
/// walker can't render it — the per-expr signal for the caller to emit a
/// hard codegen diagnostic (the verify-only Oracle/trace residual that
/// never built on the Rust backend). The `#[test]` / `assert_eq!` /
/// Result-`?` scaffolding is unaffected; only the expression string
/// changes.
pub(super) fn emit_mir_verify_expr(
    resolved: &Spanned<crate::ir::hir::ResolvedExpr>,
    ctx: &CodegenContext,
) -> Option<String> {
    // The enclosing `#[test]` fn returns `Result<(), String>`; generated
    // fns error with generated types, so `?` must Debug-format the error
    // into a `String` at each propagation site (see `try_err_to_string`).
    emit_mir_program_level(resolved, &mut |_| {}, true, ctx)
}

/// A free expression, as [`emit_mir_verify_expr`] renders one, with `bind`
/// applied to its MIR first and `?` left as it is.
pub(super) fn emit_mir_value(
    resolved: &Spanned<crate::ir::hir::ResolvedExpr>,
    bind: &mut dyn FnMut(&mut Spanned<MirExpr>),
    ctx: &CodegenContext,
) -> Option<String> {
    emit_mir_program_level(resolved, bind, false, ctx)
}

fn emit_mir_program_level(
    resolved: &Spanned<crate::ir::hir::ResolvedExpr>,
    bind: &mut dyn FnMut(&mut Spanned<MirExpr>),
    try_err_to_string: bool,
    ctx: &CodegenContext,
) -> Option<String> {
    let base = ctx.mir_program.as_ref()?;
    // Clone so the lowerer's builtin / instantiation table growth stays
    // local to this expression (mirrors the VM top-level path #338).
    let mut prog = base.clone();
    let mut lowered = crate::ir::mir::lower_top_level_value(resolved, &mut prog).ok()?;
    bind(&mut lowered);
    let lowered = crate::ir::mir::optimize::bare_i64_rewrite::rewrite_free_value(
        lowered,
        &ctx.bare_i64,
        &ctx.mutual_tco_members,
    );
    let policy = MirFnEmitPolicy::empty();
    // Lend the grown clone's builtin table (it backs `Call(Builtin(id))`
    // resolution and may carry a builtin the lowering just interned) plus
    // the full `ctx` for the borrow / ctor helpers.
    let mut emit_ctx = MirEmitCtx::program_level(ctx, &policy, &prog.builtins);
    emit_ctx.try_err_to_string = try_err_to_string;
    emit_mir_expr(&lowered, &emit_ctx)
}

/// Render the **`main` fn body** through the MIR walker. `main` is the
/// one entry-point that DOES carry a `ResolvedFnDef` (reachable via
/// `fn_id_for_decl` → `resolved_program.fn_by_id` → `mir_program.fn_by_id`),
/// so — unlike the free-standing verify / top-stmt exprs — its body has a
/// real fn anchor: we build the borrow policy from the resolved main
/// (`from_resolved`, borrow-by-default, the non-TCO shape) and emit via
/// the same `for_fn` ctx + `emit_mir_fn_body` every other fn uses.
///
/// `fn_id` is the resolved-main FnId the caller already computed
/// (`entry_module_sections` runs `fn_id_for_decl` for every fn). Returns
/// `None` when there's no MIR program, the main FnId has no lowered
/// `MirFn`, or the walker can't render the body — the signal for the
/// caller to emit a hard codegen diagnostic. The `fn main()` /
/// `-> Result<…>` signature and the guest/replay wrappers are unaffected;
/// only the body string moves onto MIR.
///
/// The tail of a `main` whose outcome the root `fn main` reads (`Unit`,
/// `Int`, `Result<Unit, String>`) goes through `aver_rt::exit_after_main`,
/// so a program run once ends the process there, before the values `main`
/// still holds are freed one by one. A recording run is left as it is: its
/// scope writes the recording after `main` returns.
pub(super) fn emit_mir_main_body(fn_id: crate::ir::FnId, ctx: &CodegenContext) -> Option<String> {
    let mir_fn = ctx.mir_program.as_ref()?.fn_by_id(fn_id)?;
    let resolved = ctx.resolved_program.fn_by_id(fn_id)?;
    // Main lives in the entry module → no module scope. Borrow-by-default
    // matches the non-TCO shape the main body uses.
    let mut policy =
        MirFnEmitPolicy::from_resolved(resolved, None, /* borrow_by_default */ true);
    policy.apply_bare_i64(fn_id, ctx);
    let emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
    let exits = !ctx.emit_replay_runtime
        && match &resolved.return_type {
            Type::Unit | Type::Int => true,
            Type::Result(ok, err) => **ok == Type::Unit && **err == Type::Str,
            _ => false,
        };
    if exits {
        emit_mir_fn_body_with_tail(&mir_fn.body, &emit_ctx, &|tail| {
            format!("aver_rt::exit_after_main({tail})")
        })
    } else {
        emit_mir_fn_body(&mir_fn.body, &emit_ctx)
    }
}

/// Render a **guest-entry fn's inner body** through the MIR walker. The
/// guest-entry fn (the self-host's `runGuestCliProgram`) has its body
/// wrapped in the `aver_replay::with_guest_scope[_args][_result]` (replay
/// scope) and `crate::self_host_support::with_program_fn_store` (self-host
/// state) templates — pure string wrappers the caller keeps unchanged —
/// while the INNER body string is rendered here.
///
/// Unlike `main`, the caller already holds the `&ResolvedFnDef` (and its
/// `fn_id`), so this takes the resolved fn directly rather than looking it
/// up by `FnId`. The borrow policy is rebuilt with
/// `build_fn_ectx_from_resolved`'s rules (borrow-by-default, the non-TCO
/// shape; guest-entry returns before the `has_tco` branch). `scope` is the
/// owning module prefix (`None` for the entry-module guest-entry).
///
/// Returns `None` when there's no MIR program, the guest-entry FnId has
/// no lowered `MirFn`, or the walker can't render the body — the signal
/// for the caller to emit a hard codegen diagnostic. Only the body
/// string moves onto MIR; the replay / self-host-state wrappers stay
/// template text.
pub(super) fn emit_mir_guest_entry_body(
    resolved_fd: &crate::ir::hir::ResolvedFnDef,
    scope: Option<&str>,
    ctx: &CodegenContext,
) -> Option<String> {
    let mir_fn = ctx.mir_program.as_ref()?.fn_by_id(resolved_fd.fn_id)?;
    let mut policy =
        MirFnEmitPolicy::from_resolved(resolved_fd, scope, /* borrow_by_default */ true);
    // The non-TCO signature takes the owned params by value, so the body
    // must read them as owned values too.
    policy.apply_own_param(mir_fn, ctx);
    policy.apply_bare_i64(resolved_fd.fn_id, ctx);
    let emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
    emit_mir_fn_body(&mir_fn.body, &emit_ctx)
}

/// One rendered top-level statement value, and the one fact about it the
/// caller cannot see from the emitted string.
pub(super) struct TopStmtValue {
    /// The rendered Rust expression.
    pub value: String,
    /// `true` when the MIR value has no observable effect and cannot trap
    /// — the SAME classification
    /// [`crate::ir::mir::optimize::dead_code::is_pure`] applies inside a
    /// fn body. A fn body's statement chain lowers to a `Let` chain that
    /// the DCE pass then walks, so a pure value bound to a name nothing
    /// reads is gone before any emitter sees it. Module-level statements
    /// are lowered one value at a time, outside `MirProgram.fns`, so DCE
    /// never runs on them: without this flag the caller has no way to
    /// apply the same rule and the two positions diverge.
    pub pure: bool,
}

/// Render every **top-level statement value** through the MIR walker,
/// all-or-nothing. Free-standing module-scope statements (`x = expr` / a
/// bare `expr`) belong to no `ResolvedFnDef`, so this mirrors the VM
/// top-level path (#338): clone the entry `MirProgram` ONCE (so the
/// lowerer's builtin / instantiation table growth stays consistent
/// across all the statements that share it), lower each statement's
/// already-resolved value via `lower_top_level_value`, and **pre-check**
/// that every value both lowers AND the walker renders it — deciding
/// before emitting anything so a mid-walk reject never leaves a
/// half-written main body (exactly what the VM `compile_top_level` does
/// with `mir_expr_compilable`).
///
/// Returns the rendered values in statement order on full success (the
/// caller wraps each in the explicit `let {name} @ _ = …;` /
/// bare-expr-discard
/// `…;` templating), or `None` if there's no MIR program or ANY
/// statement falls outside the lowerable / renderable subset — the
/// signal for the caller to emit a hard codegen diagnostic for the block
/// (the verify-only Oracle/trace residual).
pub(super) fn emit_mir_top_stmt_values(
    resolved_values: &[&Spanned<crate::ir::hir::ResolvedExpr>],
    ctx: &CodegenContext,
) -> Option<Vec<TopStmtValue>> {
    let base = ctx.mir_program.as_ref()?;
    // One clone shared across every statement: the lowerer grows its
    // builtin / instantiation tables in place, so all the `Call(Builtin)`
    // ids the walker resolves key off the same grown table (mirrors the
    // VM lowering one `prog` for the whole `__top_level__` chunk).
    let mut prog = base.clone();
    let lowered: Vec<Spanned<MirExpr>> = resolved_values
        .iter()
        .map(|value| {
            let lowered = crate::ir::mir::lower_top_level_value(value, &mut prog).ok()?;
            Some(
                crate::ir::mir::optimize::bare_i64_rewrite::rewrite_free_value(
                    lowered,
                    &ctx.bare_i64,
                    &ctx.mutual_tco_members,
                ),
            )
        })
        .collect::<Option<_>>()?;
    let policy = MirFnEmitPolicy::empty();
    let emit_ctx = MirEmitCtx::program_level(ctx, &policy, &prog.builtins);
    // All-or-nothing: render every value before returning any, so a
    // single un-renderable statement falls the WHOLE block back to HIR
    // rather than leaving a half-MIR / half-HIR main body.
    lowered
        .iter()
        .map(|low| {
            Some(TopStmtValue {
                value: emit_mir_expr(low, &emit_ctx)?,
                pure: crate::ir::mir::optimize::dead_code::is_pure(low),
            })
        })
        .collect::<Option<Vec<_>>>()
}

/// The Rust fn that answers a module-level binding's value. The `__`
/// prefix is the compiler's own namespace (the parser rejects user names
/// that start with it), and behind it any Aver identifier — a Rust keyword
/// such as `static` included — is a plain Rust identifier.
pub(super) fn module_binding_getter(name: &str) -> String {
    format!("__binding_{name}")
}

/// One getter fn per module-level binding of `scope` (`None` = the entry).
///
/// A binding (`base = 40` outside any fn) is read from fn bodies, so it
/// cannot live as a `let` in `main` the way it once did: a fn reading it
/// named a variable that did not exist there, and rustc rejected the
/// program. Each binding becomes `__binding_<name>()`, which evaluates the
/// value once per process and hands out clones; a read of the binding
/// anywhere in the module renders as a call to it
/// ([`emit_mir_static_ref`]). The checker allows no effects in a binding's
/// value, so evaluating it on first read gives the value the VM computes
/// before `main`.
///
/// A binding whose type or value the walker cannot render becomes a
/// `compile_error!` naming it, never a silently missing fn.
pub(super) fn emit_module_binding_getters(scope: Option<&str>, ctx: &CodegenContext) -> String {
    let bindings = ctx.module_bindings(scope);
    if bindings.is_empty() {
        return String::new();
    }
    let mut policy = MirFnEmitPolicy::empty();
    policy.current_module_scope = scope.map(str::to_string);
    let mut out = String::new();
    for binding in &bindings {
        let getter = module_binding_getter(&binding.name);
        let rendered = binding.declared_type().map(|ty| {
            let resolved = ctx.resolve_expr(&binding.value, scope);
            let value = ctx.mir_program.as_ref().and_then(|base| {
                let mut prog = base.clone();
                let lowered = crate::ir::mir::lower_top_level_value(&resolved, &mut prog).ok()?;
                let lowered = crate::ir::mir::optimize::bare_i64_rewrite::rewrite_free_value(
                    lowered,
                    &ctx.bare_i64,
                    &ctx.mutual_tco_members,
                );
                let emit_ctx = MirEmitCtx::program_level(ctx, &policy, &prog.builtins);
                // The `OnceLock` initialiser owns the value it returns: a
                // bare `>i64` literal is the place of a static and is cloned.
                emit_mir_expr(&lowered, &emit_ctx)
                    .map(|code| super::ownership::materialize_owned(code, &lowered.node, &emit_ctx))
            });
            (super::types::type_to_rust_scoped(&ty, ctx, scope), value)
        });
        match rendered {
            Ok((rust_ty, Some(value))) => {
                // A build that freezes (see `aver_rt::freeze`) freezes the
                // value once it is computed: its static keeps it for the
                // whole process, and every read on every thread copies it.
                // A type without a walk is left as it is.
                let value = match ctx.rust_freezes {
                    true => format!(
                        "{{ let __value = {value}; aver_rt::freeze::kept(|__f| {{ #[allow(unused_imports)] use aver_rt::freeze::{{ViaFreeze as _, ViaSkip as _}}; let _ = (&aver_rt::freeze::Probe(&__value)).freeze_into(__f); }}); __value }}"
                    ),
                    false => value,
                };
                out.push_str(&format!(
                    "/// The module-level binding `{name}`.\n\
                     #[allow(non_snake_case)]\n\
                     pub fn {getter}() -> {rust_ty} {{\n    \
                     static VALUE: std::sync::OnceLock<{rust_ty}> = std::sync::OnceLock::new();\n    \
                     aver_rt::module_value(&VALUE, || {value}).clone()\n}}\n\n",
                    name = binding.name,
                ));
            }
            failed => {
                let reason = match failed {
                    Err(reason) => reason,
                    _ => "the Rust backend cannot render its value".to_string(),
                };
                let refusal = super::toplevel::emit_program_refusal_expr(
                    ctx,
                    format!(
                        "the module-level binding `{}` (line {}) is not compiled: {reason}",
                        binding.name, binding.value.line
                    ),
                );
                out.push_str(&format!(
                    "#[allow(non_snake_case, unreachable_code)]\npub fn {getter}() -> ! {refusal}\n\n"
                ));
            }
        }
    }
    out
}

/// Emit `MirExpr::IndependentProduct` (`(a, b, c)!` / `(a, b, c)?!`)
/// byte-identical to HIR's `ResolvedExpr::IndependentProduct` arm
/// (`super::expr`). The Rust backend is the one target that truly
/// PARALLELIZES the product (the VM and wasm-gc lower it sequentially):
/// every element but the first runs as a task of `aver_rt::work::scope`, on a worker of its
/// own, and the first runs on the thread that reaches the product.
///
/// Mirror notes (the three behaviors this arm must preserve to stay
/// byte-equal under the parity gate):
///
/// 1. **`?!` (`unwrap_results == true`).** A shared `__cancel_flag`
///    (`Arc<AtomicBool>`) is threaded into every branch via
///    `run_cancelable_branch`; a branch that produces `Err` sets the
///    flag so siblings can short-circuit (the *cancel* independence
///    mode — `complete` ignores the flag, but the emitted shape is the
///    same; the runtime decides). Joined branches are folded by
///    `emit_parallel_result_tuple_unwrap` (which unwraps the
///    `ParallelBranch::Completed` wrapper, then propagates the first
///    `Err` with `?`).
/// 2. **`!` (`unwrap_results == false`).** Same `thread::scope`/`spawn`,
///    but no cancel flag and no unwrap — joined branch values fold
///    straight into a tuple via `emit_tuple_from_vars` (a bare product
///    of `Result`s, preserved positionally).
/// 3. **Replay sequential fallback.** When `emit_replay_runtime` is on,
///    the parallel body is wrapped in
///    `if is_effect_tracking_active() { <sequential replay groups> }
///    else { <parallel> }`. The sequential arm uses
///    `enter_effect_group` / `set_effect_branch(i)` / `exit_effect_group`
///    so per-branch effects record/replay deterministically on one
///    thread; the parallel arm additionally captures + re-installs the
///    parallel scope context per spawned branch.
///
/// Each element is rendered through `mir_clone_arg` (the byte-identical
/// mirror of HIR's `clone_arg`). The `run_cancelable_branch` /
/// `ParallelBranch` / parallel-scope runtime is emitted UNCONDITIONALLY
/// by `super::runtime`, so no new runtime is needed.
fn emit_mir_independent_product(
    ip: &crate::ir::mir::MirIndependentProduct,
    emit_ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    // A branch may run on a thread of its own: a reuse token of an
    // enclosing arm stays with the code that holds it.
    let branch_ctx = MirEmitCtx {
        reuse_tokens: &[],
        ..*emit_ctx
    };
    let emit_ctx = &branch_ctx;
    let mut parts: Vec<String> = Vec::with_capacity(ip.items.len());
    for it in &ip.items {
        parts.push(mir_clone_arg(
            emit_mir_expr(it, emit_ctx)?,
            &it.node,
            emit_ctx,
        ));
    }

    let n = parts.len();
    let result_prefix = generated_ident("r");
    let value_prefix = generated_ident("v");
    let branch_prefix = generated_ident("b");
    let parallel_scope = generated_ident("parallel_scope");
    let cancel_flag = generated_ident("cancel_flag");
    let thread_scope = generated_ident("s");
    let branch_result = generated_ident("result");
    // The replay flag lives on the full `CodegenContext`; the coverage /
    // test path has none → treat as no replay (mirror of HIR's
    // `ctx.emit_replay_runtime`, conservative on the coverage walk).
    let has_replay = emit_ctx.codegen.is_some_and(|c| c.emit_replay_runtime);
    let unwrap = ip.unwrap_results;

    // A single-thread build (`[rust] threads = "one"`): the elements run
    // one after another, left to right, on the thread that reaches the
    // product, a schedule the language allows for every product. With no
    // product on threads of its own the program counts references with
    // plain instructions (aver-rt's `plain-counts`).
    if !has_replay && emit_ctx.codegen.is_some_and(|c| c.single_thread) {
        let mut code = String::from("{ ");
        for (i, part) in parts.iter().enumerate() {
            code.push_str(&format!("let {result_prefix}{i} = {part}; "));
        }
        if unwrap {
            code.push_str(&emit_result_tuple_unwrap(&result_prefix, &value_prefix, n));
            code.push_str("? }");
        } else {
            code.push_str(&emit_tuple_from_vars(&result_prefix, n));
            code.push_str(" }");
        }
        return Some(code);
    }

    // The first time the product at this place runs, everything its
    // elements read from outside is frozen before its threads start (see
    // `aver_rt::freeze`): a place in the code, a flag of its own. A
    // capture of a type that cannot be frozen is skipped. Elements that read
    // nothing from outside freeze nothing, and get no flag.
    let mut captured: Vec<String> = Vec::new();
    for item in &ip.items {
        for local in mir_free_locals(&item.node).values() {
            let name = aver_name_to_rust(&local.name);
            if !captured.contains(&name) {
                captured.push(name);
            }
        }
    }
    let mut code = String::new();
    if !captured.is_empty() {
        let walks: String = captured
            .iter()
            .map(|name| format!("let _ = (&aver_rt::freeze::Probe(&{name})).freeze_into(__f); "))
            .collect();
        code.push_str(&format!(
            "{{ {{ static __FROZEN_SITE: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false); aver_rt::freeze::at_first_fork(&__FROZEN_SITE, |__f| {{ #[allow(unused_imports)] use aver_rt::freeze::{{ViaFreeze as _, ViaSkip as _}}; {walks}}}); }} "
        ));
    }
    if has_replay {
        // Runtime branch: if recording/replaying, execute sequentially
        // with replay groups (thread_local state stays on one thread).
        code.push_str("if crate::aver_replay::is_effect_tracking_active() { ");
        code.push_str("crate::aver_replay::enter_effect_group(); ");
        for (i, part) in parts.iter().enumerate() {
            code.push_str(&format!(
                "crate::aver_replay::set_effect_branch({i}); let {result_prefix}{i} = {part}; "
            ));
        }
        code.push_str("crate::aver_replay::exit_effect_group(); ");
        if unwrap {
            code.push_str(&emit_result_tuple_unwrap(&result_prefix, &value_prefix, n));
            code.push('?');
        } else {
            code.push_str(&emit_tuple_from_vars(&result_prefix, n));
        }
        code.push_str(" } else { ");
    }

    if unwrap {
        code.push_str("{ ");
        if has_replay {
            code.push_str(&format!(
                "let {parallel_scope} = crate::aver_replay::capture_parallel_scope_context(); "
            ));
        }
        code.push_str(&format!(
            "let {cancel_flag} = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)); "
        ));
        code.push_str(&format!("aver_rt::work::scope(|{thread_scope}| {{ "));
        for (i, part) in parts.iter().enumerate() {
            let branch_scope = generated_ident(&format!("parallel_scope{i}"));
            let branch_cancel = generated_ident(&format!("cancel_flag{i}"));
            if has_replay {
                code.push_str(&format!("let {branch_scope} = {parallel_scope}.clone(); "));
            }
            code.push_str(&format!("let {branch_cancel} = {cancel_flag}.clone(); "));
            let has_captures = emit_parallel_capture_bindings(&mut code, i, &ip.items, emit_ctx);
            if has_replay {
                code.push_str(&format!(
                    "crate::aver_replay::with_parallel_scope_context({branch_scope}.clone(), move || "
                ));
            }
            code.push_str(&format!(
                "{{ crate::run_cancelable_branch({branch_cancel}.clone(), move || {{ let {branch_result} = "
            ));
            code.push_str(part);
            code.push_str(&format!(
                "; if let Err(_) = &{branch_result} {{ {branch_cancel}.store(true, std::sync::atomic::Ordering::Relaxed); }} {branch_result} }}) }}"
            ));
            if has_replay {
                code.push(')');
            }
            code.push_str(if has_captures { ") }; " } else { "); " });
        }
        for i in 0..n {
            code.push_str(&format!(
                "let {branch_prefix}{i} = {}; ",
                emit_parallel_join(i)
            ));
        }
        code.push_str(&emit_parallel_result_tuple_unwrap(
            &branch_prefix,
            &result_prefix,
            &value_prefix,
            n,
        ));
        code.push_str(" })? }");
    } else {
        if has_replay {
            code.push_str(&format!(
                "let {parallel_scope} = crate::aver_replay::capture_parallel_scope_context(); "
            ));
        }
        code.push_str(&format!("aver_rt::work::scope(|{thread_scope}| {{ "));
        for (i, part) in parts.iter().enumerate() {
            if has_replay {
                let branch_scope = generated_ident(&format!("parallel_scope{i}"));
                code.push_str(&format!("let {branch_scope} = {parallel_scope}.clone(); "));
                let has_captures =
                    emit_parallel_capture_bindings(&mut code, i, &ip.items, emit_ctx);
                code.push_str(&format!(
                    "crate::aver_replay::with_parallel_scope_context({branch_scope}.clone(), move || {part}))"
                ));
                code.push_str(if has_captures { " }; " } else { "; " });
            } else {
                let has_captures =
                    emit_parallel_capture_bindings(&mut code, i, &ip.items, emit_ctx);
                code.push_str(part);
                code.push_str(if has_captures { ") }; " } else { "); " });
            }
        }
        for i in 0..n {
            code.push_str(&format!(
                "let {result_prefix}{i} = {}; ",
                emit_parallel_join(i)
            ));
        }
        code.push_str(&emit_tuple_from_vars(&result_prefix, n));
        code.push_str(" }) ");
    }

    if has_replay {
        code.push('}');
    }
    if !captured.is_empty() {
        code.push_str(" }");
    }
    Some(code)
}

/// Start one scoped-thread binding and, when the branch reads source locals,
/// shadow every free local with a branch-owned capture before `spawn(move …)`.
///
/// A `.clone()` written *inside* a move closure does not protect the outer
/// value: constructing that closure has already moved the value. This was the
/// #1019 failure mode — branch 0 called `height.clone()` but captured `height`
/// itself, leaving branch 1 with an E0382 use-after-move. The lexical block
/// keeps each shadow local to one spawn expression, so every closure owns an
/// independent value while the function's original remains available for all
/// sibling captures.
///
/// A capture moves into its branch instead of being cloned when this branch
/// holds the local's final read and no later branch reads it: the last-use
/// pass reads the product left to right, so a final read here means nothing
/// after the product reads the local either. Earlier branches have already
/// cloned their own copies by the time this spawn moves the original, and a
/// later branch that also reads the local keeps the move for itself.
///
/// Returns whether a capture block was opened; the caller closes either
/// `crate::spawn_branch(scope, …) };` or the capture-free `crate::spawn_branch(scope, …);` shape. Keeping the old
/// shape for capture-free branches avoids churn in generated Rust.
fn emit_parallel_capture_bindings(
    code: &mut String,
    branch: usize,
    items: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> bool {
    let item = &items[branch].node;
    let captures = mir_free_locals(item);
    let handle = generated_ident(&format!("h{branch}"));
    let thread_scope = generated_ident("s");
    // The first element is only a closure here: it runs on this thread
    // once the others are spawned (see [`emit_parallel_join`]).
    let start = if branch == 0 {
        "(move || ".to_string()
    } else {
        format!("crate::spawn_branch({thread_scope}, move || ")
    };
    code.push_str(&format!("let {handle} = "));
    if captures.is_empty() {
        code.push_str(&start);
        return false;
    }

    code.push_str("{ ");
    let later: Vec<BTreeMap<LocalId, MirLocal>> = items[branch + 1..]
        .iter()
        .map(|later| mir_free_locals(&later.node))
        .collect();
    for (slot, local) in &captures {
        let source_name = local.name.as_str();
        let rust_name = aver_name_to_rust(source_name);
        let final_read = (local.last_use || mir_expr_contains_last_use_of_slot(item, *slot))
            && !later.iter().any(|reads| reads.contains_key(slot));
        let local = MirLocal {
            last_use: final_read,
            ..local.clone()
        };
        let capture = materialize_scoped_thread_capture(rust_name.clone(), &local, ctx);
        code.push_str(&format!("let {rust_name} = {capture}; "));
    }
    code.push_str(&start);
    true
}

/// The value of element `branch` of a product, once every element has
/// started: the first runs now, on this thread, the way `rayon::join` runs
/// its first closure; the others are joined in order. A panic of the first
/// comes back as the `Err` a join gives, so either way `unwrap` panics the
/// same.
fn emit_parallel_join(branch: usize) -> String {
    let handle = generated_ident(&format!("h{branch}"));
    if branch == 0 {
        format!("crate::run_first_branch({handle}).unwrap()")
    } else {
        format!("{handle}.join().unwrap()")
    }
}

/// Free source locals read by one independent-product branch, keyed by MIR
/// identity for deterministic emission. `Let` and match-pattern slots are
/// branch-internal bindings, not captures; MIR slots are unique per function,
/// so collecting all branch-local binders first safely excludes them from the
/// subsequent read walk even when source names shadow one another.
fn mir_free_locals(item: &MirExpr) -> BTreeMap<LocalId, MirLocal> {
    fn pattern_bindings(pattern: &MirPattern, bound: &mut HashSet<LocalId>) {
        match pattern {
            MirPattern::Bind(slot, _) => {
                bound.insert(*slot);
            }
            MirPattern::Cons { head, tail, .. } => {
                bound.insert(*head);
                bound.insert(*tail);
            }
            MirPattern::Tuple(items) => {
                for item in items {
                    pattern_bindings(item, bound);
                }
            }
            MirPattern::Ctor { bindings, .. } => {
                bound.extend(bindings.iter().copied());
            }
            MirPattern::Wildcard | MirPattern::Literal(_) | MirPattern::EmptyList => {}
        }
    }

    fn collect_bound(expr: &MirExpr, bound: &mut HashSet<LocalId>) {
        match expr {
            MirExpr::Let(let_node) => {
                bound.insert(let_node.node.binding);
            }
            MirExpr::Match(match_node) => {
                for arm in &match_node.node.arms {
                    pattern_bindings(&arm.pattern, bound);
                }
            }
            _ => {}
        }
        crate::ir::mir::optimize::bare_i64::visit_children(expr, &mut |child| {
            collect_bound(child, bound);
        });
    }

    fn collect_reads(
        expr: &MirExpr,
        bound: &HashSet<LocalId>,
        captures: &mut BTreeMap<LocalId, MirLocal>,
    ) {
        if let MirExpr::Local(local) = expr
            && !local.node.name.is_empty()
            && !bound.contains(&local.node.slot)
        {
            captures
                .entry(local.node.slot)
                .or_insert_with(|| local.node.clone());
        }
        if let MirExpr::Call(call) = expr
            && let MirCallee::LocalSlot {
                slot,
                name,
                last_use,
            } = &call.node.callee
        {
            let slot = LocalId(u32::from(*slot));
            if !name.is_empty() && !bound.contains(&slot) {
                captures.entry(slot).or_insert_with(|| MirLocal {
                    slot,
                    last_use: *last_use,
                    name: name.clone(),
                });
            }
        }
        crate::ir::mir::optimize::bare_i64::visit_children(expr, &mut |child| {
            collect_reads(child, bound, captures);
        });
    }

    let mut bound = HashSet::new();
    collect_bound(item, &mut bound);
    let mut captures = BTreeMap::new();
    collect_reads(item, &bound, &mut captures);
    captures
}

/// Emit `MirExpr::IfThenElse` byte-identical to HIR's
/// `try_emit_bool_if_else` (the only producer of `IfThenElse` is the
/// MIR `bool_match_to_if` pass, which rewrites the exact two-arm bool
/// matches HIR routes through `try_emit_bool_if_else`).
///
/// Two HIR behaviors are mirrored here that the naive `if cond { then }
/// else { else }` emit misses:
///
/// 1. **Condition canonicalization.** HIR's
///    `classify_bool_subject_plan_resolved` never emits `>=` / `<=` /
///    `!=` in the condition: it rewrites `>=`→`<`, `<=`→`>`, `!=`→`==`
///    and *swaps* the then/else branches (`invert`). The MIR pass keeps
///    the source operator + branch order, so a `code >= 48` subject
///    renders as `if (code >= 48) { then } else { else }` where HIR
///    renders `if (code < 48) { else } else { then }`. Re-apply HIR's
///    rewrite so the two match.
/// 2. **Branch clone.** HIR runs each branch through `maybe_clone`
///    (owning position). Mirror with `materialize_owned` (a no-op for the
///    already-graduated cases, exact for the rest).
fn emit_mir_if_then_else(
    ite: &crate::ir::mir::MirIfThenElse,
    emit_ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    // HIR's `classify_bool_subject_plan_resolved` maps a comparison
    // subject to a canonical operator + an `invert` flag:
    //   ==  →  "==", keep ;  !=  →  "==", invert
    //   <   →  "<",  keep ;  >=  →  "<",  invert
    //   >   →  ">",  keep ;  <=  →  ">",  invert
    // `invert == true` swaps the then/else branches. Crucially, HIR's
    // `try_emit_bool_if_else` renders the condition operands with a
    // *plain* `emit_expr` — it does NOT apply the `BinOp` arm's
    // string-literal `&*x == "lit"` deref. So a `match name == "_"`
    // subject emits `name == AverStr::from("_")` in the condition, not
    // `&*name == "_"`. Mirror that by emitting the comparison cond
    // directly here from the raw operand renders, bypassing the
    // deref-applying `BinOp` arm.
    let (cond, then_src, else_src) = mir_if_cond_and_branches(ite, emit_ctx)?;

    let then_branch =
        materialize_owned(emit_mir_expr(then_src, emit_ctx)?, &then_src.node, emit_ctx);
    let else_branch =
        materialize_owned(emit_mir_expr(else_src, emit_ctx)?, &else_src.node, emit_ctx);
    Some(format!(
        "if {} {{ {} }} else {{ {} }}",
        cond, then_branch, else_branch
    ))
}

// ── Match (Wave 2) ──────────────────────────────────────────────────────
//
// `MirExpr::Match` → Rust source byte-identical to HIR's `emit_match`
// (`src/codegen/rust/expr.rs`). The strategy is to reuse the *shared*
// recognition + emit machinery the HIR walker already routes through:
//
//   1. Translate each `MirPattern` → `ResolvedPattern` (resolving ctor
//      identity through the symbol table, exactly as the resolver
//      stamped it). Build synthetic `ResolvedMatchArm`s carrying those
//      patterns + neutral bodies.
//   2. Pre-render every arm body via the MIR walker (`emit_mir_expr` +
//      `materialize_owned`). If any arm body can't render, the whole
//      match falls back to HIR. The dispatch/list emitters take a
//      `body_for_arm` closure; we map each synthetic arm back to its
//      pre-rendered MIR body by pointer offset into the synthetic slice.
//   3. Drive the SAME selection ladder `emit_match` uses (single-arm
//      irrefutable → `let`; borrowed-param `match_on_ref`; list match;
//      dispatch table; generic `match`) using the SAME shared
//      classifier (`classify_match_dispatch_plan_resolved`) and the
//      SAME `emit_dispatch_table_match` / `emit_list_match` /
//      `emit_pattern` / `emit_pattern_rebindings` functions.
//
// Bool two-arm matches never reach here — the MIR optimizer's
// `bool_match_to_if` already rewrote them to `MirExpr::IfThenElse`
// (handled by the dedicated arm in `emit_mir_expr`). So this arm only
// ever sees list / dispatch-table / generic shapes, exactly the
// non-bool subset HIR's `emit_match` reaches after its own bool short
// circuit. Any shape the walker can't reproduce byte-identically
// returns `None` and the parity gate falls back safely.

/// Mirror of HIR's `is_irrefutable_pattern` over `ResolvedPattern`.
fn resolved_pattern_is_irrefutable(pat: &ResolvedPattern) -> bool {
    match pat {
        ResolvedPattern::Wildcard | ResolvedPattern::Ident(_) => true,
        ResolvedPattern::Tuple(pats) => pats.iter().all(resolved_pattern_is_irrefutable),
        _ => false,
    }
}

/// Translate a `MirPattern` → `ResolvedPattern`, resolving ctor
/// identity through the symbol table the same way the resolver pass
/// stamped it (so `emit_pattern` / `emit_pattern_rebindings` /
/// `classify_*` see the exact `ResolvedPattern` shape the HIR walker
/// would have). Returns `None` for any pattern shape the walker can't
/// translate yet (none currently — every `MirPattern` maps).
fn mir_pattern_to_resolved(pat: &MirPattern, ctx: &MirEmitCtx<'_>) -> Option<ResolvedPattern> {
    Some(match pat {
        MirPattern::Wildcard => ResolvedPattern::Wildcard,
        MirPattern::Literal(lit) => ResolvedPattern::Literal(lit.clone()),
        // A `Bind` is HIR's `Ident` binding (`x -> …`). The source
        // binder name is what HIR emits.
        MirPattern::Bind(_, name) => ResolvedPattern::Ident(name.clone()),
        MirPattern::EmptyList => ResolvedPattern::EmptyList,
        MirPattern::Cons {
            head_name,
            tail_name,
            ..
        } => ResolvedPattern::Cons(head_name.clone(), tail_name.clone()),
        MirPattern::Tuple(sub) => {
            let mut parts = Vec::with_capacity(sub.len());
            for p in sub {
                parts.push(mir_pattern_to_resolved(p, ctx)?);
            }
            ResolvedPattern::Tuple(parts)
        }
        MirPattern::Ctor {
            ctor,
            binding_names,
            ..
        } => {
            let resolved_ctor = match ctor {
                MirCtor::Builtin(b) => ResolvedCtor::Builtin(*b),
                MirCtor::User(ctor_id) => {
                    // Resolve `CtorId` → owning type + variant name,
                    // exactly as the resolver stamped a user
                    // `ResolvedCtor::User`. `semantic_constructor_from_resolved_ctor`
                    // (used downstream by `emit_pattern` /
                    // `emit_pattern_rebindings`) reads `type_id` + `name`.
                    let entry = ctx.symbol_table.ctor_entry(*ctor_id);
                    ResolvedCtor::User {
                        ctor_id: *ctor_id,
                        type_id: entry.owning_type,
                        name: entry.name.clone(),
                    }
                }
            };
            ResolvedPattern::Ctor(resolved_ctor, binding_names.clone())
        }
    })
}

/// Build a neutral-bodied [`ResolvedMatchArm`] carrying just `pattern`.
/// The dispatch/list emitters only read `arm.pattern` + call the
/// `body_for_arm` closure; they never touch `arm.body`, so a `Unit`
/// literal placeholder is safe and the real MIR-rendered body is
/// supplied through the closure.
fn synthetic_arm(pattern: ResolvedPattern) -> ResolvedMatchArm {
    ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(Spanned {
            node: crate::ir::hir::ResolvedExpr::Literal(crate::ast::Literal::Unit),
            line: 0,
            ty: std::sync::OnceLock::new(),
            lazy: crate::ast::Lazy::Not,
        }),
        binding_slots: std::sync::OnceLock::new(),
    }
}

/// Emit Rust for a `MirExpr::Match`, byte-identical to HIR's
/// `emit_match`. Returns `None` (→ HIR fallback) when the subject or
/// any arm body can't render, when a pattern can't translate, or when
/// the match shape isn't one the walker reproduces yet.
fn emit_mir_match(m: &MirMatch, emit_ctx: &MirEmitCtx<'_>) -> Option<String> {
    // Default (non-TCO) arm-body renderer: emit the arm body through
    // the MIR walker, then `maybe_clone` for the owning position —
    // exactly HIR's per-arm
    // `maybe_clone(emit_expr(&arm.body.node, …), &arm.body.node, …)`.
    emit_mir_match_with(m, emit_ctx, &|arm_body, ctx| {
        let body = emit_mir_expr(arm_body, ctx)?;
        Some(materialize_owned(body, &arm_body.node, ctx))
    })
}

/// `match Vector.get(v, i)` that takes the element out and puts a
/// placeholder in at once (see [`crate::ir::mir::field_moves::VectorTake`]),
/// for an owned `v`: `replace_unchecked` moves the element out, and the arm
/// reads the written vector where the set stood.
fn emit_vector_take_match(
    m: &MirMatch,
    ctx: &MirEmitCtx<'_>,
    render_arm: &dyn Fn(&Spanned<MirExpr>, &MirEmitCtx<'_>) -> Option<String>,
) -> Option<String> {
    if ctx.taken_vector.is_some() {
        return None;
    }
    let take = crate::ir::mir::field_moves::vector_take_match(m, ctx.mir_builtins)?;
    if !local_of(&take.vector.node).is_some_and(|root| super::ownership::root_is_owned(root, ctx)) {
        return None;
    }
    let depth = ctx.record_alias.map_or(0, |alias| alias.depth + 1);
    let written = format!("__taken{depth}");
    let inner = MirEmitCtx {
        taken_vector: Some((&take.set.node as *const MirExpr as usize, &written)),
        ..*ctx
    };
    let some_body = render_arm(take.some, &inner)?;
    let none_body = render_arm(take.none, ctx)?;
    let place = match mir_expr_is_bare_i64(take.index, ctx) {
        true => format!("usize::try_from({}).ok()", emit_bare_i64(take.index, ctx)?),
        false => format!("({}).to_usize()", emit_mir_expr(take.index, ctx)?),
    };
    let vector = emit_mir_expr(take.vector, ctx)?;
    let value = mir_clone_arg(emit_mir_expr(take.value, ctx)?, &take.value.node, ctx);
    // A binder the source wrote as `_`.
    let element = match take.element.0 == u32::from(u16::MAX) {
        true => "_".to_string(),
        false => aver_name_to_rust(take.element_name),
    };
    Some(format!(
        "match {place}.filter(|__i| *__i < {vector}.len()) {{ None => {{ {none_body} }}, Some(__i) => {{ let ({written}, {element}) = {vector}.replace_unchecked(__i, {value}); {some_body} }} }}"
    ))
}

/// `match f(.., r, ..)` whose arms read only fields of the owned local `r`
/// (see [`crate::ir::mir::field_moves::EarlyMove`]): the fields are read
/// first, each under a name of its own, and `r` itself moves into the call
/// rather than being copied whole for it.
fn emit_early_move_match(
    m: &MirMatch,
    ctx: &MirEmitCtx<'_>,
    render_arm: &dyn Fn(&Spanned<MirExpr>, &MirEmitCtx<'_>) -> Option<String>,
) -> Option<String> {
    if ctx.early_move.is_some() {
        return None;
    }
    let early = ctx.early_moves.get(&(m as *const MirMatch as usize))?;
    let MirExpr::Call(call) = &m.subject.node else {
        return None;
    };
    let MirCallee::Fn(callee) = call.node.callee else {
        return None;
    };
    let (index, local) = call.node.args.iter().enumerate().find_map(|(index, arg)| {
        local_of(&arg.node)
            .filter(|local| local.slot == early.slot)
            .map(|local| (index, local))
    })?;
    if !super::ownership::root_is_owned(local, ctx) {
        return None;
    }
    // A param the callee borrows is lent as it is: the arms then move the
    // fields they read out of `r` themselves, and reading them first would
    // copy them.
    let name = ctx.symbol_table.fn_entry(callee).key.canonical();
    let borrowed = callee_borrow_mask(&name, call.node.args.len(), ctx.codegen?);
    if borrowed.get(index).copied().unwrap_or(true) {
        return None;
    }
    let root = aver_name_to_rust(&local.name);
    let depth = ctx.record_alias.map_or(0, |alias| alias.depth + 1);
    let names: Vec<(String, String)> = early
        .fields
        .iter()
        .map(|field| {
            let name = format!("__early{depth}_{}", aver_name_to_rust(field));
            (field.clone(), name)
        })
        .collect();
    let reads: String = names
        .iter()
        .map(|(field, name)| {
            format!(
                "let mut {name} = {root}.{}.clone(); ",
                aver_name_to_rust(field)
            )
        })
        .collect();
    // The subject moves `r`, and the arms read the fields under their
    // names; the ordinary path emits both under this ctx, which keeps it
    // from coming back here.
    let inner = MirEmitCtx {
        early_move: Some((early.slot, &names)),
        ..*ctx
    };
    let matched = emit_mir_match_with(m, &inner, render_arm)?;
    Some(format!("{{ {reads}{matched} }}"))
}

/// Core of [`emit_mir_match`], parameterized over how each arm body is
/// rendered. `render_arm` turns one arm's `Spanned<MirExpr>` body into
/// Rust source (or `None` → fall back). The default path renders bodies
/// as values (`maybe_clone`); the Wave-5 self-TCO loop path renders them
/// in tail position (self-`TailCall` → rebind + `continue`, value arm →
/// `return <expr>;`), so the same dispatch/list/generic machinery is
/// reused for TCO matches instead of forking the recognition.
fn emit_mir_match_with(
    m: &MirMatch,
    emit_ctx: &MirEmitCtx<'_>,
    render_arm: &dyn Fn(&Spanned<MirExpr>, &MirEmitCtx<'_>) -> Option<String>,
) -> Option<String> {
    if let Some(taken) = emit_vector_take_match(m, emit_ctx, render_arm) {
        return Some(taken);
    }
    if let Some(early) = emit_early_move_match(m, emit_ctx, render_arm) {
        return Some(early);
    }
    // Translate patterns up front — bail if any pattern can't map.
    let mut arms: Vec<ResolvedMatchArm> = Vec::with_capacity(m.arms.len());
    for arm in &m.arms {
        arms.push(synthetic_arm(mir_pattern_to_resolved(
            &arm.pattern,
            emit_ctx,
        )?));
    }

    // Pre-render every arm body, in arm order. `body_for_arm` (below)
    // maps a `&ResolvedMatchArm` back to its index by pointer offset
    // into `arms`, then reads the matching pre-rendered string. The parts
    // an arm only reads are borrowed in its body (see [`lent_parts`]).
    let path = match_path(m, &arms, emit_ctx);
    let reuse = list_reuse_target(m, path, emit_ctx);
    let takes_subject = takes_from_subject(m, &arms, path, emit_ctx);
    let mut lent: Vec<HashSet<String>> = Vec::with_capacity(m.arms.len());
    let mut taken: Vec<bool> = Vec::with_capacity(m.arms.len());
    let mut tokens: Vec<Option<String>> = Vec::with_capacity(m.arms.len());
    let mut arm_bodies: Vec<String> = Vec::with_capacity(m.arms.len());
    // The root of the vector a `match Vector.get(v, i)` lends its element
    // out of; an arm that hands the root on records its element in
    // `lent_elements` (see [`lent_vector_get_in_wrapper`]).
    let element_root = match path {
        MatchPath::LentWrapper => lent_vector_get_in_wrapper(m, emit_ctx)
            .and_then(|(vector, _)| projection_root_local(&vector.node))
            .map(|root| root.slot),
        _ => None,
    };
    // The lent self-loop param this match reads, by position: what an arm
    // binds out of it may become the param's next value as a borrow (see
    // [`lent_rebinds`]).
    let subject_param = lent_subject_param(&m.subject.node, emit_ctx);
    // The rests of the list this match lends (see [`lent_rebinds`]).
    let mut tails: HashSet<String> = HashSet::new();
    for (arm, resolved) in m.arms.iter().zip(&arms) {
        let slot_ctx;
        let emit_ctx = match (reuse, &arm.pattern) {
            (Some(target), MirPattern::Cons { .. }) => {
                slot_ctx = MirEmitCtx {
                    list_slot: Some(target),
                    ..*emit_ctx
                };
                &slot_ctx
            }
            _ => emit_ctx,
        };
        // A part borrowed from the subject needs the subject to stay: an arm
        // that hands the subject's local on borrows nothing from it.
        let keeps_subject = super::ownership::projection_root_local(&m.subject.node)
            .is_none_or(|root| reads_only_borrow(&arm.body.node, root.slot, emit_ctx));
        // An arm that owns every field it binds takes them out of the
        // subject's node (see [`takes_from_subject`]) and borrows nothing.
        let take = takes_subject && owns_every_binding(&arm.pattern, &arm.body, emit_ctx);
        // The token an arm that takes the fields keeps the node's memory
        // in, for the constructors of the sum the arm applies (see
        // [`take_fields`]): only when it applies one, and none when
        // measuring without tokens.
        let token = match (take, reuse_level(), &arm.pattern, emit_ctx.codegen) {
            (
                true,
                Reuse::Full,
                MirPattern::Ctor {
                    ctor: MirCtor::User(ctor_id),
                    ..
                },
                Some(codegen),
            ) => {
                let sum = emit_ctx.symbol_table.ctor_entry(*ctor_id).owning_type;
                // Numbered by depth: a token of an inner arm never shadows
                // an outer one it is used beside.
                applies_ctor_of(&arm.body.node, sum, codegen).then(|| {
                    (
                        sum,
                        generated_ident(&format!("tok{}", emit_ctx.reuse_tokens.len())),
                    )
                })
            }
            _ => None,
        };
        let arm_tokens: Vec<(crate::ir::TypeId, String)> = token
            .iter()
            .cloned()
            .chain(emit_ctx.reuse_tokens.iter().cloned())
            .collect();
        // Elements lent out of a vector whose root this arm moves: the arm
        // borrows nothing out of them, and owns a copy of one it reads.
        let moved_elements: Vec<&(LocalId, String, LocalId)> = emit_ctx
            .lent_elements
            .iter()
            .filter(|(_, _, root)| !reads_only_borrow(&arm.body.node, *root, emit_ctx))
            .collect();
        let subject_of_moved = projection_root_local(&m.subject.node)
            .is_some_and(|root| moved_elements.iter().any(|(slot, _, _)| *slot == root.slot));
        let owned_elements: Vec<&String> = moved_elements
            .iter()
            .filter(|(slot, _, _)| reads_local(&arm.body.node, *slot))
            .map(|(_, name, _)| name)
            .collect();
        let parts = match (path, emit_ctx.codegen) {
            _ if take || subject_of_moved => HashSet::new(),
            // `lends_wrapper` has checked that nothing moves what the
            // payload borrows from.
            (MatchPath::LentWrapper, Some(_)) => lent_payload(&arm.pattern, &arm.body),
            _ if !keeps_subject => HashSet::new(),
            (MatchPath::Generic { by_ref }, Some(codegen)) => lent_parts(
                &arm.pattern,
                &resolved.pattern,
                &arm.body,
                by_ref,
                codegen,
                emit_ctx,
            ),
            (MatchPath::List, Some(_)) if !takes_list_apart(m, emit_ctx) => {
                lent_head(&arm.pattern, &arm.body)
            }
            (MatchPath::LentTuple, Some(_)) => lent_tuple_parts(&arm.pattern, &arm.body),
            _ => HashSet::new(),
        };
        // The element payloads this arm lends while it hands their vector's
        // root on.
        let new_elements: Vec<(LocalId, String, LocalId)> = match (element_root, &arm.pattern) {
            (
                Some(root),
                MirPattern::Ctor {
                    bindings,
                    binding_names,
                    ..
                },
            ) if !reads_only_borrow(&arm.body.node, root, emit_ctx) => bindings
                .iter()
                .zip(binding_names)
                .filter(|(_, name)| parts.contains(*name))
                .map(|(slot, name)| (*slot, name.clone(), root))
                .collect(),
            _ => Vec::new(),
        };
        let mut binders = Vec::new();
        pattern_binder_names(&arm.pattern, &mut binders);
        let rebinds = match subject_param {
            Some(index) if !take => lent_rebinds(
                arm,
                path,
                &parts,
                takes_list_apart(m, emit_ctx),
                index,
                emit_ctx,
            ),
            _ => Vec::new(),
        };
        if let (Some((_, _, LentRebind::ListRest)), MirPattern::Cons { tail_name, .. }) =
            (rebinds.first(), &arm.pattern)
        {
            tails.insert(tail_name.clone());
        }
        let arm_body = if parts.is_empty()
            && owned_elements.is_empty()
            && new_elements.is_empty()
            && rebinds.is_empty()
            && token.is_none()
            && !binders.iter().any(|b| emit_ctx.is_borrowed_param(b))
        {
            render_arm(&arm.body, emit_ctx)?
        } else {
            let mut borrowed = emit_ctx.borrowed_params.clone();
            for binder in &binders {
                borrowed.remove(binder);
            }
            for name in &owned_elements {
                borrowed.remove(*name);
            }
            borrowed.extend(parts.iter().cloned());
            let elements: Vec<(LocalId, String, LocalId)> = emit_ctx
                .lent_elements
                .iter()
                .filter(|(_, name, _)| !owned_elements.contains(&name))
                .cloned()
                .chain(new_elements)
                .collect();
            let lent_rebinds: Vec<(LocalId, usize, LentRebind)> = emit_ctx
                .lent_rebinds
                .iter()
                .copied()
                .chain(rebinds)
                .collect();
            let mut arm_ctx = *emit_ctx;
            arm_ctx.borrowed_params = &borrowed;
            arm_ctx.lent_elements = &elements;
            arm_ctx.lent_rebinds = &lent_rebinds;
            arm_ctx.reuse_tokens = &arm_tokens;
            let body = render_arm(&arm.body, &arm_ctx)?;
            owned_elements.iter().fold(body, |body, name| {
                let name = aver_name_to_rust(name);
                format!("{{ let {name} = {name}.clone(); {body} }}")
            })
        };
        // A payload of a matched borrow that is not lent is a borrow too; the
        // arm owns its copy.
        let arm_body = match (path, &arm.pattern) {
            (
                MatchPath::LentWrapper,
                MirPattern::Ctor {
                    bindings,
                    binding_names,
                    ..
                },
            ) => bindings
                .iter()
                .zip(binding_names)
                .filter(|(slot, name)| {
                    !parts.contains(*name) && reads_local(&arm.body.node, **slot)
                })
                .map(|(_, name)| aver_name_to_rust(name))
                .fold(arm_body, |body, name| {
                    format!("{{ let {name} = {name}.clone(); {body} }}")
                }),
            _ => arm_body,
        };
        arm_bodies.push(arm_body);
        lent.push(parts);
        taken.push(take);
        tokens.push(token.map(|(_, name)| name));
    }

    let body_for_arm = |arm: &ResolvedMatchArm| -> String {
        // The dispatch/list emitters always hand back a reference to an
        // element of `arms` (they index `&arms[i]`), so identity match
        // by address recovers the arm's position → its pre-rendered MIR
        // body. Falls back to an empty body only if an emitter ever
        // passed a foreign reference (it doesn't), which the parity
        // gate would then reject as a mismatch.
        arms.iter()
            .position(|candidate| std::ptr::eq(candidate, arm))
            .map(|idx| arm_bodies[idx].clone())
            .unwrap_or_default()
    };

    // `match Vector.set(s.cells, i, x)` whose target may move out of `s`
    // (`field_moves::vector_set_match`): evaluate the index and the value,
    // check the index, and read the target only in the `Some` arm. The
    // `None` arm, which may read `s` whole, then still finds the field there,
    // and the `Some` arm hands `set_unchecked` the only reference.
    if let Some(set) = crate::ir::mir::field_moves::vector_set_match(m, emit_ctx.mir_builtins)
        .filter(|set| {
            super::ownership::projection_root_local(&set.target.node).is_some_and(|root| {
                super::ownership::projection_moves(&set.target.node, root, emit_ctx)
            })
        })
        .or_else(|| local_set_moves(m, emit_ctx))
    {
        let index = emit_mir_expr(set.index, emit_ctx)?;
        let value = mir_clone_arg(
            emit_mir_expr(set.value, emit_ctx)?,
            &set.value.node,
            emit_ctx,
        );
        let target = emit_mir_expr(set.target, emit_ctx)?;
        let moved = match local_of(&set.target.node) {
            // An owned local the `Some` arm does not read again.
            Some(_) => target.clone(),
            None => mir_clone_arg(target.clone(), &set.target.node, emit_ctx),
        };
        let updated = match set.updated {
            Some((_, name)) if name != "_" => aver_name_to_rust(name),
            _ => "_".to_string(),
        };
        let index_temp = generated_ident("idx");
        let value_temp = generated_ident("value");
        let some = &arm_bodies[set.some_arm];
        let none = &arm_bodies[set.none_arm];
        let usize_index = index_usize_of(set.index, &index, emit_ctx);
        return Some(format!(
            "{{ let {index_temp} = {usize_index}; let {value_temp} = {value}; match {index_temp}.filter(|{index_temp}| *{index_temp} < {target}.len()) {{ Some({index_temp}) => {{ let {updated} = {moved}.set_unchecked({index_temp}, {value_temp}); {some} }} None => {{ {none} }} }} }}"
        ));
    }

    // ── 1. Single-arm irrefutable → `let` destructuring. ──
    // Mirror of `emit_match`'s first branch.
    if arms.len() == 1 && resolved_pattern_is_irrefutable(&arms[0].pattern) {
        // Int unboxing boundary (defect esc_match): a `match (n - 1) { x -> … }`
        // binds the subject to `x`. When the analysis marked the bound slot
        // BOXED (because `x` later escapes — `[x, x]`) but the subject renders
        // bare `i64`, box it at the binding crossing with `from_i64`, so the
        // bound `x` is the `AverInt` its later uses expect. A bare bound slot
        // keeps the raw subject. (Only the `Bind` arm carries a slot; a
        // wildcard / destructuring pattern is unaffected.)
        // ETAP-2 SLICE 1: the bind-crossing boundary is now an EXPLICIT
        // `Box`/`Unbox` node the rewrite wrapped the subject in (it rewrites
        // the subject in the binding's representation context), so a value
        // it had to convert already carries the right representation. A
        // value the rewrite considers raw as it stands (an `Int` literal, a
        // bare local, arithmetic over them) gets no node, and only this
        // binding knows it is a raw `i64`: `match -1 { x -> … }` with a bare
        // `x` is `let x = -1i64;`, not `AverInt::from_i64(-1)` read as an
        // `i64`. Mirror of the `MirExpr::Let` arm's bare binding.
        let bare_binding = matches!(&m.arms[0].pattern,
            MirPattern::Bind(slot, _) if emit_ctx.bare.is_bare(*slot));
        let subj_code = if bare_binding {
            emit_bare_i64(&m.subject, emit_ctx).or_else(|| emit_mir_expr(&m.subject, emit_ctx))?
        } else {
            emit_mir_expr(&m.subject, emit_ctx)?
        };
        let codegen = emit_ctx.codegen?;
        let pat = emit_pattern(&arms[0].pattern, false, codegen);
        let body = arm_bodies[0].clone();
        // A wildcard binds nothing, but the subject is still evaluated:
        // `match say(x) _ -> …` is how a process performs something in
        // place before it goes on, and dropping the subject drops the
        // effect. `let _ =` runs the expression and moves nothing out of a
        // variable, so the subject goes in uncloned.
        if matches!(&arms[0].pattern, ResolvedPattern::Wildcard) {
            return Some(format!("{{ let _ = {subj_code}; {body} }}"));
        }
        // A borrowed tuple is taken apart through the borrow: its parts are
        // borrowed too (see `MatchPath::LentTuple`).
        if path == MatchPath::LentTuple && !lent[0].is_empty() {
            let mut names = Vec::new();
            pattern_binder_names(&m.arms[0].pattern, &mut names);
            let owned: String = names
                .iter()
                .filter(|name| !lent[0].contains(*name))
                .map(|name| format!("let {0} = {0}.clone(); ", aver_name_to_rust(name)))
                .collect();
            return Some(format!("{{ let {pat} = {subj_code}; {owned}{body} }}"));
        }
        // A raw `i64` is `Copy`: nothing to clone.
        let subj = if bare_binding {
            subj_code
        } else {
            mir_clone_arg(subj_code, &m.subject.node, emit_ctx)
        };
        return Some(match &arms[0].pattern {
            ResolvedPattern::Ident(name) => {
                let name = aver_name_to_rust(name);
                format!("{{ let {} = {}; {} }}", name, subj, body)
            }
            _ => format!("{{ let {} = {}; {} }}", pat, subj, body),
        });
    }

    // The shared dispatch/list/pattern emitters all need a real
    // `CodegenContext` (boxed-field lookup, module-prefix mangling).
    // The coverage walk runs without one — there the match only needs
    // to report "would emit", so we still translate + recurse but bail
    // before the ctx-dependent emit. (Production parity always has a
    // ctx; coverage only reads Some/None and matches will fall into the
    // None bucket on the coverage path, which is conservative + fine.)
    let codegen = emit_ctx.codegen?;

    // An `Int`-literal pattern (top-level or nested in a tuple) cannot be a
    // Rust `match` pattern — `AverInt` is not a literal — and neither can a
    // list element of a tuple arm (`([], n)`, `([head, ..tail], n)`): an
    // `AverList` is not a slice. Such matches lower to an if/else-if guard
    // chain (`try_emit_int_literal_match`), mirroring the dispatch-table
    // guard path. They must NOT take the borrow-by-reference path below: a
    // guard `&AverInt == AverInt` does not typecheck. So the subject is
    // always cloned by VALUE for these.
    let any_int_literal_pattern = arms
        .iter()
        .any(|arm| pattern_needs_guard_chain(&arm.pattern));

    let dispatch_plan = classify_match_dispatch_plan_resolved(&arms);

    // ── 2. Match on a reference to a subject that is borrowed, or that
    // would be cloned because it is read again later. ──
    // Never with an Int-literal subpattern. An arm that binds something
    // binds `&Inner` then, so only the generic `match` below takes it, and
    // clones just the fields an arm binds instead of the whole subject.
    let no_bindings = arms
        .iter()
        .all(|arm| crate::ir::vars::resolved_pattern_bindings(&arm.pattern).is_empty());
    let generic = !any_int_literal_pattern
        && !has_list_patterns(&arms)
        && !matches!(dispatch_plan.as_ref(), Some(MatchDispatchPlan::Table(_)));
    let lent_wrapper = path == MatchPath::LentWrapper;
    let borrowed_subject = ((no_bindings && !any_int_literal_pattern) || generic || lent_wrapper)
        && mir_expr_is_borrowed_param_read(&m.subject.node, emit_ctx);
    let kept_subject = generic
        && !has_string_literal_patterns(&arms)
        && owned_read_clones(&m.subject.node, emit_ctx);
    // A `match Map.get(m, k)` that reads the value in the map, or a
    // `match Vector.get(v, i)` that reads the element in the vector.
    let lent_get = (lent_wrapper || matches!(path, MatchPath::Generic { .. }))
        .then(|| lent_map_get(m, emit_ctx))
        .flatten();
    let lent_element = if lent_wrapper {
        lent_vector_get_in_wrapper(m, emit_ctx)
    } else if matches!(path, MatchPath::Generic { .. }) {
        lent_vector_get(m, emit_ctx)
    } else {
        None
    };
    let match_on_ref = borrowed_subject
        || kept_subject
        || lent_wrapper
        || lent_get.is_some()
        || lent_element.is_some();

    // Int unboxing: a bare-`i64` subject (a proven-bare counter) is `Copy`,
    // so it is read by value WITHOUT `.clone()` and the Int-literal guards
    // compare against raw `{N}i64` rather than `AverInt::from_i64(N)`.
    let subject_is_bare = any_int_literal_pattern && mir_expr_is_bare_i64(&m.subject, emit_ctx);
    // A string matched against literals with no arm that names the whole
    // subject: the match only compares it.
    let str_subject_read_only = has_string_literal_patterns(&arms)
        && !arms
            .iter()
            .any(|arm| matches!(arm.pattern, ResolvedPattern::Ident(_)));

    let subj = if let Some((map, key)) = lent_get {
        format!(
            "({}).get(&{})",
            emit_mir_expr(map, emit_ctx)?,
            emit_mir_expr(key, emit_ctx)?
        )
    } else if let Some((vector, index)) = lent_element {
        let index_expr = index;
        let index = emit_mir_expr(index_expr, emit_ctx)?;
        let vector = emit_mir_expr(vector, emit_ctx)?;
        let temp = generated_ident("i");
        let usize_index = index_usize_of(index_expr, &index, emit_ctx);
        format!(
            "{{ let {temp} = {usize_index}; {temp}.and_then(|{temp}| ({vector}).get({temp})) }}"
        )
    } else if subject_is_bare {
        // A bare i64 subject: emit the plain value (no clone — Copy).
        emit_bare_i64(&m.subject, emit_ctx).or_else(|| emit_mir_expr(&m.subject, emit_ctx))?
    } else if str_subject_read_only {
        // A string matched against literals only: its `&str`, read in
        // place, never a copy (of a borrowed `&AverStr` too). The table of
        // literals and the generic `match` compare it as it is.
        let deref = match borrowed_subject {
            true => "&**",
            false => "&*",
        };
        format!("{deref}{}", emit_mir_expr(&m.subject, emit_ctx)?)
    } else if borrowed_subject {
        emit_mir_expr(&m.subject, emit_ctx)?
    } else if kept_subject {
        format!("&{}", emit_mir_expr(&m.subject, emit_ctx)?)
    } else {
        mir_clone_arg(
            emit_mir_expr(&m.subject, emit_ctx)?,
            &m.subject.node,
            emit_ctx,
        )
    };
    // Rust keeps the temporaries of a scrutinee (`get(&cacheFor(&st), k)`)
    // alive through every arm, so a value one of them shares with what an arm
    // writes is copied by the write. A subject computed from such values is
    // bound by one `let` first, which drops them before any arm runs.
    let (subj, bound) =
        match !subject_is_bare && !match_on_ref && makes_temporaries(&m.subject.node) {
            true => {
                let name = generated_ident("subject");
                (name.clone(), Some(format!("let {name} = {subj};")))
            }
            false => (subj, None),
        };
    let bind = |code: String| match &bound {
        Some(bound) => format!("{{ {bound} {code} }}"),
        None => code,
    };

    // Bool match → if/else is unreachable here: the MIR optimizer
    // already rewrote two-arm bool matches into `IfThenElse`. If a
    // `Bool` plan somehow survived (hand-built MIR in a test), fall
    // back rather than re-implement `try_emit_bool_if_else` (which
    // needs the subject's `ResolvedExpr` form for the compare-invert
    // rewrite the MIR walker can't reproduce).
    if matches!(dispatch_plan.as_ref(), Some(MatchDispatchPlan::Bool(_))) {
        return None;
    }

    // ── 3. List match. ──
    if let Some(code) = emit_dropped_head_match(m, &arms, &lent, &arm_bodies, emit_ctx) {
        return Some(code);
    }
    if has_list_patterns(&arms) {
        let list_shape = match dispatch_plan.as_ref() {
            Some(MatchDispatchPlan::List(shape)) => Some(*shape),
            _ => None,
        };
        // A borrowed list is matched through its borrow: stepping needs no
        // copy of the list itself.
        let subject_lent = !any_int_literal_pattern
            && !subject_is_bare
            && mir_expr_is_borrowed_param_read(&m.subject.node, emit_ctx);
        let subj = if subject_lent && !borrowed_subject {
            emit_mir_expr(&m.subject, emit_ctx)?
        } else {
            subj
        };
        let heads: HashSet<String> = lent.iter().flatten().cloned().collect();
        return Some(bind(emit_list_match(
            subj,
            subject_lent,
            reuse.is_some(),
            &heads,
            &tails,
            &arms,
            list_shape,
            codegen,
            body_for_arm,
        )));
    }

    // ── 4. Dispatch table (literals / wrapper tags). ──
    if let Some(MatchDispatchPlan::Table(shape)) = dispatch_plan.as_ref() {
        return Some(bind(emit_dispatch_table_match(
            subj,
            &arms,
            shape,
            subject_is_bare,
            body_for_arm,
        )));
    }

    // ── 4b. Int-literal or tuple-with-list match → if/else-if guard chain. ──
    // Any match that reaches here with an Int-literal subpattern (a single
    // top-level Int literal that didn't form a ≥2-entry dispatch table, or a
    // tuple carrying Int literals) or a list element in a tuple arm can't be
    // a Rust `match` — `AverInt` is not a pattern literal and `AverList` is
    // not a slice. Lower it to guards instead. When such a pattern is
    // present the generic `match` path below is NOT a valid fallback (it
    // would emit `AverInt::from_i64(N)` or `[]` as a pattern), so the guard
    // emitter is REQUIRED to render; if it can't, return `None` (hard
    // diagnostic).
    if any_int_literal_pattern {
        return try_emit_int_literal_match(&subj, &arms, &arm_bodies, subject_is_bare, codegen)
            .map(bind);
    }

    // ── 5. Generic `match`. ──
    // Mirror of `emit_match`'s tail. `needs_as_str` is always `true`
    // in HIR (`subject_might_be_string` is a `true` stub), so the
    // string-literal-pattern case derefs the subject to `&str`.
    let needs_as_str = true;
    // A constructor of a thin sum is matched on the value's view (see
    // `representation::is_thin_sum`): the subject is bound to `__t` first
    // and each place the arms match such a constructor at reads
    // `.view()`, which borrows it.
    let shape = arms.iter().fold(ViewShape::Plain, |shape, arm| {
        shape.merge(ViewShape::of(&arm.pattern, codegen))
    });
    let viewed = !matches!(shape, ViewShape::Plain);
    let subject_temp = generated_ident("t");
    // A tuple with a viewed part is matched by reference throughout: its
    // other parts are borrowed beside the views, and what an arm binds is
    // cloned out.
    let by_ref = match_on_ref || matches!(shape, ViewShape::Tuple(_));
    debug_assert!(matches!(path, MatchPath::Generic { by_ref: b } if b == by_ref));
    // A match on a string against literals matches its `&str`. Where an
    // arm binds the whole subject by name, that name gets the string itself,
    // moved out of a `let` the subject is bound by first (or copied off a
    // borrowed subject), never the `&str` the literals are matched against.
    let string_match = !viewed && needs_as_str && has_string_literal_patterns(&arms);
    let names_subject = string_match && !str_subject_read_only;
    let string_temp = generated_ident("subject");
    let (subj, bound) = match (string_match, names_subject) {
        (true, true) => (
            string_temp.clone(),
            Some(match bound {
                Some(bound) => format!("{bound} let {string_temp} = {subj};"),
                None => format!("let {string_temp} = {subj};"),
            }),
        ),
        _ => (subj, bound),
    };
    let bind = |code: String| match &bound {
        Some(bound) => format!("{{ {bound} {code} }}"),
        None => code,
    };
    let match_expr = if viewed {
        shape.scrutinee(&subject_temp, by_ref)
    } else if str_subject_read_only {
        subj.clone()
    } else if names_subject && borrowed_subject {
        format!("&**{subj}")
    } else if string_match {
        format!("&*{}", subj)
    } else {
        subj.clone()
    };

    let mut arm_strs = Vec::with_capacity(arms.len());
    for (idx, arm) in arms.iter().enumerate() {
        // A name bound at a viewed place would bind the view: it matches `_`
        // and is bound to the value it stands for instead.
        let mut whole = Vec::new();
        let pattern = match (viewed, &arm.pattern) {
            (true, _) => shape.unbind(&arm.pattern, &subject_temp, by_ref, &mut whole),
            (false, ResolvedPattern::Ident(name)) if names_subject => {
                let name = aver_name_to_rust(name);
                whole.push(match borrowed_subject {
                    true => format!("let {name} = aver_rt::AverStr::clone({subj});"),
                    false => format!("let {name} = {subj};"),
                });
                ResolvedPattern::Wildcard
            }
            (false, _) => arm.pattern.clone(),
        };
        let (pat, guard) = emit_pattern_with_guard(&pattern, needs_as_str, codegen);
        let pat = match guard {
            Some(guard) => format!("{pat} if {guard}"),
            None => pat,
        };
        let body = arm_bodies[idx].clone();
        if taken[idx]
            && let Some((pat, rebindings)) = take_fields(
                &arm.pattern,
                &subject_temp,
                tokens[idx].as_deref(),
                delegate_call(m, &subject_temp).as_deref(),
                codegen,
            )
        {
            arm_strs.push(format!(
                "        {pat} => {{\n            {rebindings}\n            {body}\n        }}"
            ));
            continue;
        }
        let rebindings = emit_pattern_rebindings(&pattern, codegen, by_ref, &lent[idx]);
        let whole: String = whole
            .iter()
            .map(|line| format!("{line}\n            "))
            .collect();
        arm_strs.push(format!(
            "        {} => {{\n            {}{}{}\n        }}",
            pat, whole, rebindings, body
        ));
    }

    let matched = format!("match {} {{\n{}\n    }}", match_expr, arm_strs.join(",\n"));
    Some(bind(match viewed {
        true => format!("{{ let {subject_temp} = {subj}; {matched} }}"),
        false => matched,
    }))
}

/// How far a match that takes the fields out of its subject's node goes
/// (see [`takes_from_subject`]): a developer's switch for measuring, read
/// from the environment of the compiler once, never a language feature or
/// a setting of `aver.toml`.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Reuse {
    /// A match on an owned local at its last use takes the fields out of
    /// the node, and the node's memory is kept for the next constructor of
    /// the arm (`aver_rt::thin::Reuse`).
    Full,
    /// `AVER_NO_REUSE=1`: the fields are taken, the memory is given back.
    NoTokens,
    /// `AVER_NO_REUSE=all`: only the result of a call that builds every
    /// value it returns is taken apart, as before the tokens.
    Off,
}

/// The level `AVER_NO_REUSE` sets: unset for [`Reuse::Full`].
pub(super) fn reuse_level() -> Reuse {
    static LEVEL: std::sync::OnceLock<Reuse> = std::sync::OnceLock::new();
    *LEVEL.get_or_init(|| match std::env::var("AVER_NO_REUSE").as_deref() {
        Ok("all") => Reuse::Off,
        Ok(set) if !set.is_empty() && set != "0" => Reuse::NoTokens,
        _ => Reuse::Full,
    })
}

/// Whether the arms of a match may take the fields of a thin sum out of the
/// subject's node (see `representation::is_thin_sum`): the match holds the
/// node's only owner, because the subject is the result of a call of a
/// function that builds every value it returns (see [`fresh_returns`]), or
/// an owned local read for the last time. An arm then moves the fields it
/// binds out of the node (`try_take`), where matching on the view would
/// clone each of them and then free the node, and keeps the node's memory
/// for the next constructor of the sum it applies (see [`take_fields`]). A
/// value that may be shared, such as one read out of a map, keeps the view:
/// there `try_take` would find other owners and only add its check to the
/// clones. `try_take` still checks, so a shared node is only ever cloned
/// from, and a local that turns out shared at run time costs one more load.
fn takes_from_subject(
    m: &MirMatch,
    arms: &[ResolvedMatchArm],
    path: MatchPath,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    let Some(codegen) = ctx.codegen else {
        return false;
    };
    // The argument order may have bound a call's computed arguments first
    // (`let __arg = g(x); f(__arg)`): the value is still the call's.
    let mut subject = &m.subject.node;
    while let MirExpr::Let(binding) = subject {
        subject = &binding.node.body.node;
    }
    let fresh = match subject {
        MirExpr::Call(call) => match call.node.callee {
            MirCallee::Fn(callee) => fresh_returns(codegen).contains(&callee),
            _ => false,
        },
        MirExpr::Local(_) => {
            reuse_level() != Reuse::Off
                && local_of(&m.subject.node).is_some()
                && super::ownership::moves_when_owned(&m.subject.node, ctx)
        }
        _ => false,
    };
    // A sum some `lazy f(…)` returns gives its nodes to no one
    // (`try_take` hands the value back): its matches keep the view.
    fresh
        && path == (MatchPath::Generic { by_ref: false })
        && arms.iter().all(|arm| match &arm.pattern {
            ResolvedPattern::Ctor(ctor, _) => matches!(ctor, ResolvedCtor::User { type_id, .. }
                if super::representation::type_is_taken_apart(*type_id, codegen)),
            ResolvedPattern::Wildcard => true,
            _ => false,
        })
        && arms
            .iter()
            .any(|arm| matches!(&arm.pattern, ResolvedPattern::Ctor(..)))
}

/// The functions that build every value they return: each result is a
/// constructor applied where the function returns, the result of a call of
/// such a function, or a parameter handed back as it came that every call
/// passes such a value in (see [`fresh_params`]), through `let`, `match` and
/// `if`. Without the parameter, one pass-through arm (`true -> n`) made a
/// whole dispatch chain above it match on the view and clone every field; a
/// function whose callers may pass a shared value (`keep(n)` of a value
/// matched again later) still keeps the view. Worked out once per program,
/// as the greatest sets closed under these rules.
pub(super) fn fresh_returns(codegen: &CodegenContext) -> &HashSet<crate::ir::FnId> {
    codegen.rust_fresh_returns.get_or_init(|| {
        let Some(program) = codegen.mir_program.as_ref() else {
            return HashSet::new();
        };
        let sites = call_sites(program);
        let mut fresh: HashSet<crate::ir::FnId> = program.iter().map(|(id, _)| *id).collect();
        let mut params: HashSet<(crate::ir::FnId, usize)> = sites
            .iter()
            .filter_map(|(id, calls)| calls.as_ref().map(|calls| (id, calls)))
            .filter(|(_, calls)| !calls.is_empty())
            .flat_map(|(id, _)| {
                let arity = program.fn_by_id(*id).map_or(0, |f| f.params.len());
                (0..arity).map(move |i| (*id, i))
            })
            .collect();
        let lets: std::collections::HashMap<crate::ir::FnId, LetValues<'_>> = program
            .iter()
            .map(|(id, f)| (*id, let_values(&f.body.node)))
            .collect();
        let no_lets = LetValues::new();
        let fresh_locals = |id: crate::ir::FnId, params: &HashSet<(crate::ir::FnId, usize)>| {
            let params = program.fn_by_id(id).map_or_else(HashSet::new, |f| {
                f.params
                    .iter()
                    .enumerate()
                    .filter(|(i, _)| params.contains(&(id, *i)))
                    .map(|(_, p)| p.local)
                    .collect::<HashSet<LocalId>>()
            });
            (params, lets.get(&id).unwrap_or(&no_lets))
        };
        loop {
            let before = (fresh.len(), params.len());
            fresh = fresh
                .iter()
                .copied()
                .filter(|id| {
                    program.fn_by_id(*id).is_some_and(|f| {
                        let (locals, lets) = fresh_locals(*id, &params);
                        builds_result(&f.body.node, &fresh, &locals, lets)
                    })
                })
                .collect();
            params = params
                .iter()
                .copied()
                .filter(|(id, i)| {
                    let Some(Some(calls)) = sites.get(id) else {
                        return false;
                    };
                    calls.iter().all(|(caller, args)| {
                        let (locals, lets) = fresh_locals(*caller, &params);
                        args.get(*i)
                            .is_some_and(|arg| builds_result(&arg.node, &fresh, &locals, lets))
                    })
                })
                .collect();
            if (fresh.len(), params.len()) == before {
                return fresh;
            }
        }
    })
}

/// The value each `let` of a function body binds, by its local.
type LetValues<'p> = std::collections::HashMap<LocalId, &'p MirExpr>;

fn let_values(body: &MirExpr) -> LetValues<'_> {
    fn walk<'p>(expr: &'p MirExpr, out: &mut LetValues<'p>) {
        if let MirExpr::Let(binding) = expr {
            out.insert(binding.node.binding, &binding.node.value.node);
        }
        crate::ir::mir::expr::walk_children(expr, &mut |child| walk(child, out));
    }
    let mut out = LetValues::new();
    walk(body, &mut out);
    out
}

/// A function's calls: who calls it and with what. `None` for a function
/// also used as a value, whose calls cannot all be seen.
type CallSites<'p> = std::collections::HashMap<
    crate::ir::FnId,
    Option<Vec<(crate::ir::FnId, &'p [Spanned<MirExpr>])>>,
>;

/// The calls of every function of the program (see [`CallSites`]).
fn call_sites(program: &MirProgram) -> CallSites<'_> {
    fn walk<'p>(
        caller: crate::ir::FnId,
        expr: &'p MirExpr,
        sites: &mut CallSites<'p>,
        values: &mut Vec<&'p str>,
    ) {
        match expr {
            MirExpr::Call(call) => {
                if let MirCallee::Fn(id) = call.node.callee
                    && let Some(Some(calls)) = sites.get_mut(&id)
                {
                    calls.push((caller, call.node.args.as_slice()));
                }
            }
            MirExpr::TailCall(call) => {
                if let Some(Some(calls)) = sites.get_mut(&call.node.target) {
                    calls.push((caller, call.node.args.as_slice()));
                }
            }
            MirExpr::FnValue(name) => values.push(name),
            _ => {}
        }
        crate::ir::mir::expr::walk_children(expr, &mut |child| walk(caller, child, sites, values));
    }
    let mut sites: CallSites<'_> = program
        .iter()
        .map(|(id, _)| (*id, Some(Vec::new())))
        .collect();
    let mut values = Vec::new();
    for (id, f) in program.iter() {
        walk(*id, &f.body.node, &mut sites, &mut values);
    }
    for (id, f) in program.iter() {
        let suffix = format!(".{}", f.name);
        if values.iter().any(|v| *v == f.name || v.ends_with(&suffix)) {
            sites.insert(*id, None);
        }
    }
    sites
}

/// Whether `e` is a value built for its reader alone: a constructor, a
/// call of a function in `fresh`, or the last read of a fresh parameter
/// (`params`) or of a local a `let` bound to such a value.
fn builds_result(
    e: &MirExpr,
    fresh: &HashSet<crate::ir::FnId>,
    params: &HashSet<LocalId>,
    lets: &LetValues<'_>,
) -> bool {
    let built = |e: &MirExpr| builds_result(e, fresh, params, lets);
    match e {
        MirExpr::Construct(c) => matches!(c.node.ctor, MirCtor::User(_)),
        MirExpr::Call(call) => matches!(call.node.callee, MirCallee::Fn(id) if fresh.contains(&id)),
        MirExpr::TailCall(tc) => fresh.contains(&tc.node.target),
        MirExpr::Local(l) => {
            l.node.last_use
                && (params.contains(&l.node.slot)
                    || lets.get(&l.node.slot).is_some_and(|value| built(value)))
        }
        MirExpr::Let(l) => built(&l.node.body.node),
        MirExpr::Match(m) => m.node.arms.iter().all(|arm| built(&arm.body.node)),
        MirExpr::IfThenElse(ite) => {
            built(&ite.node.then_branch.node) && built(&ite.node.else_branch.node)
        }
        _ => false,
    }
}

/// Whether an arm binds fields of a constructor and reads every one of them
/// where an owned value is needed (see [`reads_only_borrow`]). An arm that
/// only reads some field would clone it when the node is shared, where the
/// view lends it.
fn owns_every_binding(pattern: &MirPattern, body: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> bool {
    let MirPattern::Ctor {
        bindings,
        binding_names,
        ..
    } = pattern
    else {
        return false;
    };
    let mut named = bindings
        .iter()
        .zip(binding_names)
        .filter(|(_, name)| name.as_str() != "_")
        .peekable();
    named.peek().is_some() && named.all(|(slot, _)| !reads_only_borrow(&body.node, *slot, ctx))
}

/// The pattern and the bindings of an arm that takes the fields it binds
/// out of the node of `subject` (see [`takes_from_subject`]): the view is
/// matched for the constructor only, and the fields come from `try_take`,
/// or are cloned out of the view when the node is shared.
///
/// With a `token`, the arm keeps the emptied node's memory under that name
/// (`try_take_reusing`, an `aver_rt::thin::Reuse`), or an empty token when
/// the node was shared, and the constructors of the sum it applies build
/// their nodes there (see [`MirEmitCtx::reuse_tokens`]). The token is a
/// local of the arm: it is dropped, freeing the memory if still held, when
/// the arm ends, and never passed on or stored.
fn take_fields(
    pattern: &ResolvedPattern,
    subject: &str,
    token: Option<&str>,
    delegate: Option<&str>,
    codegen: &CodegenContext,
) -> Option<(String, String)> {
    let ResolvedPattern::Ctor(ctor, binding_names) = pattern else {
        return None;
    };
    let (view, fields) = super::pattern::thin_ctor_paths(ctor, codegen)?;
    // Where the struct keeps each field (see `field_layout`).
    let positions = super::field_layout::of_ctor(ctor, codegen);
    let bound: Vec<(usize, String)> = binding_names
        .iter()
        .enumerate()
        .filter(|(_, name)| name.as_str() != "_")
        .map(|(idx, name)| {
            (
                super::field_layout::at(positions, idx),
                aver_name_to_rust(name),
            )
        })
        .collect();
    let part = generated_ident("f");
    let mut names: Vec<&str> = bound.iter().map(|(_, name)| name.as_str()).collect();
    let mut moved: Vec<String> = bound
        .iter()
        .map(|(idx, _)| format!("{part}.{idx}"))
        .collect();
    let mut cloned: Vec<String> = bound
        .iter()
        .map(|(idx, _)| format!("{part}.{idx}.clone()"))
        .collect();
    // A shared node: its fields are copied out of the view, or, in the
    // by-value version of a function with two versions, the whole call goes
    // to the lent version (see [`compute_dual_fns`]).
    let shared_branch = |cloned: &[String]| match delegate {
        Some(call) => format!("return {call}"),
        None => format!(
            "match {subject}.view() {{ {view}({part}) => ({},), _ => unreachable!() }}",
            cloned.join(", ")
        ),
    };
    let Some(token) = token else {
        return Some((
            format!("{view}(_)"),
            format!(
                "let ({},) = match {subject}.try_take::<{fields}>() {{ Ok({part}) => ({},), Err({subject}) => {} }};",
                names.join(", "),
                moved.join(", "),
                shared_branch(&cloned),
            ),
        ));
    };
    names.push(token);
    moved.push(token.to_string());
    cloned.push("aver_rt::thin::Reuse::empty()".to_string());
    Some((
        format!("{view}(_)"),
        format!(
            "let ({},) = match {subject}.try_take_reusing::<{fields}>() {{ Ok(({part}, {token})) => ({},), Err({subject}) => {} }};",
            names.join(", "),
            moved.join(", "),
            shared_branch(&cloned),
        ),
    ))
}

/// An `Int` literal as the `usize` a count or a capacity is: a negative one
/// is 0, which `aver_rt::clamp_list_count` and `to_usize().unwrap_or(0)`
/// both make of it. `None` for any other value, and for a literal past
/// `u32::MAX`, which a 32-bit `usize` would have to clamp.
fn literal_usize(expr: &Spanned<MirExpr>) -> Option<String> {
    let MirExpr::Literal(l) = &expr.node else {
        return None;
    };
    let crate::ast::Literal::Int(k) = l.node else {
        return None;
    };
    (k <= i64::from(u32::MAX)).then(|| format!("{}usize", k.max(0)))
}

/// A count of list elements as `aver_rt::clamp_list_count` makes it, read
/// off a literal while emitting rather than built as an `Int` and clamped
/// at each call. A count the facts hold as a raw `i64` is clamped as one
/// (`aver_rt::clamp_list_count_i64`), never boxed to be clamped.
fn emit_list_count(count: &Spanned<MirExpr>, emitted: String, ctx: &MirEmitCtx<'_>) -> String {
    if let Some(n) = literal_usize(count) {
        return n;
    }
    match mir_expr_is_bare_i64(count, ctx) {
        true => format!("aver_rt::clamp_list_count_i64({emitted})"),
        false => format!("aver_rt::clamp_list_count(&({emitted}))"),
    }
}

/// `match List.drop(xs, k)` with arms `[x, .._]` and `[]` (or `_`) reads
/// element `k` of `xs` in place, `match xs.get(k)`, instead of making the
/// rest of the list to read its head. A head the arm only reads stays a
/// borrow of `xs`, so no arm may hand `xs` on.
fn emit_dropped_head_match(
    m: &MirMatch,
    arms: &[ResolvedMatchArm],
    lent: &[HashSet<String>],
    arm_bodies: &[String],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let (name, args) = mir_builtin_call_parts(&m.subject.node, ctx)?;
    let ([list, count], [first, second]) = (args, arms) else {
        return None;
    };
    if name != "List.drop" {
        return None;
    }
    let cons = |arm: &ResolvedMatchArm| matches!(&arm.pattern, ResolvedPattern::Cons(_, tail) if tail == "_");
    let rest = |arm: &ResolvedMatchArm| {
        matches!(
            arm.pattern,
            ResolvedPattern::EmptyList | ResolvedPattern::Wildcard
        )
    };
    let keeps_list = projection_root_local(&list.node).is_none_or(|root| {
        m.arms
            .iter()
            .all(|arm| reads_only_borrow(&arm.body.node, root.slot, ctx))
    });
    if !keeps_list || !((cons(first) && rest(second)) || (rest(first) && cons(second))) {
        return None;
    }
    let int_list = type_is_int_list(list.ty());
    let rendered: Vec<String> = arms
        .iter()
        .enumerate()
        .map(|(idx, arm)| {
            let body = &arm_bodies[idx];
            match &arm.pattern {
                ResolvedPattern::Cons(head, _) if head == "_" => format!("Some(_) => {{ {body} }}"),
                ResolvedPattern::Cons(head, _) if int_list || lent[idx].contains(head) => {
                    format!("Some({}) => {{ {body} }}", aver_name_to_rust(head))
                }
                ResolvedPattern::Cons(head, _) => {
                    let head = aver_name_to_rust(head);
                    format!("Some({head}) => {{ let {head} = {head}.clone(); {body} }}")
                }
                ResolvedPattern::EmptyList => format!("None => {{ {body} }}"),
                _ => format!("_ => {{ {body} }}"),
            }
        })
        .collect();
    // A packed carrier's field is read in place rather than through the
    // `List<Int>` view it would otherwise be made into for the read.
    let list_rendered = emit_mir_expr(list, ctx)?;
    let (receiver, get) = match list_rendered.strip_suffix(".to_int_list()") {
        Some(carrier) => (carrier.to_string(), "get_int"),
        None => (format!("({list_rendered})"), "get"),
    };
    Some(format!(
        "match {receiver}.{get}({}) {{ {} }}",
        emit_list_count(count, emit_mir_expr(count, ctx)?, ctx),
        rendered.join(", ")
    ))
}

/// The packed carrier a rendered `List<Int>` view of a field is made from
/// (`(r.values).to_int_list()`), so a built-in that only reads the list can
/// read the carrier where it lies.
fn packed_field_read(rendered: &str) -> Option<&str> {
    let mut text = rendered.trim();
    while let Some(inner) = text.strip_prefix('(').and_then(|t| t.strip_suffix(')')) {
        // Only parentheses that wrap the whole text.
        let mut depth = 0i32;
        let balanced = inner.chars().all(|c| {
            depth += match c {
                '(' => 1,
                ')' => -1,
                _ => 0,
            };
            depth >= 0
        });
        if !balanced || depth != 0 {
            break;
        }
        text = inner.trim();
    }
    text.strip_suffix(".to_int_list()")
}

/// The index `expr` (rendered as `rendered`) as an `Option<usize>`: a raw
/// word is converted itself, any other through `to_usize`.
fn index_usize_of(expr: &Spanned<MirExpr>, rendered: &str, ctx: &MirEmitCtx<'_>) -> String {
    match boxed_word(rendered) {
        Some(word) => format!("usize::try_from({word}).ok()"),
        None if mir_expr_is_bare_i64(expr, ctx) && !rendered.contains("AverInt") => {
            format!("usize::try_from({rendered}).ok()")
        }
        None => format!("({rendered}).to_usize()"),
    }
}

/// The machine word `rendered` boxes, when it is wholly
/// `aver_rt::AverInt::from_i64(word)`.
fn boxed_word(rendered: &str) -> Option<&str> {
    rendered
        .trim()
        .strip_prefix("aver_rt::AverInt::from_i64(")
        .and_then(|rest| rest.strip_suffix(')'))
        .filter(|inner| {
            let mut depth = 0i32;
            inner.chars().all(|c| {
                depth += match c {
                    '(' => 1,
                    ')' => -1,
                    _ => 0,
                };
                depth >= 0
            }) && depth == 0
        })
}

/// Whether evaluating a match subject leaves temporaries behind: a call (or
/// `?` over one) with an argument that is computed rather than read.
fn makes_temporaries(subject: &MirExpr) -> bool {
    let read = |expr: &MirExpr| match expr {
        MirExpr::Literal(_) | MirExpr::FnValue(_) => true,
        MirExpr::Box(inner) | MirExpr::Unbox(inner) => {
            super::ownership::projection_root_local(&inner.node).is_some()
        }
        _ => super::ownership::projection_root_local(expr).is_some(),
    };
    match subject {
        MirExpr::Try(inner) => makes_temporaries(&inner.node),
        _ => {
            let mut computed = false;
            crate::ir::mir::expr::walk_children(subject, &mut |child| computed |= !read(child));
            computed
        }
    }
}

/// `match Vector.set(v, i, x)` on an owned local `v` the `Some` arm does not
/// read again: `v` moves into the set, and the `None` arm, taken when the
/// index is out of range and nothing changed, still finds it.
fn local_set_moves<'a>(
    m: &'a MirMatch,
    ctx: &MirEmitCtx<'_>,
) -> Option<crate::ir::mir::field_moves::VectorSetMatch<'a>> {
    let set = crate::ir::mir::field_moves::local_vector_set_match(m, ctx.mir_builtins)?;
    let local = local_of(&set.target.node)?;
    (super::ownership::root_is_owned(local, ctx) && set_moves_local(m, &set, local.slot))
        .then_some(set)
}

/// Whether a matched `Vector.set` on the local in `slot` is where the local
/// ends: the `Some` arm does not read it, and either the target is its last
/// read or the `None` arm holds its last read.
fn set_moves_local(
    m: &MirMatch,
    set: &crate::ir::mir::field_moves::VectorSetMatch<'_>,
    slot: LocalId,
) -> bool {
    local_of(&set.target.node).is_some_and(|local| {
        local.slot == slot
            && !reads_local(&m.arms[set.some_arm].body.node, slot)
            && (local.last_use || has_last_use(&m.arms[set.none_arm].body.node, slot))
    })
}

/// Whether `expr` reads the local in `slot`.
fn reads_local(expr: &MirExpr, slot: LocalId) -> bool {
    if local_of(expr).is_some_and(|local| local.slot == slot) {
        return true;
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || reads_local(child, slot);
    });
    found
}

/// Whether `expr` holds the last read of the local in `slot`.
fn has_last_use(expr: &MirExpr, slot: LocalId) -> bool {
    if let Some(local) = local_of(expr) {
        return local.slot == slot && local.last_use;
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || has_last_use(child, slot);
    });
    found
}

/// Which way [`emit_mir_match_with`] renders a match, as far as the arms'
/// bindings go. Mirrors that function's choice of path.
#[derive(Clone, Copy, PartialEq, Eq)]
enum MatchPath {
    /// A list match: `[]` and `[head, ..tail]` arms.
    List,
    /// A generic Rust `match`, on a reference to the subject when `by_ref`.
    Generic { by_ref: bool },
    /// One tuple pattern of plain names over a borrowed tuple whose parts
    /// all take a borrow: `let (k, v) = pair;` binds borrows of the parts.
    LentTuple,
    /// `Option` / `Result` arms over a borrow, a borrowed param or a value
    /// in a map (`Map.get(m, k)`): each payload is a borrow too.
    LentWrapper,
    /// Any other shape.
    Other,
}

fn match_path(m: &MirMatch, arms: &[ResolvedMatchArm], emit_ctx: &MirEmitCtx<'_>) -> MatchPath {
    let Some(codegen) = emit_ctx.codegen else {
        return MatchPath::Other;
    };
    let vector_set = crate::ir::mir::field_moves::vector_set_match(m, emit_ctx.mir_builtins)
        .is_some_and(|set| {
            super::ownership::projection_root_local(&set.target.node).is_some_and(|root| {
                super::ownership::projection_moves(&set.target.node, root, emit_ctx)
            })
        })
        || local_set_moves(m, emit_ctx).is_some();
    let single = arms.len() == 1 && resolved_pattern_is_irrefutable(&arms[0].pattern);
    let any_int_literal_pattern = arms
        .iter()
        .any(|arm| pattern_needs_guard_chain(&arm.pattern));
    let dispatch_plan = classify_match_dispatch_plan_resolved(arms);
    if !vector_set && single && lends_tuple(m, emit_ctx) {
        return MatchPath::LentTuple;
    }
    if vector_set || single || matches!(dispatch_plan.as_ref(), Some(MatchDispatchPlan::Bool(_))) {
        return MatchPath::Other;
    }
    if has_list_patterns(arms) {
        return MatchPath::List;
    }
    if let Some(MatchDispatchPlan::Table(shape)) = dispatch_plan.as_ref()
        && !any_int_literal_pattern
        && lends_wrapper(m, shape, emit_ctx)
    {
        return MatchPath::LentWrapper;
    }
    if any_int_literal_pattern
        || matches!(dispatch_plan.as_ref(), Some(MatchDispatchPlan::Table(_)))
    {
        return MatchPath::Other;
    }
    let match_on_ref = mir_expr_is_borrowed_param_read(&m.subject.node, emit_ctx)
        || (!has_string_literal_patterns(arms) && owned_read_clones(&m.subject.node, emit_ctx))
        || lent_map_get(m, emit_ctx).is_some()
        || lent_vector_get(m, emit_ctx).is_some();
    let shape = arms.iter().fold(ViewShape::Plain, |shape, arm| {
        shape.merge(ViewShape::of(&arm.pattern, codegen))
    });
    MatchPath::Generic {
        by_ref: match_on_ref || matches!(shape, ViewShape::Tuple(_)),
    }
}

/// Whether a single tuple arm of plain names over a borrowed subject can bind
/// borrows of the parts: every part it reads takes a borrow (a record, a
/// sum, a collection, an `Option`, a `Result` or a tuple).
fn lends_tuple(m: &MirMatch, ctx: &MirEmitCtx<'_>) -> bool {
    let [arm] = m.arms.as_slice() else {
        return false;
    };
    let MirPattern::Tuple(items) = &arm.pattern else {
        return false;
    };
    mir_expr_is_borrowed_param_read(&m.subject.node, ctx)
        && items.iter().all(|item| match item {
            MirPattern::Wildcard => true,
            MirPattern::Bind(slot, _) => match read_type(&arm.body.node, *slot) {
                Some(ty) => should_borrow_param(ty),
                None => true,
            },
            _ => false,
        })
}

/// Whether a match of only `Option` / `Result` tags (`Some(x)`, `None`, `_`)
/// can look at its subject through a borrow: the subject is a borrowed
/// param, or a `Map.get` whose map is a place no arm hands on, read with a
/// key that is a place or a literal (so the match keeps no temporary).
fn lends_wrapper(
    m: &MirMatch,
    shape: &crate::ir::DispatchTableShape,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    let tags = shape.entries.iter().all(|entry| {
        matches!(
            entry.pattern,
            crate::ir::SemanticDispatchPattern::WrapperTag(_)
                | crate::ir::SemanticDispatchPattern::NoneValue
        )
    });
    tags && shape
        .default_arm
        .as_ref()
        .is_none_or(|arm| arm.binding_name.is_none())
        && (mir_expr_is_borrowed_param_read(&m.subject.node, ctx)
            || lent_map_get(m, ctx).is_some()
            || lent_vector_get_in_wrapper(m, ctx).is_some())
}

/// The map and key of a `match Map.get(m, k)` that can borrow the value in
/// the map (see [`lends_wrapper`]).
fn lent_map_get<'a>(
    m: &'a MirMatch,
    ctx: &MirEmitCtx<'_>,
) -> Option<(&'a Spanned<MirExpr>, &'a Spanned<MirExpr>)> {
    let (name, [map, key]) = mir_builtin_call_parts(&m.subject.node, ctx)? else {
        return None;
    };
    let root = projection_root_local(&map.node)?;
    let key_kept =
        matches!(key.node, MirExpr::Literal(_)) || projection_root_local(&key.node).is_some();
    (name == "Map.get"
        && key_kept
        && m.arms
            .iter()
            .all(|arm| reads_only_borrow(&arm.body.node, root.slot, ctx)))
    .then_some((map, key))
}

/// The vector and index of a `match Vector.get(v, i)` that can borrow the
/// element in the vector (see [`lends_wrapper`]): `v` is a place no arm
/// hands on. The index is computed before the match, so the match keeps no
/// temporary of it.
fn lent_vector_get<'a>(
    m: &'a MirMatch,
    ctx: &MirEmitCtx<'_>,
) -> Option<(&'a Spanned<MirExpr>, &'a Spanned<MirExpr>)> {
    let (name, [vector, index]) = mir_builtin_call_parts(&m.subject.node, ctx)? else {
        return None;
    };
    let root = projection_root_local(&vector.node)?;
    (name == "Vector.get"
        && m.arms
            .iter()
            .all(|arm| reads_only_borrow(&arm.body.node, root.slot, ctx)))
    .then_some((vector, index))
}

/// [`lent_vector_get`] for a match of only `Option` tags, which may also
/// borrow the element when an arm hands the vector on (an interpreter loop
/// passes the frame that holds its code to the next round): every arm that
/// does either binds no element it reads, or matches the element as its whole
/// body, `Option.Some(i) -> match i ...`. The fields such an inner arm binds
/// are copied out before its body runs, and an inner arm that moves the root
/// and reads `i` again clones `i` first (see [`MirEmitCtx::lent_elements`]),
/// so no borrow of the vector outlives the move.
fn lent_vector_get_in_wrapper<'a>(
    m: &'a MirMatch,
    ctx: &MirEmitCtx<'_>,
) -> Option<(&'a Spanned<MirExpr>, &'a Spanned<MirExpr>)> {
    if let Some(found) = lent_vector_get(m, ctx) {
        return Some(found);
    }
    let (name, [vector, index]) = mir_builtin_call_parts(&m.subject.node, ctx)? else {
        return None;
    };
    let root = projection_root_local(&vector.node)?;
    (name == "Vector.get"
        && m.arms.iter().all(|arm| {
            reads_only_borrow(&arm.body.node, root.slot, ctx)
                || element_matched_whole(&arm.pattern, &arm.body.node)
        }))
    .then_some((vector, index))
}

/// Whether a wrapper arm reads the payload it binds only as the subject of
/// the match that is its whole body (or binds none it reads).
fn element_matched_whole(pattern: &MirPattern, body: &MirExpr) -> bool {
    match pattern {
        MirPattern::Wildcard => true,
        MirPattern::Ctor { bindings, .. } => bindings.iter().all(|slot| {
            !reads_local(body, *slot)
                || matches!(body, MirExpr::Match(inner)
                    if local_of(&inner.node.subject.node).is_some_and(|l| l.slot == *slot))
        }),
        _ => false,
    }
}

/// The payload of a wrapper arm, lent when it has a type a borrow serves.
fn lent_payload(pattern: &MirPattern, body: &Spanned<MirExpr>) -> HashSet<String> {
    match pattern {
        MirPattern::Ctor {
            bindings,
            binding_names,
            ..
        } => bindings
            .iter()
            .zip(binding_names)
            .filter(|(slot, name)| {
                name.as_str() != "_"
                    && read_type(&body.node, **slot).is_some_and(should_borrow_param)
            })
            .map(|(_, name)| name.clone())
            .collect(),
        _ => HashSet::new(),
    }
}

/// The parts of a borrowed tuple a single arm binds, all of which it reads
/// through the borrow; a read that needs one owned copies it there.
fn lent_tuple_parts(pattern: &MirPattern, body: &Spanned<MirExpr>) -> HashSet<String> {
    let MirPattern::Tuple(items) = pattern else {
        return HashSet::new();
    };
    items
        .iter()
        .filter_map(|item| match item {
            MirPattern::Bind(slot, name)
                if read_type(&body.node, *slot).is_none_or(should_borrow_param) =>
            {
                Some(name.clone())
            }
            _ => None,
        })
        .collect()
}

/// Whether a list match takes its subject apart: a list read nowhere after
/// the match, matched by `[]` and `[h, ..t]` with both parts named, goes
/// through `aver_list_match!`, which moves the head and the rest out of a
/// node it alone holds. A list that lives on lends its head instead (see
/// [`lent_head`]).
fn takes_list_apart(m: &MirMatch, ctx: &MirEmitCtx<'_>) -> bool {
    list_match_takes_apart(m)
        && !mir_expr_is_borrowed_param_read(&m.subject.node, ctx)
        && !owned_read_clones(&m.subject.node, ctx)
}

/// The one `List.prepend` (by the address of its arguments) that the cons
/// arm of a list match builds in the node the match takes apart
/// (`aver_list_match_reuse!`): the match takes its list apart (see
/// [`takes_list_apart`]), the list is not an `Int` list, and the arm calls
/// `List.prepend` exactly once, outside `(a, b)!`, onto a list of the same
/// type. A node the list does not hold alone leaves the slot empty and the
/// call allocates as before.
fn list_reuse_target(m: &MirMatch, path: MatchPath, ctx: &MirEmitCtx<'_>) -> Option<usize> {
    fn prepends<'e>(
        expr: &'e MirExpr,
        ctx: &MirEmitCtx<'_>,
        out: &mut Vec<&'e [Spanned<MirExpr>]>,
    ) {
        if let Some(("List.prepend", args)) = mir_builtin_call_parts(expr, ctx) {
            out.push(args);
        }
        let before = out.len();
        crate::ir::mir::expr::walk_children(expr, &mut |child| prepends(child, ctx, out));
        // A branch of `(a, b)!` runs on another thread.
        if matches!(expr, MirExpr::IndependentProduct(_)) && out.len() > before {
            out.push(&[]);
        }
    }
    if path != MatchPath::List
        || ctx.codegen.is_none()
        || type_is_int_list(m.subject.ty())
        || !takes_list_apart(m, ctx)
    {
        return None;
    }
    let cons = m
        .arms
        .iter()
        .find(|arm| matches!(arm.pattern, MirPattern::Cons { .. }))?;
    let mut found = Vec::new();
    prepends(&cons.body.node, ctx, &mut found);
    match found.as_slice() {
        [args] if args.len() == 2 && args[1].ty().is_some() && args[1].ty() == m.subject.ty() => {
            Some(args.as_ptr() as usize)
        }
        _ => None,
    }
}

/// Whether a list match has the shape `aver_list_match!` takes: `[]` and
/// `[h, ..t]` with both parts named.
fn list_match_takes_apart(m: &MirMatch) -> bool {
    let named = |name: &str| !name.is_empty() && name != "_";
    match m.arms.as_slice() {
        [first, second] => match (&first.pattern, &second.pattern) {
            (
                MirPattern::EmptyList,
                MirPattern::Cons {
                    head_name,
                    tail_name,
                    ..
                },
            )
            | (
                MirPattern::Cons {
                    head_name,
                    tail_name,
                    ..
                },
                MirPattern::EmptyList,
            ) => named(head_name) && named(tail_name),
            _ => false,
        },
        _ => false,
    }
}

/// The head a list arm binds, which it borrows from the list instead of
/// cloning it out: a read that needs the value owned clones it there, as it
/// does a borrowed param, so a branch that only reads the head copies
/// nothing and one that hands it on copies what it hands on, once.
fn lent_head(pattern: &MirPattern, body: &Spanned<MirExpr>) -> HashSet<String> {
    match pattern {
        MirPattern::Cons {
            head, head_name, ..
        } if !head_name.is_empty()
            && head_name != "_"
            && read_type(&body.node, *head).is_some_and(should_borrow_param) =>
        {
            HashSet::from([head_name.clone()])
        }
        _ => HashSet::new(),
    }
}

/// The parts of a constructor an arm binds and only reads, which the arm
/// borrows instead of cloning out of the subject: every read of the part
/// passes it where a borrow will do (see [`reads_only_borrow`]), and for a
/// `String` every read is in place (see [`string_binding_read_in_place`]).
/// Only a part that would otherwise be cloned qualifies: a field held in a
/// shared or thin node (`let b = &fields.1;`), or any field when the match
/// is on a reference (`b` is already `&T`), the payload of `Some(b)` among
/// them.
fn lent_parts(
    pattern: &MirPattern,
    resolved: &ResolvedPattern,
    body: &Spanned<MirExpr>,
    by_ref: bool,
    codegen: &CodegenContext,
    ctx: &MirEmitCtx<'_>,
) -> HashSet<String> {
    let mut out = HashSet::new();
    match (pattern, resolved) {
        (MirPattern::Tuple(items), ResolvedPattern::Tuple(resolved_items)) => {
            for (item, resolved_item) in items.iter().zip(resolved_items) {
                out.extend(lent_parts(item, resolved_item, body, by_ref, codegen, ctx));
            }
        }
        (
            MirPattern::Ctor {
                bindings,
                binding_names,
                ..
            },
            ResolvedPattern::Ctor(ctor, names),
        ) => {
            let held = super::pattern::thin_fields_binder(ctor, names, codegen).is_some();
            if !held && !by_ref {
                return out;
            }
            for (slot, name) in bindings.iter().zip(binding_names) {
                if name.is_empty() || name == "_" {
                    continue;
                }
                match read_type(&body.node, *slot) {
                    Some(ty) if should_borrow_param(ty) => {
                        out.insert(name.clone());
                    }
                    // A string the arm only compares or reads in place.
                    Some(Type::Str) if string_binding_read_in_place(&body.node, *slot, ctx) => {
                        out.insert(name.clone());
                    }
                    _ => {}
                }
            }
        }
        _ => {}
    }
    out
}

/// The lent self-loop param `subject` reads, by position (see
/// [`MirEmitCtx::lent_rebinds`]): a borrowed param the loop rebinds through
/// a slot of its own, read as `&T` (a lent `Option` is read as
/// `Option<&T>`, which binds no borrow of the param's type).
fn lent_subject_param(subject: &MirExpr, ctx: &MirEmitCtx<'_>) -> Option<usize> {
    let local = local_of(subject)?;
    if !ctx.is_borrowed_param(&local.name) || ctx.lent_options.contains(&local.name) {
        return None;
    }
    ctx.self_loop?
        .held
        .iter()
        .find(|(name, _)| *name == local.name)
        .map(|(_, index)| *index)
}

/// What `arm`, over the lent self-loop param at `index`, binds out of it that
/// the param may take as its next value by borrow (see [`LentRebind`]): a
/// part the arm already borrows (`parts`) from a match on the reference, or
/// the rest of a list the match reads through its borrow, when the arm
/// reads the rest only to rebind the param to it.
fn lent_rebinds(
    arm: &crate::ir::mir::MirMatchArm,
    path: MatchPath,
    parts: &HashSet<String>,
    takes_list_apart: bool,
    index: usize,
    ctx: &MirEmitCtx<'_>,
) -> Vec<(LocalId, usize, LentRebind)> {
    let Some(self_loop) = ctx.self_loop else {
        return Vec::new();
    };
    match (path, &arm.pattern) {
        (
            MatchPath::List,
            MirPattern::Cons {
                tail, tail_name, ..
            },
        ) if !takes_list_apart
            && !tail_name.is_empty()
            && tail_name != "_"
            && reads_local(&arm.body.node, *tail)
            && rebinds_only(&arm.body.node, *tail, self_loop.fn_id, index) =>
        {
            vec![(*tail, index, LentRebind::ListRest)]
        }
        (MatchPath::Generic { by_ref: true }, pattern) => {
            let mut bound = Vec::new();
            pattern_binder_slots(pattern, &mut bound);
            bound
                .into_iter()
                .filter(|(_, name)| parts.contains(name))
                .map(|(slot, _)| (slot, index, LentRebind::Part))
                .collect()
        }
        _ => Vec::new(),
    }
}

/// Whether every read of the local in `slot` within `expr`, an arm body in
/// the tail position of the self-loop `fn_id`, is the argument at `index` of
/// a tail call to the loop, so the loop rebinds its param there to it and
/// reads it nowhere else. Only the shapes the loop emits as a rebind count
/// (a tail call under matches and conditionals); a read anywhere else, a
/// `let` chain included, is a read of the value.
pub(super) fn rebinds_only(
    expr: &MirExpr,
    slot: LocalId,
    fn_id: crate::ir::FnId,
    index: usize,
) -> bool {
    let is_slot = |e: &MirExpr| matches!(e, MirExpr::Local(local) if local.node.slot == slot);
    match expr {
        MirExpr::TailCall(tc) if tc.node.target == fn_id => tc
            .node
            .args
            .iter()
            .enumerate()
            .all(|(i, arg)| (i == index && is_slot(&arg.node)) || !reads_local(&arg.node, slot)),
        MirExpr::Match(m) => {
            !reads_local(&m.node.subject.node, slot)
                && m.node
                    .arms
                    .iter()
                    .all(|arm| rebinds_only(&arm.body.node, slot, fn_id, index))
        }
        MirExpr::IfThenElse(ite) => {
            !reads_local(&ite.node.cond.node, slot)
                && rebinds_only(&ite.node.then_branch.node, slot, fn_id, index)
                && rebinds_only(&ite.node.else_branch.node, slot, fn_id, index)
        }
        _ => !reads_local(expr, slot),
    }
}

/// The locals `pattern` binds, with their source names.
pub(super) fn pattern_binder_slots(pattern: &MirPattern, out: &mut Vec<(LocalId, String)>) {
    match pattern {
        MirPattern::Bind(slot, name) => out.push((*slot, name.clone())),
        MirPattern::Cons {
            head,
            head_name,
            tail,
            tail_name,
        } => out.extend([(*head, head_name.clone()), (*tail, tail_name.clone())]),
        MirPattern::Tuple(items) => items
            .iter()
            .for_each(|item| pattern_binder_slots(item, out)),
        MirPattern::Ctor {
            bindings,
            binding_names,
            ..
        } => out.extend(bindings.iter().copied().zip(binding_names.iter().cloned())),
        MirPattern::Wildcard | MirPattern::Literal(_) | MirPattern::EmptyList => {}
    }
}

/// The source names `pattern` binds.
fn pattern_binder_names(pattern: &MirPattern, out: &mut Vec<String>) {
    match pattern {
        MirPattern::Bind(_, name) => out.push(name.clone()),
        MirPattern::Cons {
            head_name,
            tail_name,
            ..
        } => out.extend([head_name.clone(), tail_name.clone()]),
        MirPattern::Tuple(items) => items
            .iter()
            .for_each(|item| pattern_binder_names(item, out)),
        MirPattern::Ctor { binding_names, .. } => out.extend(binding_names.iter().cloned()),
        MirPattern::Wildcard | MirPattern::Literal(_) | MirPattern::EmptyList => {}
    }
}

/// The type of the local in `slot`, read off its first read in `expr`.
fn read_type(expr: &MirExpr, slot: LocalId) -> Option<&Type> {
    if let MirExpr::Local(local) = expr
        && local.node.slot == slot
    {
        return local.ty();
    }
    let mut found = None;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        if found.is_none() {
            found = read_type(child, slot);
        }
    });
    found
}

/// Whether every read of the local in `slot` within `expr` only needs a
/// borrow of it: an argument a user function borrows, an operand of `==` or
/// `!=`, the base of a field read that does not move the field, or the
/// subject of a match. Any other read owns the value.
fn reads_only_borrow(expr: &MirExpr, slot: LocalId, ctx: &MirEmitCtx<'_>) -> bool {
    let mask = |id: crate::ir::FnId| {
        ctx.codegen
            .and_then(|cg| {
                cg.resolved_program
                    .fn_by_id(id)
                    .map(|fd| super::expr::param_borrow_mask(id, fd, cg))
            })
            .unwrap_or_default()
    };
    reads_only_borrow_by(
        expr,
        slot,
        &BorrowFacts {
            mask: &mask,
            movable: ctx.movable_projections,
            builtins: ctx.mir_builtins,
            codegen: ctx.codegen,
        },
    )
}

/// What [`reads_only_borrow_by`] asks of its caller: which params of a
/// function its Rust signature borrows, the field reads that move their
/// field, the built-in names, and the codegen context that knows which
/// sums are thin (`None` on the coverage walk).
struct BorrowFacts<'a> {
    mask: &'a dyn Fn(crate::ir::FnId) -> Vec<bool>,
    movable: &'a HashSet<usize>,
    builtins: &'a [String],
    codegen: Option<&'a CodegenContext>,
}

/// Whether the arms of `m` take the fields out of the node of a thin sum
/// when the subject is theirs (see [`takes_from_subject`]): every arm
/// matches a constructor of the sum or `_`, and some arm reads every field
/// it binds where an owned value is needed (see [`owns_every_binding`]);
/// with `rebuilds`, that arm also applies a constructor of the sum, so the
/// node's memory has a taker.
fn thin_match_takes(m: &MirMatch, facts: &BorrowFacts<'_>, rebuilds: bool) -> bool {
    let Some(codegen) = facts.codegen else {
        return false;
    };
    let sum_of = |ctor: &MirCtor| match ctor {
        MirCtor::User(id) => Some(codegen.symbol_table.ctor_entry(*id).owning_type),
        MirCtor::Builtin(_) => None,
    };
    let shape = m.arms.iter().all(|arm| match &arm.pattern {
        MirPattern::Ctor { ctor, .. } => {
            sum_of(ctor).is_some_and(|id| super::representation::type_is_taken_apart(id, codegen))
        }
        MirPattern::Wildcard => true,
        _ => false,
    }) && m
        .arms
        .iter()
        .any(|arm| matches!(arm.pattern, MirPattern::Ctor { .. }));
    shape
        && m.arms.iter().any(|arm| {
            let MirPattern::Ctor {
                ctor,
                bindings,
                binding_names,
            } = &arm.pattern
            else {
                return false;
            };
            let mut named = bindings
                .iter()
                .zip(binding_names)
                .filter(|(_, name)| name.as_str() != "_")
                .peekable();
            named.peek().is_some()
                && (!rebuilds
                    || sum_of(ctor).is_some_and(|id| applies_ctor_of(&arm.body.node, id, codegen)))
                && named.all(|(slot, _)| !reads_only_borrow_by(&arm.body.node, *slot, facts))
        })
}

/// Whether `expr` applies a constructor with fields of the sum `sum`, one
/// that builds a node, anywhere in it.
fn applies_ctor_of(expr: &MirExpr, sum: crate::ir::TypeId, codegen: &CodegenContext) -> bool {
    if let MirExpr::Construct(c) = expr
        && let MirCtor::User(id) = c.node.ctor
        && !c.node.args.is_empty()
        && codegen.symbol_table.ctor_entry(id).owning_type == sum
    {
        return true;
    }
    let mut found = false;
    crate::ir::mir::expr::walk_children(expr, &mut |child| {
        found = found || applies_ctor_of(child, sum, codegen);
    });
    found
}

/// [`reads_only_borrow`] with the facts given, so that the by-value param
/// fixpoint (see [`consumes_local`]) asks it with the facts so far.
fn reads_only_borrow_by(expr: &MirExpr, slot: LocalId, facts: &BorrowFacts<'_>) -> bool {
    let is_slot = |e: &MirExpr| matches!(e, MirExpr::Local(local) if local.node.slot == slot);
    match expr {
        MirExpr::Local(local) => local.node.slot != slot,
        MirExpr::Call(call) => {
            let mask = match &call.node.callee {
                MirCallee::Fn(id) => (facts.mask)(*id),
                callee if builtin_only_reads(callee, facts.builtins) => vec![true],
                _ => Vec::new(),
            };
            call.node
                .args
                .iter()
                .enumerate()
                .all(|(i, arg)| match is_slot(&arg.node) {
                    true => mask.get(i).copied().unwrap_or(false),
                    false => reads_only_borrow_by(&arg.node, slot, facts),
                })
        }
        // A tail call passes on a borrow where its target borrows the param.
        MirExpr::TailCall(tc) => {
            let mask = (facts.mask)(tc.node.target);
            tc.node
                .args
                .iter()
                .enumerate()
                .all(|(i, arg)| match is_slot(&arg.node) {
                    true => mask.get(i).copied().unwrap_or(false),
                    false => reads_only_borrow_by(&arg.node, slot, facts),
                })
        }
        MirExpr::BinOp(op) if matches!(op.node.op, BinOp::Eq | BinOp::Neq) => {
            [&op.node.lhs, &op.node.rhs]
                .iter()
                .all(|side| is_slot(&side.node) || reads_only_borrow_by(&side.node, slot, facts))
        }
        MirExpr::Project(project) if is_slot(&project.node.base.node) => {
            !facts.movable.contains(&(expr as *const MirExpr as usize))
        }
        // The subject of a match is read through a borrow, unless the match
        // is the local's last use and its arms take the fields out of the
        // node, which needs the local owned (see [`takes_from_subject`]).
        MirExpr::Match(m) => {
            let subject = &m.node.subject.node;
            let borrowed = match local_of(subject) {
                Some(local) if local.slot == slot => {
                    !(reuse_level() != Reuse::Off
                        && local.last_use
                        && thin_match_takes(&m.node, facts, false))
                }
                _ => is_slot(subject) || reads_only_borrow_by(subject, slot, facts),
            };
            borrowed
                && m.node
                    .arms
                    .iter()
                    .all(|arm| reads_only_borrow_by(&arm.body.node, slot, facts))
        }
        _ => {
            let mut only = true;
            crate::ir::mir::expr::walk_children(expr, &mut |child| {
                only = only && reads_only_borrow_by(child, slot, facts);
            });
            only
        }
    }
}

/// Where the arms of a match look into a value of a thin sum (see
/// `representation::is_thin_sum`): the subject itself, or parts of a tuple.
enum ViewShape {
    Plain,
    View,
    Tuple(Vec<ViewShape>),
}

impl ViewShape {
    fn of(pattern: &ResolvedPattern, ctx: &CodegenContext) -> Self {
        match pattern {
            ResolvedPattern::Ctor(ctor, _) if super::pattern::thin_ctor(ctor, ctx) => {
                ViewShape::View
            }
            // A tuple only counts with a viewed place somewhere inside.
            ResolvedPattern::Tuple(items) => {
                let items: Vec<Self> = items.iter().map(|item| Self::of(item, ctx)).collect();
                match items.iter().all(|item| matches!(item, ViewShape::Plain)) {
                    true => ViewShape::Plain,
                    false => ViewShape::Tuple(items),
                }
            }
            _ => ViewShape::Plain,
        }
    }

    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (ViewShape::View, _) | (_, ViewShape::View) => ViewShape::View,
            (ViewShape::Tuple(a), ViewShape::Tuple(b)) if a.len() == b.len() => {
                ViewShape::Tuple(a.into_iter().zip(b).map(|(a, b)| a.merge(b)).collect())
            }
            (ViewShape::Tuple(a), _) | (_, ViewShape::Tuple(a)) => ViewShape::Tuple(a),
            (ViewShape::Plain, ViewShape::Plain) => ViewShape::Plain,
        }
    }

    /// What the match reads at `place`.
    fn scrutinee(&self, place: &str, by_ref: bool) -> String {
        match self {
            ViewShape::View => format!("{place}.view()"),
            ViewShape::Plain if by_ref => format!("&{place}"),
            ViewShape::Plain => place.to_string(),
            ViewShape::Tuple(items) => {
                let parts: Vec<String> = items
                    .iter()
                    .enumerate()
                    .map(|(i, item)| item.scrutinee(&format!("{place}.{i}"), by_ref))
                    .collect();
                format!("({},)", parts.join(", "))
            }
        }
    }

    /// `pattern` with each name bound at a viewed place, or at a tuple
    /// holding one, replaced by `_`; `whole` gets the binding of each.
    fn unbind(
        &self,
        pattern: &ResolvedPattern,
        place: &str,
        by_ref: bool,
        whole: &mut Vec<String>,
    ) -> ResolvedPattern {
        match (self, pattern) {
            (ViewShape::Plain, _) => pattern.clone(),
            (_, ResolvedPattern::Ident(name)) => {
                let rust = aver_name_to_rust(name);
                // At the top of a match by value the subject is owned and
                // moves; anywhere else it is cloned out.
                let value = match by_ref || place.contains('.') {
                    true => format!("{place}.clone()"),
                    false => place.to_string(),
                };
                whole.push(format!("let {rust} = {value};"));
                ResolvedPattern::Wildcard
            }
            (ViewShape::Tuple(shapes), ResolvedPattern::Tuple(items)) => ResolvedPattern::Tuple(
                shapes
                    .iter()
                    .zip(items)
                    .enumerate()
                    .map(|(i, (shape, item))| {
                        shape.unbind(item, &format!("{place}.{i}"), by_ref, whole)
                    })
                    .collect(),
            ),
            _ => pattern.clone(),
        }
    }
}

/// Does this pattern contain a subpattern no Rust `match` arm can spell —
/// an `Int` literal (top-level or nested inside a tuple; `AverInt` is not a
/// literal) or a list shape inside a tuple (`AverList` is not a slice, so
/// `([], n)` and `([head, ..tail], n)` have no structural pattern)? Such a
/// pattern forces the guard lowering in [`try_emit_int_literal_match`] and
/// excludes the by-reference `match_on_ref` path (where the guard would
/// compare `&AverInt`). A top-level list pattern is not counted: that match
/// is peeled off by `emit_list_match` before this predicate is read.
fn pattern_needs_guard_chain(pat: &ResolvedPattern) -> bool {
    fn in_tuple(pat: &ResolvedPattern) -> bool {
        match pat {
            ResolvedPattern::Literal(
                crate::ast::Literal::Int(_) | crate::ast::Literal::BigInt(_),
            )
            | ResolvedPattern::EmptyList
            | ResolvedPattern::Cons(..) => true,
            ResolvedPattern::Tuple(pats) => pats.iter().any(in_tuple),
            _ => false,
        }
    }
    match pat {
        // A big-int literal pattern is also routed through the equality-guard
        // chain (an `AverInt` cannot be a Rust `match` literal) — it compares via
        // `AverInt: PartialEq`, just like the i64 case but parsed from digits.
        ResolvedPattern::Literal(crate::ast::Literal::Int(_) | crate::ast::Literal::BigInt(_)) => {
            true
        }
        ResolvedPattern::Tuple(pats) => pats.iter().any(in_tuple),
        _ => false,
    }
}

/// Lower a match that carries `Int`-literal patterns into an if/else-if
/// equality-guard chain (`AverInt: PartialEq`), since `AverInt` cannot be a
/// Rust `match` pattern literal. Mirrors the dispatch-table guard path, but
/// also handles a single Int-literal arm (too few for a dispatch table) and
/// tuple subjects with Int-literal subpatterns.
///
/// `subj` is the already-emitted, by-VALUE subject expression. The supported
/// arm shapes (after list / table / bool matches are peeled off upstream):
/// top-level `Literal(Int)` / `Wildcard` / `Ident`, and `Tuple(..)` whose
/// elements are the set [`lower_int_literal_subpatterns`] lowers — an `Int`,
/// `Bool` or `String` literal, `[]`, `[head, ..tail]`, a built-in `Result` or
/// `Option` constructor, `Wildcard`, `Ident`, or a nested tuple of the same.
/// Returns `None` for any other shape (a `Float` literal, a user variant) —
/// the caller then emits a hard diagnostic.
fn try_emit_int_literal_match(
    subj: &str,
    arms: &[ResolvedMatchArm],
    arm_bodies: &[String],
    subject_is_bare: bool,
    codegen: &CodegenContext,
) -> Option<String> {
    // Bind the subject once so a non-trivial expr is evaluated a single time
    // and the guards / bindings reference the temp.
    let subject_name = generated_ident("int_match_subject");

    // Pre-render the per-element tuple temp names, fresh + non-colliding.
    // The same N temps serve every tuple arm (the subject is one tuple), so
    // pick them once up front.
    let tuple_arity = arms.iter().find_map(|arm| match &arm.pattern {
        ResolvedPattern::Tuple(pats) => Some(pats.len()),
        _ => None,
    });
    let tuple_temps: Vec<String> = match tuple_arity {
        Some(n) => (0..n)
            .map(|index| generated_ident(&format!("lit{index}")))
            .collect(),
        None => Vec::new(),
    };

    // For each arm, build (Option<condition>, bindings-prelude). A `None`
    // condition is the catch-all (`else`). The last such arm closes the
    // chain; any arm after it is dead but harmless.
    enum ArmPlan {
        Guard { cond: String, prelude: String },
        Default { prelude: String },
    }

    let mut plans: Vec<(ArmPlan, &str)> = Vec::with_capacity(arms.len());
    for (idx, arm) in arms.iter().enumerate() {
        let body = arm_bodies[idx].as_str();
        match &arm.pattern {
            ResolvedPattern::Wildcard => {
                plans.push((
                    ArmPlan::Default {
                        prelude: String::new(),
                    },
                    body,
                ));
            }
            ResolvedPattern::Ident(name) => {
                // Catch-all binding: bind the whole subject by value. A bare
                // `i64` subject is `Copy` (no `.clone()` needed and binding
                // it keeps the bare repr the body's arithmetic reads).
                let rust = aver_name_to_rust(name);
                let prelude = if subject_is_bare {
                    format!("let {} = {}; ", rust, subject_name)
                } else {
                    format!("let {} = {}.clone(); ", rust, subject_name)
                };
                plans.push((ArmPlan::Default { prelude }, body));
            }
            ResolvedPattern::Literal(crate::ast::Literal::Int(n)) => {
                // Int unboxing: a bare subject compares against a raw `i64`
                // literal; a boxed subject compares against `AverInt`.
                let cond = if subject_is_bare {
                    format!("{} == {}i64", subject_name, n)
                } else if !AVERINT_INLINE.contains(n) {
                    format!("{subject_name}.cmp_i64({n}i64).is_eq()")
                } else {
                    format!("{} == aver_rt::AverInt::from_i64({})", subject_name, n)
                };
                plans.push((
                    ArmPlan::Guard {
                        cond,
                        prelude: String::new(),
                    },
                    body,
                ));
            }
            ResolvedPattern::Literal(crate::ast::Literal::BigInt(s)) => {
                // A big-int literal pattern: compare the subject against the
                // exact `AverInt` parsed from the digits. A bare i64 subject can
                // never equal a `>i64` value, but boxing it keeps the comparison
                // well-typed (and correctly false at runtime).
                let lhs = if subject_is_bare {
                    format!("aver_rt::AverInt::from_i64({})", subject_name)
                } else {
                    subject_name.to_string()
                };
                let cond = format!("{} == *aver_rt::int_lit!({:?})", lhs, s);
                plans.push((
                    ArmPlan::Guard {
                        cond,
                        prelude: String::new(),
                    },
                    body,
                ));
            }
            ResolvedPattern::Tuple(pats) => {
                // Tuple subjects are never bare in this slice (only scalar
                // counters go bare); the bare guard machinery does not
                // model tuple-element reps. Bail rather than mis-emit.
                if subject_is_bare {
                    return None;
                }
                if pats.len() != tuple_temps.len() {
                    return None;
                }
                let mut conds: Vec<String> = Vec::new();
                let mut prelude = String::new();
                for (pat, temp) in pats.iter().zip(tuple_temps.iter()) {
                    // Each top-level generated temp is a reference to the
                    // tuple element (`&Elem`), so its value place is `*temp`.
                    // Recurse into the element, destructuring nested tuples
                    // to arbitrary depth via field-index access expressions.
                    let place = format!("(*{})", temp);
                    if !lower_int_literal_subpatterns(pat, &place, &mut conds, &mut prelude) {
                        // A non-Int literal, ctor, or other shape nested
                        // anywhere in the tuple is out of scope here.
                        return None;
                    }
                }
                if conds.is_empty() {
                    // No literal constraints: this tuple arm is a catch-all
                    // (pure bindings / wildcards) — it closes the chain.
                    plans.push((ArmPlan::Default { prelude }, body));
                } else {
                    let cond = conds.join(" && ");
                    plans.push((ArmPlan::Guard { cond, prelude }, body));
                }
            }
            // Any other top-level shape is out of scope for this lowering.
            _ => return None,
        }
    }

    // Build the if/else-if chain from the back. A match over Int literals
    // always ends in a default arm (the Aver typechecker rejects a
    // non-exhaustive Int match, so a `_`/binding arm is present); a tuple
    // match exhaustive over its constructor tags — `(Option.Some(t), 0)`,
    // `(Option.None, _)`, `(Option.Some(_), _)` — has none, so the tail is
    // an `unreachable!` block that keeps the generated chain total.
    let mut chain =
        String::from("{ unreachable!(\"Aver Rust codegen: non-exhaustive guard-chain match\") }");
    for (plan, body) in plans.into_iter().rev() {
        match plan {
            ArmPlan::Default { prelude } => {
                chain = format!("{{ {}{} }}", prelude, body);
            }
            ArmPlan::Guard { cond, prelude } => {
                chain = format!("if {} {{ {}{} }} else {}", cond, prelude, body, chain);
            }
        }
    }

    // Tuple subjects need the element temps bound (by reference, so the
    // guards compare `&AverInt == &AverInt`). A non-tuple subject is used
    // directly.
    let setup = if tuple_temps.is_empty() {
        format!("let {} = {};", subject_name, subj)
    } else {
        // Destructure `&(AverInt, …)`: match ergonomics bind each element as
        // `&AverInt`, so the guards compare `&AverInt == &AverInt` and a
        // binding element clones the `&AverInt` to an owned value. A
        // single-element tuple needs the trailing comma (`(x,)`).
        let elems = if tuple_temps.len() == 1 {
            format!("{},", tuple_temps[0])
        } else {
            tuple_temps.join(", ")
        };
        format!(
            "let {} = {}; let ({}) = &{};",
            subject_name, subj, elems, subject_name
        )
    };

    // `codegen` is threaded only to keep the signature uniform with the
    // other emitters; the guard lowering needs no ctx lookups.
    let _ = codegen;
    Some(format!("{{ {} {} }}", setup, chain))
}

/// Recursively lower one tuple-subpattern of a guard-chain match against a
/// `place` expression (a Rust expression denoting the *value place* of the
/// element, e.g. `(*__lit0)` or `(*__lit1).0`). Appends one guard for every
/// testing LEAF (at any depth) — an `Int`, `Bool` or `String` literal compares, `[]`
/// and `[head, ..tail]` ask `is_empty`, a `Result` or `Option` constructor
/// asks its tag — binds identifier leaves and the payloads of a `Cons` or a
/// constructor into `prelude`, and ignores wildcards. The element set is the
/// one the wasm-gc tuple cascade admits. Nested tuples destructure via
/// field-index access (`{place}.{i}`) — no fresh `match` bindings, so
/// hygiene is automatic.
///
/// Returns `false` if any leaf is an unsupported shape (a `Float` literal, a
/// user variant, …); the caller then bails to the hard codegen
/// diagnostic. This is the arbitrarily-nested generalization of the
/// one-level element loop above.
fn lower_int_literal_subpatterns(
    pat: &ResolvedPattern,
    place: &str,
    conds: &mut Vec<String>,
    prelude: &mut String,
) -> bool {
    match pat {
        ResolvedPattern::Literal(crate::ast::Literal::Bool(b)) => {
            conds.push(format!("{} == {}", place, b));
            true
        }
        ResolvedPattern::EmptyList => {
            conds.push(format!("{}.is_empty()", place));
            true
        }
        // The guard proves the list non-empty, so the uncons on the taken
        // arm cannot miss; both names `_` needs no uncons at all.
        ResolvedPattern::Cons(head, tail) => {
            conds.push(format!("!{}.is_empty()", place));
            if head != "_" || tail != "_" {
                let leaf = |name: &str| {
                    if name == "_" {
                        "_".to_string()
                    } else {
                        aver_name_to_rust(name)
                    }
                };
                prelude.push_str(&format!(
                    "let Some(({}, {})) = aver_rt::list_uncons_cloned(&{}) else {{ unreachable!(\"Aver Rust codegen: tuple element list mismatch\") }}; ",
                    leaf(head),
                    leaf(tail),
                    place
                ));
            }
            true
        }
        // A built-in constructor tests its tag; the payload, when named, is
        // cloned out of the element on the taken arm (mirror of the
        // dispatch table's `WrapperPayload` binding).
        ResolvedPattern::Ctor(ResolvedCtor::Builtin(ctor), bindings) => {
            let (test, extractor) = match ctor {
                BuiltinCtor::ResultOk => ("is_ok", "Ok"),
                BuiltinCtor::ResultErr => ("is_err", "Err"),
                BuiltinCtor::OptionSome => ("is_some", "Some"),
                BuiltinCtor::OptionNone => ("is_none", "None"),
            };
            conds.push(format!("{}.{}()", place, test));
            match bindings.as_slice() {
                [] => {}
                [name] if name == "_" => {}
                [name] => {
                    let rust = aver_name_to_rust(name);
                    prelude.push_str(&format!(
                        "let {rust} = if let {extractor}({rust}) = &{place} {{ {rust}.clone() }} else {{ unreachable!(\"Aver Rust codegen: tuple element tag mismatch\") }}; "
                    ));
                }
                _ => return false,
            }
            true
        }
        ResolvedPattern::Literal(crate::ast::Literal::Int(n)) => {
            // `place` is a value place; `&{place}` is `&AverInt`, comparable to
            // the literal reference.
            conds.push(format!("&{} == &aver_rt::AverInt::from_i64({})", place, n));
            true
        }
        ResolvedPattern::Literal(crate::ast::Literal::BigInt(s)) => {
            // Nested tuple elements are always boxed `AverInt`s; compare against
            // the exact value parsed from the digits.
            conds.push(format!("&{} == aver_rt::int_lit!({:?})", place, s));
            true
        }
        // `place` is an `AverStr` value place; `&{place}` derefs to `&str`.
        ResolvedPattern::Literal(crate::ast::Literal::Str(s)) => {
            conds.push(format!("str::eq(&{}, {:?})", place, s));
            true
        }
        ResolvedPattern::Wildcard => true,
        ResolvedPattern::Ident(name) if name == "_" => true,
        ResolvedPattern::Ident(name) => {
            let rust = aver_name_to_rust(name);
            // Clone the value place into an owned binding.
            prelude.push_str(&format!("let {} = {}.clone(); ", rust, place));
            true
        }
        ResolvedPattern::Tuple(pats) => {
            for (i, sub) in pats.iter().enumerate() {
                // Field `i` of the tuple at `place` is itself a value place.
                let sub_place = format!("{}.{}", place, i);
                if !lower_int_literal_subpatterns(sub, &sub_place, conds, prelude) {
                    return false;
                }
            }
            true
        }
        // A non-Int literal, ctor, or any other shape is out of scope.
        _ => false,
    }
}

/// Emit `lhs op rhs` for `==` / `!=` so that both Rust operands have the
/// same shape. Every comparison site must go through here: the plain
/// expression walker and the `if` lowering of a boolean `match` used to
/// build the operator text separately, and the second site missed the
/// borrow alignment (#1037: `match script == made()` compiled to
/// `(script == made())`, a `&T == T` comparison Rust rejects).
fn mir_emit_equality(
    bop: &crate::ir::mir::MirBinOp,
    l: &str,
    r: &str,
    op_str: &str,
    emit_ctx: &MirEmitCtx<'_>,
) -> String {
    // `AverStr` (Rc<str>) does not implement `PartialEq<&str>`, so next to
    // a string literal both sides compare as `&str`.
    if mir_str_literal(&bop.lhs.node).is_some() || mir_str_literal(&bop.rhs.node).is_some() {
        let lhs = mir_as_str(&bop.lhs.node, l, emit_ctx);
        let rhs = mir_as_str(&bop.rhs.node, r, emit_ctx);
        return format!("({lhs} {op_str} {rhs})");
    }
    // All non-string equality sites align through the same explicit value
    // modes as calls and returns. When either side emits `&T`, compare two
    // borrows; otherwise retain `T op T`.
    let (left, right) = align_equality_operands(l, &bop.lhs.node, r, &bop.rhs.node, emit_ctx);
    format!("({left} {op_str} {right})")
}

/// The text of a string literal.
fn mir_str_literal(expr: &MirExpr) -> Option<&str> {
    match expr {
        MirExpr::Literal(lit) => match &lit.node {
            crate::ast::Literal::Str(s) => Some(s),
            _ => None,
        },
        _ => None,
    }
}

/// A string operand emitted as `code`, as the `&str` it reads: a literal as
/// itself, an `AverStr` derefed, once more when it is a borrow.
fn mir_as_str(expr: &MirExpr, code: &str, ctx: &MirEmitCtx<'_>) -> String {
    match mir_str_literal(expr) {
        Some(s) => format!("{s:?}"),
        None if emits_direct_borrow(expr, ctx) => format!("&**{code}"),
        None => format!("&*{code}"),
    }
}

/// The arguments of a `String.slice` call, and whether it reads through the
/// hidden index of a loop (`__str_index_slice(s, index, from, to)`).
fn mir_slice_args<'a>(
    expr: &'a MirExpr,
    ctx: &MirEmitCtx<'_>,
) -> Option<(&'a [Spanned<MirExpr>], bool)> {
    let MirExpr::Call(call) = expr else {
        return None;
    };
    match &call.node.callee {
        MirCallee::Builtin(id)
            if ctx
                .mir_builtins
                .get(id.0 as usize)
                .is_some_and(|name| name == "String.slice") =>
        {
            Some((&call.node.args, false))
        }
        MirCallee::Intrinsic(BuiltinIntrinsic::StrIndexSlice) => Some((&call.node.args, true)),
        _ => None,
    }
}

/// Whether `==` or `!=` has a `String.slice` on a side.
fn mir_compares_slice(bop: &crate::ir::mir::MirBinOp, ctx: &MirEmitCtx<'_>) -> bool {
    matches!(bop.op, BinOp::Eq | BinOp::Neq)
        && (mir_slice_args(&bop.lhs.node, ctx).is_some()
            || mir_slice_args(&bop.rhs.node, ctx).is_some())
}

/// `String.slice(s, from, to) == t`, either way round and with `!=`,
/// compared in place: the slice is the `&str` it reads out of `s` (the bytes
/// `String.slice` would copy), so comparing it builds no string. `None` for
/// any other comparison, and when the right side moves what the left one
/// borrows; the plain path detaches that borrow.
fn mir_emit_slice_equality(bop: &crate::ir::mir::MirBinOp, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if !mir_compares_slice(bop, ctx) {
        return None;
    }
    let lhs = mir_slice_args(&bop.lhs.node, ctx);
    let rhs = mir_slice_args(&bop.rhs.node, ctx);
    let borrowed = lhs.map_or(&*bop.lhs, |(args, _)| &args[0]);
    if !matches!(bop.rhs.node, MirExpr::Local(_))
        && projection_root_local(&borrowed.node)
            .is_some_and(|local| mir_last_use_moves_slot(&bop.rhs, local.slot, ctx))
    {
        return None;
    }
    let side = |operand: &Spanned<MirExpr>, slice: Option<(&[Spanned<MirExpr>], bool)>| {
        let Some((args, indexed)) = slice else {
            return Some(mir_as_str(
                &operand.node,
                &emit_mir_expr(operand, ctx)?,
                ctx,
            ));
        };
        let text = emit_mir_expr(&args[0], ctx)?;
        if indexed {
            let index = emit_mir_expr(&args[1], ctx)?;
            let from = emit_string_position(&args[2], ctx)?;
            let to = emit_string_position(&args[3], ctx)?;
            return Some(format!(
                "aver_rt::string_index_slice_str(&{text}, &{index}, {from}, {to})"
            ));
        }
        // The same bounds as the `String.slice` arm of `emit_mir_builtin_call`.
        let text = detach_borrow_before_later_move(text, &args[0], &[&args[1], &args[2]], ctx);
        let from = emit_mir_expr(&args[1], ctx)?;
        let to = emit_mir_expr(&args[2], ctx)?;
        Some(format!(
            "aver_rt::string_slice(&{text}, crate::aver_int_clamp_i64(&{from}), crate::aver_int_clamp_i64(&{to}))"
        ))
    };
    let op = if matches!(bop.op, BinOp::Eq) {
        "=="
    } else {
        "!="
    };
    // An indexed slice against a string that is not one compares the bytes
    // where the slice would start, without cutting it out first.
    let indexed_against =
        |slice: Option<(&[Spanned<MirExpr>], bool)>,
         other: &Spanned<MirExpr>,
         other_slice: Option<(&[Spanned<MirExpr>], bool)>| {
            let (args, true) = slice? else {
                return None;
            };
            if other_slice.is_some() {
                return None;
            }
            let text = emit_mir_expr(&args[0], ctx)?;
            let index = emit_mir_expr(&args[1], ctx)?;
            let from = emit_string_position(&args[2], ctx)?;
            let to = emit_string_position(&args[3], ctx)?;
            let other = mir_as_str(&other.node, &emit_mir_expr(other, ctx)?, ctx);
            let not = if matches!(bop.op, BinOp::Eq) { "" } else { "!" };
            Some(format!(
                "{not}aver_rt::string_index_slice_eq(&{text}, &{index}, {from}, {to}, {other})"
            ))
        };
    if let Some(code) =
        indexed_against(lhs, &bop.rhs, rhs).or_else(|| indexed_against(rhs, &bop.lhs, lhs))
    {
        return Some(code);
    }
    Some(format!(
        "({} {op} {})",
        side(&bop.lhs, lhs)?,
        side(&bop.rhs, rhs)?
    ))
}

/// Is this expression a direct read whose emitted Rust representation is `&T`?
///
/// This includes both ordinary borrow-by-default params and mutual-TCO
/// invariants hoisted out of the state enum. A direct read emits as `name`,
/// whose Rust type is `&T`. Projections and compound expressions have their own
/// ownership rules and deliberately do not count as borrowed-param reads here.
/// A lent `Option` (`Option<&T>`) counts too: a match on it binds the same
/// borrows as one on `&Option<T>`.
fn mir_expr_is_borrowed_param_read(expr: &MirExpr, emit_ctx: &MirEmitCtx<'_>) -> bool {
    emits_direct_borrow(expr, emit_ctx) || super::ownership::is_lent_option(expr, emit_ctx)
}

/// Emit the FULL function body the MIR walker produces, in the
/// `emit_fn_body` format — the leading
/// `    crate::cancel_checkpoint();\n    ` then the body expression.
/// Returns `None` when the walker can't render the body (any uncovered
/// construct anywhere in the tree), the signal for the caller to emit a
/// hard codegen diagnostic.
///
/// The tail expression is a return position, so it goes through
/// [`emit_mir_tail_value`] to materialise an owned value.
///
/// A top-level `Let` chain (the MIR shape a `Block` body with `let`
/// bindings lowers to) is emitted as flat statement lines —
/// `    let a = …;\n    let b = …;\n    <final-expr>` — instead of the
/// nested block-expr `{ let a = …; { let b = …; … } }` `emit_mir_expr`
/// renders for an inline `Let`. See [`emit_mir_let_chain_flat`].
pub(super) fn emit_mir_fn_body(
    body: &Spanned<MirExpr>,
    emit_ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    emit_mir_fn_body_with_tail(body, emit_ctx, &|tail| tail)
}

/// [`emit_mir_fn_body`] with the rendered tail expression passed through
/// `wrap_tail`.
fn emit_mir_fn_body_with_tail(
    body: &Spanned<MirExpr>,
    emit_ctx: &MirEmitCtx<'_>,
    wrap_tail: &dyn Fn(String) -> String,
) -> Option<String> {
    // A top-level `Let` is a multi-statement body, emitted as flat
    // statement lines (named binding → `let …;`, discarded intermediate
    // `Stmt::Expr` → bare `…;`) then the final expression on its own
    // line — never a nested block-expr. The chain handles both named and
    // empty-`binding_name` (discarded) bindings, so no first-binding
    // guard is needed.
    if let MirExpr::Let(spanned_let) = &body.node
        && let Some(lines) = emit_mir_let_chain_flat(&spanned_let.node, emit_ctx, wrap_tail)
    {
        return Some(format!("    crate::cancel_checkpoint();\n    {}", lines));
    }

    // Int unboxing: a non-TCO fn whose return is bare `i64` must emit its
    // tail value bare. The tail is the whole body (or, for a `Match` /
    // `IfThenElse`, every arm value). `emit_bare_return_tail` handles those
    // shapes; a `None` means the tail isn't a renderable-bare shape, in
    // which case we fall through to the boxed emit (which would be a type
    // error — but `bare_return` was only set when `tail_value_is_bare`
    // proved every leaf bare, so this renders for the shapes that earned
    // the bare return).
    if emit_ctx.bare.bare_return
        && let Some(tail) = emit_bare_return_tail(body, emit_ctx)
    {
        return Some(format!(
            "    crate::cancel_checkpoint();\n    {}",
            wrap_tail(tail)
        ));
    }

    // ETAP-2 SLICE 1: the boxed-return tail boundary (defect Q5 / subj_ret)
    // is now EXPLICIT — the `bare_i64_rewrite` pass already `Box`ed every
    // bare leaf reaching a boxed return, and `emit_mir_expr` lowers those
    // `Box` nodes. So the default emit below renders the boxed-return tail
    // correctly without a codegen-side boxing pass.

    let code = emit_mir_tail_value(body, emit_ctx)?;
    Some(format!(
        "    crate::cancel_checkpoint();\n    {}",
        wrap_tail(code)
    ))
}

/// Emit a fn body's tail expression as an OWNED value.
///
/// The tail is a return position, so whatever lands there has to own what
/// it hands back — the same rule [`materialize_owned`] already applies to a
/// call argument, a match arm and a TCO base-case return. Two shapes reach
/// it needing the wrapper, because `emit_mir_expr` renders both bare: a
/// read of a borrowed param (`&T` against a by-value return type) and a
/// field read through one at any depth (a move out of a shared reference).
///
/// Tail values, `let` bindings, call arguments, constructor fields and match
/// arms all cross this boundary through the same explicit value-mode model.
fn emit_mir_tail_value(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    let code = emit_mir_expr(expr, ctx)?;
    Some(materialize_owned(code, &expr.node, ctx))
}

/// The value of one `let` statement in a loop or trampoline body. A named
/// binding owns its value, so it goes through [`emit_mir_binding_value`]
/// like every other binding: a field read moves only where `field_moves`
/// allows it and clones otherwise, so a record the chain reads a field of
/// stays whole for its later reads and updates. A bare `Int` binding and a
/// discarded value render as they are.
fn emit_mir_statement_value(
    let_node: &crate::ir::mir::MirLet,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    if let_node.binding_name.is_empty() || ctx.bare.is_bare(let_node.binding) {
        return emit_mir_expr(&let_node.value, ctx);
    }
    emit_mir_binding_value(&let_node.value, ctx)
}

/// A `Let` as a statement before its body: `let x @ _ = v;`, or a bare
/// `v;` for a discarded intermediate (a non-tail `Stmt::Expr` or a
/// `_ = effect()` discard, which carries an empty `binding_name`: the value
/// is evaluated for its effect and dropped).
fn emit_mir_let_statement(
    let_node: &crate::ir::mir::MirLet,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let value = emit_mir_statement_value(let_node, ctx)?;
    Some(if let_node.binding_name.is_empty() {
        format!("{value};")
    } else {
        let name = explicit_binding_pattern(&let_node.binding_name);
        format!("let {name} = {value};")
    })
}

/// Emit a `let` binding's value as an OWNED value.
///
/// Naming a read of a borrowed param does not change what a function may do
/// with it: `p.y` in return position and `y = p.y` then `y` are the same
/// program. `emit_mir_expr` renders a binding value raw, so the second one
/// used to bind `&T` (or move a field out of a shared reference) and the
/// generated project would not build. The binding is an owning position for
/// the same reason the tail is — the name outlives the expression that
/// produced it — so it goes through the same materialisation step.
///
/// Owned locals use the same last-use facts as calls and returns: a value that
/// remains live is cloned and a final read moves. Projections remain
/// conservative and clone unless their field is directly Copy. Thus:
///
/// ```text
/// fn twice(n: Int) -> Int
///     b = Vector.new(n, 1)
///     a = b
///     Vector.len(a) + Vector.len(b)
/// ```
///
/// emits `let a = b.clone();`, preserving Aver value semantics and leaving
/// the final `b` read valid.
fn emit_mir_binding_value(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    // A bound empty literal names its type: the reads after it may not
    // (`e = {}` read only by `Map.has` leaves the value type open).
    if let Some(typed) = mir_typed_empty_literal(expr, ctx) {
        return Some(typed);
    }
    let code = emit_mir_expr(expr, ctx)?;
    Some(materialize_owned(code, &expr.node, ctx))
}

/// Emit a non-TCO body's tail value as a bare `i64` expression. The tail
/// is the value the fn returns; for `Match` / `IfThenElse` it is every arm
/// value (each rendered bare). A bare leaf (`Local` / literal / arithmetic)
/// renders via [`emit_bare_i64`]. Returns `None` for any shape the bare
/// path can't render (the caller then falls back to the boxed emit). Only
/// invoked when the analysis proved `bare_return` (every tail leaf
/// bare-eligible), so the supported shapes cover the bare-return cases.
fn emit_bare_return_tail(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    match &expr.node {
        // A directly bare-eligible leaf / arithmetic tail.
        _ if mir_expr_is_bare_i64(expr, ctx) => {
            emit_bare_i64(expr, ctx).or_else(|| emit_mir_expr(expr, ctx))
        }
        // A `Match` over Int literals whose arm bodies are bare tails. Reuse
        // the Int-literal guard chain but render each arm's tail bare.
        MirExpr::Match(m) => emit_mir_match_with(&m.node, ctx, &|arm_body, ctx| {
            emit_bare_return_tail(arm_body, ctx)
        }),
        MirExpr::IfThenElse(ite) => {
            let (cond, then_src, else_src) = mir_if_cond_and_branches(&ite.node, ctx)?;
            let then_b = emit_bare_return_tail(then_src, ctx)?;
            let else_b = emit_bare_return_tail(else_src, ctx)?;
            Some(format!(
                "if {} {{ {} }} else {{ {} }}",
                cond, then_b, else_b
            ))
        }
        MirExpr::Let(l) => {
            // A let-chain ending in a bare tail: render the bindings via the
            // flat emitter, then the bare final. Fall back to None if the
            // chain isn't flat-renderable.
            let _ = l;
            None
        }
        _ => None,
    }
}

/// Emit a top-level `Let` chain as flat Rust statement lines: each
/// binding becomes `let {name} @ _ = {value};`, one per line, 4-space
/// indented and `\n`-joined, terminated by the chain's final expression
/// on its own line.
///
/// Both the binding value and the final expression are owning positions,
/// so each goes through its materialisation step —
/// [`emit_mir_binding_value`] and [`emit_mir_tail_value`]. A chain that
/// ends in one of its own params returns it by value, and one that names
/// a param (or a field read through one) part-way through owns what it
/// named.
///
/// The chain is the run of directly-nested `Let` nodes: each one emits
/// its statement line and continues into its body until a body that
/// isn't a `Let` becomes the final expression. A named binding emits
/// `let {name} @ _ = {value};`; an empty-`binding_name` binding (a
/// discarded intermediate `Stmt::Expr` or a `_ = effect()` discard)
/// emits a bare `{value};` statement (the value evaluated for its
/// effects, result dropped). Returns `None` only when a binding value or
/// the final expression can't render.
fn emit_mir_let_chain_flat(
    let_node: &crate::ir::mir::MirLet,
    ctx: &MirEmitCtx<'_>,
    wrap_tail: &dyn Fn(String) -> String,
) -> Option<String> {
    let mut lines: Vec<String> = Vec::new();
    let mut current = let_node;
    loop {
        // Int unboxing: a bare binding holds a native `i64`, so its value
        // must RENDER raw — `n = 1` is `let n = 1i64;`, not
        // `AverInt::from_i64(1)`. The rewrite inserts no `Box`/`Unbox`
        // boundary around a value it already considers raw (an Int literal,
        // a bare local, arithmetic over them), so this is the only place the
        // representation can be established. Mirror of the nested
        // `MirExpr::Let` arm in `emit_mir_expr`; without it a whole-body
        // `n = 1` chain emitted a boxed value into an `i64` binding and the
        // generated crate failed to compile.
        let value = if let Some(lookup) = emit_lent_lookup(current, ctx) {
            lookup
        } else if ctx.bare.is_bare(current.binding) {
            emit_bare_i64(&current.value, ctx).or_else(|| emit_mir_expr(&current.value, ctx))?
        } else {
            emit_mir_binding_value(&current.value, ctx)?
        };
        if current.binding_name.is_empty() {
            // Discarded intermediate (`Stmt::Expr` at non-tail position,
            // or a `_ = effect()` discard binding). No source ident to
            // bind — emit the value as a bare statement and drop it, the
            // exact mirror of HIR's non-last `ResolvedStmt::Expr` arm
            // (`{expr};`). Typically an effectful builtin call
            // (`Console.print(…)`) evaluated for its effect.
            lines.push(format!("{};", value));
        } else {
            let name = explicit_binding_pattern(&current.binding_name);
            lines.push(format!("let {} = {};", name, value));
        }

        // Continue the chain when the body is another `Let` (named or a
        // discarded intermediate); the first non-`Let` body is the final
        // expression. Both binder shapes lower to flat statement lines,
        // so the nested-block shape never needs to appear.
        match &current.body.node {
            MirExpr::Let(next) => {
                current = &next.node;
            }
            _ => {
                // Int unboxing: a bare-return fn's let-chain tail emits the
                // final value bare so the returned expression's type is
                // `i64`.
                let final_expr = if ctx.bare.bare_return
                    && let Some(bare) = emit_bare_return_tail(&current.body, ctx)
                {
                    bare
                } else {
                    emit_mir_tail_value(&current.body, ctx)?
                };
                lines.push(wrap_tail(final_expr));
                break;
            }
        }
    }
    Some(lines.join("\n    "))
}

// ── Production body emit (MIR is the sole codegen path) ─────────────────
//
// The HIR walker was deleted in rust-on-MIR W6/Stage-3, so there is no
// byte-parity gate left: the MIR walker OWNS all runtime codegen. This
// helper builds the per-fn `MirFnEmitPolicy` (param types /
// borrow-by-default) exactly as the HIR `build_fn_ectx_from_resolved`
// did, wraps it in a `MirEmitCtx`, and renders the body. A `None`
// propagates to the caller, which emits a hard codegen diagnostic — the
// only constructs that hit it are the verify-only Oracle/trace residual
// that never built on the Rust backend.

/// Render a non-TCO fn body via the MIR walker. `resolved` supplies the
/// borrow policy (param types / borrow-by-default), recomputed exactly
/// as `build_fn_ectx_from_resolved` does. Returns the body string in the
/// `emit_fn_body` format (`    crate::cancel_checkpoint();\n    …`), or
/// `None` when the walker can't render the body.
pub(super) fn emit_mir_fn_body_routed(
    mir_fn: &crate::ir::mir::MirFn,
    resolved: &crate::ir::hir::ResolvedFnDef,
    scope: Option<&str>,
    borrow_by_default: bool,
    post_checkpoint_prologue: Option<&str>,
    ctx: &CodegenContext,
) -> Option<String> {
    let mut policy = MirFnEmitPolicy::from_resolved(resolved, scope, borrow_by_default);
    if borrow_by_default {
        policy.borrowed_params.extend(lent_string_params_in(
            ctx,
            mir_fn,
            &resolved.params,
            ctx.mir_program
                .as_ref()
                .map(|p| p.builtins.as_slice())
                .unwrap_or(&[]),
        ));
    }
    // Graduate own_param-proven collection params to owned-by-value so
    // the body skips the `.clone()` at last-use mutation sites. The
    // SIGNATURE (`emit_fn_def_with_visibility`) computes the SAME owned
    // set from the same `mir_fn.aliased_slots` and emits `mut p: T`, so
    // body and signature agree on which params are owned.
    policy.apply_own_param(mir_fn, ctx);
    // Apply the Int unboxing facts so a proven-bare slot emits native
    // `i64`. Same per-fn slice the signature emit reads (via
    // `bare_fn_facts`), so body and signature agree on which params /
    // return are bare.
    policy.apply_bare_i64(mir_fn.fn_id, ctx);
    policy.apply_field_moves(
        mir_fn,
        ctx.mir_program
            .as_ref()
            .map(|p| p.builtins.as_slice())
            .unwrap_or(&[]),
    );
    policy.apply_taken_fields(mir_fn, ctx);
    policy.apply_lent_options(mir_fn, ctx);
    let emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
    if let MirExpr::Match(m) = &mir_fn.body.node {
        DELEGATE.with(|c| {
            if let Some(d) = c.borrow_mut().as_mut()
                && d.fn_id == mir_fn.fn_id
            {
                d.root = &m.node as *const MirMatch as usize;
            }
        });
    }
    let body = emit_mir_fn_body(&mir_fn.body, &emit_ctx)?;
    let Some(prologue) = post_checkpoint_prologue else {
        return Some(body);
    };

    // `emit_mir_fn_body` owns this prefix as part of its documented output
    // contract. Keep backend-specific representation fast paths after the
    // cooperative cancellation point but before any source-level work.
    const CHECKPOINT: &str = "    crate::cancel_checkpoint();\n";
    let tail = body.strip_prefix(CHECKPOINT)?;
    Some(format!("{CHECKPOINT}{prologue}\n{tail}"))
}

/// Is the type stamp a primitive numeric?
/// `Int` / `Float` count; everything else (incl. `Str`)
/// doesn't. Mirror of HIR's `EmitCtx::expr_is_numeric` for the
/// MIR walker's `+` dispatch.
fn ty_is_numeric(ty: Option<&Type>) -> bool {
    matches!(ty, Some(Type::Int | Type::Float))
}

/// Is the type stamp exactly `Int`? Drives the `AverInt`-method lowering
/// of arithmetic (`+ - * /`, unary `-`) — `Int` operands take the
/// non-wrapping method calls, everything else (notably `Float`) keeps the
/// raw Rust operator.
fn ty_is_int(ty: Option<&Type>) -> bool {
    matches!(ty, Some(Type::Int))
}

// ── TCO loop / trampoline synthesis from MIR ────────────────────────────
//
// Rust has no TCO primitive — the VM emits a `TAIL_CALL` opcode and
// wasm-gc a `return_call`, both flat instructions. In generated Rust the
// loop (self-recursive) and the trampoline (mutual-recursive) STRUCTURE
// is synthesized in source from `MirExpr::TailCall` (a self-`TailCall`
// arm becomes `continue` after rebinding the loop's mutable params; a
// value arm becomes `return`).
//
// The MIR walker emits its OWN correct loop / trampoline, verified
// BEHAVIORALLY (build + run vs VM + self-host regen):
//
//   * **Always-snapshot param rebind.** For every rebound param, emit
//     `let __tcoN = <arg>;` for ALL of them first, then
//     `param = __tcoN;` in order, then `continue;`. Strictly correct
//     (no read-after-write clobber), no substring heuristic. Identity
//     rebinds (`arg == param`) and pass-through (rc) params are skipped.
//   * **No loop-invariant hoisting** (correctness needs none).
//
// The ownership / borrow facts (lent params `&T` on the self-loop, `&T`
// extra trampoline args for mutual invariants; other params owned `mut`)
// come from resolved HIR for both self- and
// mutual-TCO. Tail-call membership is therefore always an `FnId` decision.
// Get the ownership wrong → rustc rejects, which the build gate catches.

/// Emit a self-TCO fn entirely from MIR: the public signature
/// (`mut`-owned params, lent params `&T`) + the
/// `loop { cancel_checkpoint(); <tco-body> }` wrapper, where the body
/// renders self-`TailCall` arms as `{ rebind; continue }` and value arms
/// as `return <expr>;`.
///
/// `resolved_fd` supplies identity and typed parameters for rc/pass-through
/// computation; `fd` is retained only for source metadata used by the emitted
/// signature. `mir_fn.body` is walked in tail position. Returns `None` when a
/// sub-expression cannot render.
#[allow(clippy::too_many_arguments)]
pub(super) fn emit_mir_tco_fn(
    fd: &crate::ast::FnDef,
    resolved_fd: &crate::ir::hir::ResolvedFnDef,
    mir_fn: &crate::ir::mir::MirFn,
    fn_name: &str,
    ret_type: &str,
    visibility: &str,
    scope: Option<&str>,
    ctx: &CodegenContext,
) -> Option<String> {
    use super::toplevel::compute_resolved_self_passthrough_params;

    let passthrough_indices = compute_resolved_self_passthrough_params(resolved_fd);
    // The params the loop only reads are borrowed (see [`self_loop_lends`]).
    let lent: Vec<usize> = (0..resolved_fd.params.len())
        .filter(|&i| self_loop_lends(ctx, resolved_fd.fn_id, i))
        .collect();
    // The params the loop walks from a root (see [`self_loop_roots`]): taken
    // by value, borrowed in the loop.
    let roots: Vec<usize> = (0..resolved_fd.params.len())
        .filter(|i| !passthrough_indices.contains(i))
        .filter(|&i| self_loop_roots(ctx, mir_fn, i))
        .collect();
    // Borrow policy: owned `mut` params, except the lent ones. A param every
    // step passes on unchanged stays a plain owned local of the loop: the
    // loop owns it, so the exit that hands it on moves it out instead of
    // cloning it (a `Shared` wrapper kept a second owner alive there).
    let mut policy = MirFnEmitPolicy::from_resolved(resolved_fd, scope, /* borrow */ false);
    // own_param-proven collection params are already `mut`-owned in the
    // TCO signature (`emit_tco_params_mir`); graduating them only flips
    // the body's clone-skip on.
    policy.apply_own_param(mir_fn, ctx);
    // Int unboxing: a bare `i64` counter param is `Copy`-by-value, so it
    // is never rc-wrapped — a param bare in the summary is disjoint from
    // `rc_wrapped` by construction (rc only wraps non-Copy pass-through
    // collection params). The signature emit (`emit_tco_params_mir`)
    // reads the same per-fn facts so both agree.
    policy.apply_bare_i64(mir_fn.fn_id, ctx);
    for &i in lent.iter().chain(&roots) {
        let name = &resolved_fd.params[i].0;
        policy.owned_params.remove(&aver_name_to_rust(name));
        policy.borrowed_params.insert(name.clone());
    }
    policy.apply_field_moves(
        mir_fn,
        ctx.mir_program
            .as_ref()
            .map(|p| p.builtins.as_slice())
            .unwrap_or(&[]),
    );
    policy.apply_taken_fields(mir_fn, ctx);
    policy.apply_lent_options(mir_fn, ctx);
    let self_loop = SelfLoop {
        fn_id: mir_fn.fn_id,
        held: lent
            .iter()
            .filter(|i| !passthrough_indices.contains(i))
            .chain(&roots)
            .map(|&i| (resolved_fd.params[i].0.clone(), i))
            .collect(),
        roots: roots
            .iter()
            .map(|&i| (resolved_fd.params[i].0.clone(), i))
            .collect(),
    };
    let mut emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
    emit_ctx.self_loop = Some(&self_loop);

    // Render the body in tail position FIRST — bail before emitting any
    // signature if the walker can't render it.
    let body_code = emit_mir_tco_body(
        &mir_fn.body,
        mir_fn.fn_id,
        &fd.params,
        &passthrough_indices,
        &emit_ctx,
    )?;

    // Int unboxing: a bare-`i64` param/return emits `i64` in the signature
    // (the load-bearing cross-frame change), read off the SAME per-fn facts
    // the body emit applied (`apply_bare_i64`). Every caller converts at the
    // boundary, so the ABI stays self-consistent.
    let bare_facts = ctx.bare_i64.for_fn(mir_fn.fn_id);
    let params = emit_tco_params_mir(&fd.params, &lent, bare_facts, ctx, scope);
    let ret_type = bare_return_type(ret_type, bare_facts);

    // A string-walk position checked once on entry keeps its boxed param;
    // a prologue makes it the loop's `i64`, or, for a start no read can
    // succeed at, runs the body's failure path on the boxed start (rendered
    // with the facts where that param is boxed). The rewritten MIR and the
    // analysis must agree on it.
    let entry_check = match (
        mir_fn.repr.entry_check.as_ref(),
        bare_facts.and_then(|f| f.entry_check.as_deref()),
    ) {
        (None, None) => None,
        (Some(check), Some(facts))
            if check.param == facts.param
                && !lent.contains(&check.param)
                && !roots.contains(&check.param) =>
        {
            let mut fallback_ctx = emit_ctx;
            fallback_ctx.bare = &facts.facts;
            let fallback = emit_mir_tco_body(
                &check.fallback,
                mir_fn.fn_id,
                &fd.params,
                &passthrough_indices,
                &fallback_ctx,
            )?;
            Some((check, fallback))
        }
        _ => return None,
    };
    let mut lines = Vec::new();
    lines.push(format!(
        "{}fn {}({}) -> {} {{",
        visibility, fn_name, params, ret_type
    ));
    // A lent param the loop rebinds gets a slot for a value a step computes,
    // and its borrow becomes rebindable. A param every step rebinds to a
    // borrow out of its own value (see [`LentRebind`]) writes no slot and
    // gets none.
    let emitted = |text: &str| {
        body_code.contains(text)
            || entry_check
                .as_ref()
                .is_some_and(|(_, fallback)| fallback.contains(text))
    };
    for &i in lent
        .iter()
        .filter(|i| !passthrough_indices.contains(i))
        .chain(&roots)
    {
        let (name, type_ann) = &fd.params[i];
        let rust_type = super::types::type_annotation_to_rust_scoped(type_ann, ctx, scope);
        let hold = generated_ident(&format!("hold{i}"));
        // A rooted param: the value it was given becomes the root, and the
        // param a borrow of it.
        let source = if roots.contains(&i) {
            let root = generated_ident(&format!("root{i}"));
            lines.push(format!(
                "    let {root}: {rust_type} = {};",
                aver_name_to_rust(name)
            ));
            format!("&{root}")
        } else {
            aver_name_to_rust(name)
        };
        // A slot a list step compares the param with (`ListRest::Next`)
        // starts as `[]`, which allocates nothing, so it can be read.
        if emitted(&format!("aver_rt::list_step_rest(&mut {hold})")) {
            lines.push(format!(
                "    let mut {hold}: {rust_type} = <{rust_type}>::empty();"
            ));
        } else if emitted(&format!("{hold} = ")) {
            lines.push(format!("    let mut {hold}: {rust_type};"));
        }
        lines.push(format!(
            "    let {}: &{rust_type} = {source};",
            explicit_parameter_pattern(name, true),
        ));
    }
    if let Some((check, fallback)) = entry_check {
        let name = &fd.params[check.param].0;
        let start = generated_ident("start");
        lines.push(format!(
            "    let {}: i64 = match aver_rt::string_position_within(&{}, {}i64, {}i64) {{",
            explicit_parameter_pattern(name, true),
            aver_name_to_rust(name),
            check.lo,
            check.hi
        ));
        lines.push(format!("        Some({start}) => {start},"));
        lines.push("        None => {".to_string());
        lines.push(fallback);
        lines.push("        }".to_string());
        lines.push("    };".to_string());
    }
    lines.push("    loop {".to_string());
    lines.push(body_code);
    lines.push("    }".to_string());
    lines.push("}".to_string());
    Some(lines.join("\n"))
}

/// The borrowing version `__ret_<name>` of a function whose result borrows
/// from its params (see [`super::lent_result`]): the same params, a result
/// `&'a T` or `Option<&'a T>` that borrows from the params it came out of,
/// and a body whose returned values are borrows. `None` when the function
/// has no such version or no call reaches it.
pub(super) fn emit_lent_result_fn(
    fd: &crate::ast::FnDef,
    resolved_fd: &crate::ir::hir::ResolvedFnDef,
    mir_fn: &crate::ir::mir::MirFn,
    visibility: &str,
    scope: Option<&str>,
    ctx: &CodegenContext,
) -> Option<String> {
    let lent = ctx.rust_lent_results.get(&mir_fn.fn_id)?;
    if !lent.used {
        return None;
    }
    let fn_id = mir_fn.fn_id;
    let mask = super::expr::param_borrow_mask(fn_id, resolved_fd, ctx);
    let bare_facts = ctx.bare_i64.for_fn(fn_id);
    let params: Vec<String> = fd
        .params
        .iter()
        .enumerate()
        .map(|(i, (name, type_ann))| {
            if bare_facts.is_some_and(|f| f.param_is_bare(i)) {
                return format!("{}: i64", explicit_parameter_pattern(name, true));
            }
            let rust_type = super::types::type_annotation_to_rust_scoped(type_ann, ctx, scope);
            if super::lent_option::is_lent(&ctx.rust_lent_options, fn_id, i)
                && let Some(inner) = rust_type
                    .strip_prefix("Option<")
                    .and_then(|t| t.strip_suffix('>'))
            {
                return format!(
                    "{}: Option<&{inner}>",
                    explicit_parameter_pattern(name, false)
                );
            }
            if mask.get(i).copied().unwrap_or(false) {
                let lifetime = match lent.sources.get(i).copied().unwrap_or(false) {
                    true => "'a ",
                    false => "",
                };
                return format!(
                    "{}: &{lifetime}{rust_type}",
                    explicit_parameter_pattern(name, false)
                );
            }
            // An owned param the body may update in place; a Copy one is
            // only read.
            let copy = resolved_fd
                .params
                .get(i)
                .is_some_and(|(_, ty)| is_copy_type(ty));
            format!("{}: {rust_type}", explicit_parameter_pattern(name, !copy))
        })
        .collect();
    let ret = super::types::type_annotation_to_rust_scoped(&fd.return_type, ctx, scope);
    let ret = match lent.option {
        true => format!(
            "Option<&'a {}>",
            ret.strip_prefix("Option<")?.strip_suffix('>')?
        ),
        false => format!("&'a {ret}"),
    };
    let inline = match ctx.rust_forced_inline.contains(&fn_id) {
        true => "#[inline(always)]\n",
        false => "",
    };
    let mut lines = vec![format!(
        "#[allow(dead_code)]\n{inline}{visibility}fn {}<'a>({}) -> {ret} {{",
        super::lent_result::ret_name(&aver_name_to_rust(&fd.name)),
        params.join(", ")
    )];
    lines.push(emit_lent_body(resolved_fd, mir_fn, lent, scope, ctx)?);
    lines.push("}".to_string());
    Some(lines.join("\n"))
}

/// The body of the borrowing version of `mir_fn` (see
/// [`emit_lent_result_fn`]), or `None` when a value it returns does not
/// render as a borrow in the body the emitter produces.
fn emit_lent_body(
    resolved_fd: &crate::ir::hir::ResolvedFnDef,
    mir_fn: &crate::ir::mir::MirFn,
    lent: &crate::codegen::RustLentResult,
    scope: Option<&str>,
    ctx: &CodegenContext,
) -> Option<String> {
    let fn_id = mir_fn.fn_id;
    let builtins = ctx
        .mir_program
        .as_ref()
        .map(|p| p.builtins.as_slice())
        .unwrap_or(&[]);
    let mut lines = Vec::new();
    match lent.walk {
        None => {
            let mut policy = MirFnEmitPolicy::from_resolved(resolved_fd, scope, true);
            policy.borrowed_params.extend(lent_string_params_in(
                ctx,
                mir_fn,
                &resolved_fd.params,
                builtins,
            ));
            policy.apply_own_param(mir_fn, ctx);
            policy.apply_bare_i64(fn_id, ctx);
            policy.apply_field_moves(mir_fn, builtins);
            policy.apply_taken_fields(mir_fn, ctx);
            policy.apply_lent_options(mir_fn, ctx);
            let emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
            let body = emit_lent_tail(&mir_fn.body, lent.option, None, &emit_ctx)?;
            lines.push("    crate::cancel_checkpoint();".to_string());
            lines.push(format!("    {body}"));
        }
        Some(index) => {
            let mut policy = MirFnEmitPolicy::from_resolved(resolved_fd, scope, false);
            policy.apply_own_param(mir_fn, ctx);
            policy.apply_bare_i64(fn_id, ctx);
            for (i, (name, _)) in resolved_fd.params.iter().enumerate() {
                if self_loop_lends(ctx, fn_id, i) {
                    policy.owned_params.remove(&aver_name_to_rust(name));
                    policy.borrowed_params.insert(name.clone());
                }
            }
            policy.apply_field_moves(mir_fn, builtins);
            policy.apply_taken_fields(mir_fn, ctx);
            policy.apply_lent_options(mir_fn, ctx);
            let emit_ctx = MirEmitCtx::for_fn(ctx, &policy);
            let walk = LentWalk {
                fn_id,
                slot: mir_fn.params.get(index)?.local,
                iter: generated_ident("walk"),
            };
            let body = emit_lent_tail(&mir_fn.body, lent.option, Some(&walk), &emit_ctx)?;
            lines.push(format!(
                "    let mut {} = {}.iter();",
                walk.iter,
                aver_name_to_rust(&resolved_fd.params.get(index)?.0)
            ));
            lines.push("    loop {".to_string());
            lines.push("        crate::cancel_checkpoint();".to_string());
            lines.push(format!("        {body}"));
            lines.push("    }".to_string());
        }
    }
    Some(lines.join("\n"))
}

/// Whether the borrowing version of `fn_id` renders (see [`emit_lent_body`]):
/// the emitter is what decides whether a match binds borrows, so a version
/// is kept only when its body, as emitted, returns borrows.
pub(super) fn lent_body_renders(fn_id: crate::ir::FnId, ctx: &CodegenContext) -> bool {
    let (Some(lent), Some(resolved_fd), Some(mir_fn)) = (
        ctx.rust_lent_results.get(&fn_id),
        ctx.resolved_program.fn_by_id(fn_id),
        ctx.mir_program.as_ref().and_then(|p| p.fn_by_id(fn_id)),
    ) else {
        return false;
    };
    emit_lent_body(resolved_fd, mir_fn, lent, None, ctx).is_some()
}

/// The `List` param a borrowing loop walks with an iterator (see
/// [`super::lent_result`]).
struct LentWalk {
    fn_id: crate::ir::FnId,
    slot: LocalId,
    iter: String,
}

/// The tail of a borrowing version: matches, conditionals and `let`s as in
/// any body, a returned value as a borrow (see [`emit_lent_value`]). In a
/// walk every value is a `return` and a step is a `continue`, the list match
/// taking the next element off the iterator.
fn emit_lent_tail(
    expr: &Spanned<MirExpr>,
    option: bool,
    walk: Option<&LentWalk>,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    match &expr.node {
        MirExpr::Match(m)
            if walk.is_some_and(
                |w| matches!(&m.node.subject.node, MirExpr::Local(l) if l.node.slot == w.slot),
            ) =>
        {
            let walk = walk?;
            let mut none_arm: Option<(&crate::ir::mir::MirMatchArm, Option<String>)> = None;
            let mut some_arm: Option<(&crate::ir::mir::MirMatchArm, Option<String>)> = None;
            for arm in &m.node.arms {
                match &arm.pattern {
                    MirPattern::EmptyList => none_arm = none_arm.or(Some((arm, None))),
                    MirPattern::Cons { head_name, .. } => {
                        some_arm = some_arm.or(Some((arm, Some(head_name.clone()))))
                    }
                    MirPattern::Wildcard => {
                        none_arm = none_arm.or(Some((arm, None)));
                        some_arm = some_arm.or(Some((arm, None)));
                    }
                    _ => return None,
                }
            }
            let (none_arm, _) = none_arm?;
            let (some_arm, head) = some_arm?;
            let none = emit_lent_tail(&none_arm.body, option, Some(walk), ctx)?;
            let head = head.filter(|name| !name.is_empty() && name != "_");
            let mut borrowed = ctx.borrowed_params.clone();
            if let Some(name) = &head {
                borrowed.insert(name.clone());
            }
            let mut arm_ctx = *ctx;
            arm_ctx.borrowed_params = &borrowed;
            let some = emit_lent_tail(&some_arm.body, option, Some(walk), &arm_ctx)?;
            let binder = head
                .as_deref()
                .map(explicit_binding_pattern)
                .unwrap_or_else(|| "_".to_string());
            Some(format!(
                "match {}.next() {{ None => {{ {none} }}, Some({binder}) => {{ {some} }} }}",
                walk.iter
            ))
        }
        MirExpr::Match(m) => emit_mir_match_with(&m.node, ctx, &|arm_body, ctx| {
            emit_lent_tail(arm_body, option, walk, ctx)
        }),
        MirExpr::IfThenElse(ite) => {
            let (cond, then_src, else_src) = mir_if_cond_and_branches(&ite.node, ctx)?;
            let then_branch = emit_lent_tail(then_src, option, walk, ctx)?;
            let else_branch = emit_lent_tail(else_src, option, walk, ctx)?;
            Some(format!(
                "if {cond} {{ {then_branch} }} else {{ {else_branch} }}"
            ))
        }
        MirExpr::Let(binding) => {
            // A binding of a borrowing call binds the borrow, as the
            // analysis takes it (see `lent_result`).
            if !binding.node.binding_name.is_empty()
                && let Some(call) = emit_ret_call(&binding.node.value.node, false, ctx)
            {
                let mut borrowed = ctx.borrowed_params.clone();
                borrowed.insert(binding.node.binding_name.clone());
                let mut body_ctx = *ctx;
                body_ctx.borrowed_params = &borrowed;
                let tail = emit_lent_tail(&binding.node.body, option, walk, &body_ctx)?;
                return Some(format!(
                    "{{ let {} = {call}; {tail} }}",
                    explicit_binding_pattern(&binding.node.binding_name)
                ));
            }
            let statement = emit_mir_let_statement(&binding.node, ctx)?;
            let tail = emit_lent_tail(&binding.node.body, option, walk, ctx)?;
            Some(format!("{{ {statement} {tail} }}"))
        }
        // A step: the iterator already stands at the rest.
        MirExpr::TailCall(tc) if walk.is_some_and(|w| tc.node.target == w.fn_id) => {
            Some("continue;".to_string())
        }
        _ => {
            let value = emit_lent_value(expr, option, ctx)?;
            Some(match walk {
                Some(_) => format!("return {value};"),
                None => value,
            })
        }
    }
}

/// A value a borrowing version returns, as a borrow: `None`, `Some` of a
/// place, `Map.get` of a place, a call of another borrowing version, or a
/// place (see [`super::lent_result`]).
fn emit_lent_value(expr: &Spanned<MirExpr>, option: bool, ctx: &MirEmitCtx<'_>) -> Option<String> {
    use crate::ir::hir::BuiltinCtor;
    if let MirExpr::Construct(construct) = &expr.node
        && option
    {
        return match &construct.node.ctor {
            MirCtor::Builtin(BuiltinCtor::OptionNone) => Some("None".to_string()),
            MirCtor::Builtin(BuiltinCtor::OptionSome) => Some(format!(
                "Some({})",
                emit_lent_place(construct.node.args.first()?, ctx)?
            )),
            _ => None,
        };
    }
    if option {
        if let Some(("Map.get", [map, key])) = mir_builtin_call_parts(&expr.node, ctx) {
            return Some(format!(
                "({}).get(&{})",
                emit_lent_place(map, ctx)?,
                emit_mir_expr(key, ctx)?
            ));
        }
        if let Some(call) = emit_ret_call(&expr.node, true, ctx) {
            return Some(call);
        }
        return Some(format!("({}).as_ref()", emit_lent_place(expr, ctx)?));
    }
    emit_lent_place(expr, ctx)
}

/// A place as a borrow `&'a T`: a call of a borrowing version that returns
/// `&T`, or a local or field read where it lies.
fn emit_lent_place(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let Some(call) = emit_ret_call(&expr.node, false, ctx) {
        return Some(call);
    }
    match &expr.node {
        // Only a place the emitter holds as a borrow: a match that cloned
        // its subject binds owned locals, whose borrow would not outlive
        // the function.
        MirExpr::Local(_) | MirExpr::Project(_) => {
            let root = projection_root_local(&expr.node)?;
            if !super::ownership::root_is_borrowed(root, ctx)
                || ctx.lent_options.contains(&root.name)
            {
                return None;
            }
            let code = emit_mir_expr(expr, ctx)?;
            Some(materialize_borrowed(code, &expr.node, ctx))
        }
        _ => None,
    }
}

/// A call of the borrowing version of a function (see
/// [`super::lent_result`]) whose result is an `Option` when `option`; its
/// source args that call a borrowing version themselves pass that borrow.
fn emit_ret_call(expr: &MirExpr, option: bool, ctx: &MirEmitCtx<'_>) -> Option<String> {
    let cg = ctx.codegen?;
    let (lent, args) = super::lent_result::lent_call(expr, &cg.rust_lent_results)?;
    if lent.option != option || !lent.used {
        return None;
    }
    let id = match expr {
        MirExpr::Call(call) => match &call.node.callee {
            MirCallee::Fn(id) => *id,
            _ => return None,
        },
        MirExpr::TailCall(tc) => tc.node.target,
        _ => return None,
    };
    let name = ctx.symbol_table.fn_entry(id).key.canonical();
    let sources = lent.sources.clone();
    let arg_override = |i: usize, arg: &Spanned<MirExpr>| -> Option<String> {
        if !sources.get(i).copied().unwrap_or(false) {
            return None;
        }
        emit_ret_call(&arg.node, false, ctx)
    };
    emit_named_call_with(&name, Some(id), args, ctx, Some(&arg_override))
}

/// Self-TCO param signature: params are `mut T` (rebound in the loop), lent
/// params are `&T` (see [`self_loop_lends`]).
/// Mirror of `emit_fn_params_tco`. A param the unboxing analysis proved
/// bare (`bare_facts.param_is_bare(i)`) emits `mut p: i64` instead of
/// `mut p: aver_rt::AverInt`.
fn emit_tco_params_mir(
    params: &[(String, String)],
    lent: &[usize],
    bare_facts: Option<&crate::ir::mir::FnBareFacts>,
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> String {
    params
        .iter()
        .enumerate()
        .map(|(i, (name, type_ann))| {
            let is_bare = bare_facts.is_some_and(|f| f.param_is_bare(i));
            let rust_type = if is_bare {
                "i64".to_string()
            } else {
                super::types::type_annotation_to_rust_scoped(type_ann, ctx, scope)
            };
            if lent.contains(&i) {
                format!(
                    "{}: &{}",
                    explicit_parameter_pattern(name, false),
                    rust_type
                )
            } else {
                format!("{}: {}", explicit_parameter_pattern(name, true), rust_type)
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// The return type for a fn whose return the unboxing analysis proved bare:
/// `i64`, else the original `ret_type` string. Used by the self-TCO and
/// non-TCO signature emit.
fn bare_return_type(ret_type: &str, bare_facts: Option<&crate::ir::mir::FnBareFacts>) -> String {
    if bare_facts.is_some_and(|f| f.bare_return) {
        "i64".to_string()
    } else {
        ret_type.to_string()
    }
}

/// Emit the self-TCO loop body (inside `loop { … }`). Leads with
/// `cancel_checkpoint();`, then renders the MIR body in tail position. A
/// top-level `Let` chain (leading bindings) emits flat `let x @ _ = v;` lines
/// then recurses into the chain's final expression as a tail expr.
fn emit_mir_tco_body(
    body: &Spanned<MirExpr>,
    self_fn: crate::ir::FnId,
    params: &[(String, String)],
    passthrough: &std::collections::HashSet<usize>,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let mut lines = Vec::new();
    lines.push("        crate::cancel_checkpoint();".to_string());

    // Walk the leading `Let` chain as plain statements, then the final
    // expression as a tail expr. A named binding emits `let x @ _ = v;`; an
    // empty-`binding_name` binding (a discarded intermediate `Stmt::Expr`
    // or a `_ = effect()` discard) emits a bare `v;` statement (the value
    // evaluated for its effect, result dropped) — the mirror of HIR's
    // non-last `Stmt::Expr` arm.
    let mut current = body;
    while let MirExpr::Let(spanned_let) = &current.node {
        let let_node = &spanned_let.node;
        lines.push(format!(
            "        {}",
            emit_mir_let_statement(let_node, ctx)?
        ));
        current = &let_node.body;
    }

    let tail = emit_mir_tco_tail_expr(current, self_fn, params, passthrough, ctx)?;
    lines.push(format!("        {}", tail));
    Some(lines.join("\n"))
}

/// Emit a MIR expression in self-TCO tail position. Self-`TailCall` →
/// `{ rebind; continue }`; `Match` / `IfThenElse` recurse into arms and a
/// `Let` into its body (still tail position); anything else is a base-case
/// value → `return <expr>;`.
fn emit_mir_tco_tail_expr(
    expr: &Spanned<MirExpr>,
    self_fn: crate::ir::FnId,
    params: &[(String, String)],
    passthrough: &std::collections::HashSet<usize>,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    match &expr.node {
        MirExpr::TailCall(spanned_tc) => {
            let tc = &spanned_tc.node;
            if tc.target == self_fn && tc.args.len() == params.len() {
                emit_mir_self_tco_continue(&tc.args, params, passthrough, ctx)
            } else {
                // Tail call to a DIFFERENT fn (out of this self-loop):
                // emit a plain call + return. The leverage note's
                // module-DAG invariant means a self-TCO body's tail
                // calls target itself; a foreign target here is rare but
                // handled correctly.
                let name = ctx.symbol_table.fn_entry(tc.target).key.canonical();
                Some(format!(
                    "return {};",
                    emit_named_call_to(&name, Some(tc.target), &tc.args, ctx)?
                ))
            }
        }
        MirExpr::Match(spanned_match) => {
            emit_mir_match_with(&spanned_match.node, ctx, &|arm_body, ctx| {
                emit_mir_tco_tail_expr(arm_body, self_fn, params, passthrough, ctx)
            })
        }
        MirExpr::IfThenElse(spanned_ite) => {
            emit_mir_tco_if_then_else(&spanned_ite.node, self_fn, params, passthrough, ctx)
        }
        // A binding before the tail (a constructor match folded to its
        // bindings, an argument bound first by `arg_order`) keeps its body
        // in tail position: the statement, then the body, in one block. A
        // self-`TailCall` under it is a loop step as in an arm; rendered as
        // a value it was a real call, one frame per step.
        MirExpr::Let(spanned_let) => {
            let let_node = &spanned_let.node;
            let statement = emit_mir_let_statement(let_node, ctx)?;
            let tail = emit_mir_tco_tail_expr(&let_node.body, self_fn, params, passthrough, ctx)?;
            Some(format!("{{ {statement} {tail} }}"))
        }
        // A rooted param handed back: the root itself when the loop never
        // stepped, else a copy of the part it reached (see
        // [`self_loop_roots`]).
        MirExpr::Local(local)
            if let Some((_, i)) = ctx.self_loop.and_then(|self_loop| {
                self_loop
                    .roots
                    .iter()
                    .find(|(name, _)| *name == local.node.name)
            }) =>
        {
            let param = aver_name_to_rust(&local.node.name);
            let root = generated_ident(&format!("root{i}"));
            Some(format!(
                "{{ if ::core::ptr::eq({param}, &{root}) {{ return {root}; }} return {param}.clone(); }}"
            ))
        }
        // Base-case value (or `?` value): `return <expr>;`.
        _ => Some(format!("return {};", emit_mir_value_return(expr, ctx)?)),
    }
}

/// Render a MIR `IfThenElse` in TCO tail position — both branches stay
/// in tail position (recurse). Reuses the condition canonicalization
/// from [`emit_mir_if_then_else`] would be ideal, but that helper
/// renders branches as values; here branches are tail exprs, so we
/// re-derive the condition the same way (the MIR `bool_match_to_if` pass
/// is the only producer).
fn emit_mir_tco_if_then_else(
    ite: &crate::ir::mir::MirIfThenElse,
    self_fn: crate::ir::FnId,
    params: &[(String, String)],
    passthrough: &std::collections::HashSet<usize>,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let (cond, then_src, else_src) = mir_if_cond_and_branches(ite, ctx)?;
    let then_branch = emit_mir_tco_tail_expr(then_src, self_fn, params, passthrough, ctx)?;
    let else_branch = emit_mir_tco_tail_expr(else_src, self_fn, params, passthrough, ctx)?;
    Some(format!(
        "if {} {{ {} }} else {{ {} }}",
        cond, then_branch, else_branch
    ))
}

/// Render a value expression for a `return` in a TCO / trampoline base
/// case. Mirror of `emit_mir_expr` + the owning-position `maybe_clone`,
/// plus the HIR `emit_tco_expr` `_` arm's bare-rc-ident deref-clone:
/// returning a pass-through param (`Shared<T>` / `&T`) needs `(*x).clone()` to
/// yield an owned `T`.
fn emit_mir_value_return(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    // Int unboxing: when the fn's return type is bare `i64`, the base-case
    // value must be emitted bare too (a bare `Local`, a bare literal, or
    // bare arithmetic) so the returned expression's type is `i64`. The
    // analysis only set `bare_return` when EVERY tail leaf is bare-eligible
    // (`tail_value_is_bare`), so this path renders.
    if ctx.bare.bare_return && mir_expr_is_bare_i64(expr, ctx) {
        return emit_bare_i64(expr, ctx).or_else(|| emit_mir_expr(expr, ctx));
    }
    // ETAP-2 SLICE 1: the boxed-return tail boundary (defects Q5 / subj_ret)
    // is now an EXPLICIT `Box` node the `bare_i64_rewrite` pass inserted
    // around each bare leaf reaching a boxed return. `emit_mir_expr` lowers
    // those `Box` nodes, so the default path renders the boxed return
    // correctly without a codegen-side boxing pass.
    let code = emit_mir_expr(expr, ctx)?;
    Some(materialize_owned(code, &expr.node, ctx))
}

/// Emit the self-TCO `{ rebind; continue }` block from the tail-call
/// args, using the always-snapshot rule. Pass-through (rc) params and
/// identity rebinds (`arg == param`) are skipped; every other rebound
/// param gets a `let __tcoN = <arg>;` snapshot first (avoiding
/// read-after-write clobber), then `param = __tcoN;` in order, then
/// `continue;`.
fn emit_mir_self_tco_continue(
    args: &[Spanned<MirExpr>],
    params: &[(String, String)],
    passthrough: &std::collections::HashSet<usize>,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    // An identity arg is not emitted at all: the loop keeps the current
    // binding. That binding is nevertheless live into the next iteration.
    // Make that hidden loop-edge liveness visible to the ordinary owning-
    // position clone policy while rendering the other args. This matters
    // when a later arg moves the same param into a helper call.
    let identity: Vec<bool> = params
        .iter()
        .enumerate()
        .map(|(i, (name, _))| {
            passthrough.contains(&i)
                || local_of(&args[i].node).is_some_and(|local| local.name == *name)
        })
        .collect();
    let loop_carried_params: HashSet<String> = params
        .iter()
        .enumerate()
        .filter(|(i, _)| identity[*i])
        .map(|(_, (name, _))| name.clone())
        .collect();
    let mut tail_ctx = *ctx;
    tail_ctx.loop_carried_params = &loop_carried_params;

    let mut arg_strs = vec![None; args.len()];
    // A lent param rebound to a borrow out of its own value takes the borrow
    // (see [`LentRebind`]).
    let mut lent_rebinds = vec![None; args.len()];
    for (i, a) in args.iter().enumerate() {
        if identity[i] {
            continue;
        }
        if ctx.is_borrowed_param(&params[i].0)
            && let Some(local) = local_of(&a.node)
            && let Some((_, _, kind)) = ctx
                .lent_rebinds
                .iter()
                .find(|(slot, index, _)| *slot == local.slot && *index == i)
        {
            arg_strs[i] = Some(aver_name_to_rust(&local.name));
            lent_rebinds[i] = Some(*kind);
            continue;
        }
        // ETAP-2 SLICE 1: the rebind-value representation boundary is now
        // EXPLICIT — the `bare_i64_rewrite` pass already wrapped each
        // self-tail-call arg for the self-fn's i-th param representation
        // (`Box` for a raw arg into a boxed loop var, `Unbox` for a boxed
        // arg into a bare `i64` loop var). Codegen renders the arg:
        //   - bare param (`mut p: i64`): a raw leaf / compound / literal
        //     renders bare via `emit_bare_i64`; an `Unbox`-wrapped boxed arg
        //     falls through to `emit_mir_expr` (lowering `Unbox`).
        //   - boxed param: `emit_mir_expr` (lowering any `Box` node), then
        //     the clone policy.
        if ctx.bare.loop_param_is_bare(i) {
            let rendered = emit_bare_i64(a, &tail_ctx).or_else(|| emit_mir_expr(a, &tail_ctx));
            arg_strs[i] = Some(rendered?);
        } else {
            let code = emit_mir_expr(a, &tail_ctx)?;
            arg_strs[i] = Some(mir_clone_arg(code, &a.node, &tail_ctx));
        }
    }

    let mut lines = Vec::new();
    lines.push("{".to_string());
    // Phase 1: snapshot ALL rebound args into temps (always-snapshot).
    for (i, arg_str) in arg_strs.iter().enumerate() {
        if let Some(arg_str) = arg_str {
            let temp = generated_ident(&format!("tco{i}"));
            lines.push(format!("            let {temp} = {arg_str};"));
        }
    }
    // Phase 2: assign temps back to params, in order. A lent param (see
    // [`self_loop_lends`]) keeps the new value in its slot and borrows it.
    for (i, (name, _)) in params.iter().enumerate() {
        if arg_strs[i].is_some() {
            let temp = generated_ident(&format!("tco{i}"));
            let param = aver_name_to_rust(name);
            if ctx.is_borrowed_param(name) {
                let hold = generated_ident(&format!("hold{i}"));
                match lent_rebinds[i] {
                    Some(LentRebind::Part) => lines.push(format!("            {param} = {temp};")),
                    // `Next`: the rest is the list the param borrows, one
                    // element further in. Where the param borrows its own
                    // slot, the slot is stepped in place, so the walk of a
                    // flat body touches no count; otherwise the slot takes
                    // the rest. The slot holds the body either way.
                    Some(LentRebind::ListRest) => {
                        let rest = generated_ident("rest");
                        lines.push(format!(
                            "            match {temp} {{ aver_rt::ListRest::Lent({rest}) => {{ {param} = {rest}; }} aver_rt::ListRest::Owned({rest}) => {{ {hold} = {rest}; {param} = &{hold}; }} aver_rt::ListRest::Next => {{ if ::core::ptr::eq({param}, &{hold}) {{ aver_rt::list_step_rest(&mut {hold}); }} else {{ {hold} = aver_rt::list_rest({param}); }} {param} = &{hold}; }} }}"
                        ));
                    }
                    None => {
                        lines.push(format!("            {hold} = {temp};"));
                        lines.push(format!("            {param} = &{hold};"));
                    }
                }
            } else {
                lines.push(format!("            {param} = {temp};"));
            }
        }
    }
    lines.push("            continue;".to_string());
    lines.push("        }".to_string());
    Some(lines.join("\n"))
}

/// Recompute the canonicalized condition + the (possibly swapped) tail
/// branches for a MIR `IfThenElse`. Shared by the value emitter
/// ([`emit_mir_if_then_else`]) and the TCO emitter — extracted so the
/// condition-rewrite logic lives in one place.
fn mir_if_cond_and_branches<'a>(
    ite: &'a crate::ir::mir::MirIfThenElse,
    ctx: &MirEmitCtx<'_>,
) -> Option<(String, &'a Spanned<MirExpr>, &'a Spanned<MirExpr>)> {
    let canonical_compare = |op: BinOp| -> Option<(&'static str, bool)> {
        match op {
            BinOp::Eq => Some(("==", false)),
            BinOp::Neq => Some(("==", true)),
            BinOp::Lt => Some(("<", false)),
            BinOp::Gte => Some(("<", true)),
            BinOp::Gt => Some((">", false)),
            BinOp::Lte => Some((">", true)),
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div => None,
        }
    };
    if let Some(cond) = int_tree::try_emit(&ite.cond, ctx) {
        return Some((cond, &ite.then_branch, &ite.else_branch));
    }
    match &ite.cond.node {
        // A slice compared in place goes through `emit_mir_expr`.
        MirExpr::BinOp(spanned_binop)
            if canonical_compare(spanned_binop.node.op).is_some()
                && !mir_compares_slice(&spanned_binop.node, ctx) =>
        {
            let bop = &spanned_binop.node;
            if let Some(cond) = emit_wide_literal_comparison(bop, ctx) {
                return Some((cond, &ite.then_branch, &ite.else_branch));
            }
            let (op_str, invert) = canonical_compare(bop.op).expect("checked by guard");
            // Int unboxing: a comparison between two bare `i64` operands
            // emits raw `i64` operands (a bare counter `i == 0` compares
            // `i64 == 0i64`, not `i64 == AverInt`). Mirror of the
            // comparison bare path in `emit_mir_expr`.
            let cond = match bare_comparison_operands(bop, ctx) {
                // The condition is the canonical comparison, the negation of
                // `bop` when `invert` swaps the branches.
                Some(_) if let Some(answer) = decided_comparison(bop, ctx) => {
                    (answer != invert).to_string()
                }
                Some((l, r)) => format!("({} {} {})", l, op_str, r),
                None => {
                    let (l, r) = (emit_mir_expr(&bop.lhs, ctx)?, emit_mir_expr(&bop.rhs, ctx)?);
                    match bop.op {
                        BinOp::Eq | BinOp::Neq => mir_emit_equality(bop, &l, &r, op_str, ctx),
                        _ => format!("({} {} {})", l, op_str, r),
                    }
                }
            };
            if invert {
                Some((cond, &ite.else_branch, &ite.then_branch))
            } else {
                Some((cond, &ite.then_branch, &ite.else_branch))
            }
        }
        _ => {
            let cond = emit_mir_expr(&ite.cond, ctx)?;
            Some((cond, &ite.then_branch, &ite.else_branch))
        }
    }
}

// ── mutual-recursion trampoline from MIR ────────────────────────────────

/// Bytes the declared params of a member that is not hot (see
/// [`super::toplevel::hot_mutual_members`]) may take before its state goes
/// to the group's side (see [`MutualBounce::side`]): the bound a record
/// takes inline (`representation::BOXED_RECORD_BYTES`), by the same measure.
/// Every bounce moves the enum, and the larger its variants, the more each
/// bounce of a small one carries too. The params are weighed as the member
/// declares them, the group's invariants included, so what another member
/// does with an invariant never moves this one across the bound.
const BOXED_STATE_BYTES: usize = 128;

/// How a bounce to one member builds the trampoline's state: which of the
/// member's params the state leaves out (the group's invariants, by
/// position), and whether the rest go to the group's side.
struct MutualBounce {
    invariants: Vec<bool>,
    /// The function that hands out the group's side, when this member's
    /// params go there: one struct with a field per such member, allocated
    /// at the first bounce that needs it and reused by every later one, so
    /// the enum carries only the member's tag and no bounce allocates.
    side: Option<String>,
}

/// `E::V`, `E::V(a, b)`, or for a member whose params go to the side
/// `{ side_fn(&mut __side).V = Some((a, b,)); E::V }`.
fn mutual_variant_value(
    enum_name: &str,
    variant: &str,
    args: &[String],
    side: Option<&str>,
) -> String {
    match (args.is_empty(), side) {
        (true, _) => format!("{enum_name}::{variant}"),
        (false, None) => format!("{enum_name}::{variant}({})", args.join(", ")),
        (false, Some(side_fn)) => format!(
            "{{ {side_fn}(&mut {}).{variant} = Some(({},)); {enum_name}::{variant} }}",
            super::syntax::generated_ident("side"),
            args.join(", ")
        ),
    }
}

/// Emit a mutual-TCO block from MIR: a state enum (one variant per
/// member, payload = non-rc param values), a trampoline dispatch loop
/// (member-`TailCall` bounces to a new enum variant, a value `return`s),
/// and thin wrapper fns. The member bodies are walked from MIR
/// (`MirFn.body`).
///
/// `group_fns` is the resolved-HIR SCC; `mir_fns` are the matching `MirFn`s
/// in the same order. Returns `None`
/// (→ the caller emits a hard codegen diagnostic for the whole block)
/// when any member body can't render — the block is all-or-nothing
/// because the members share one trampoline.
#[allow(clippy::too_many_arguments)]
pub(super) fn emit_mir_mutual_tco_block(
    group_id: usize,
    group_fns: &[&crate::ir::hir::ResolvedFnDef],
    mir_fns: &[&crate::ir::mir::MirFn],
    ctx: &CodegenContext,
    scope: Option<&str>,
    visibility: &str,
) -> Option<String> {
    use super::toplevel::{
        compute_resolved_copy_invariants, compute_resolved_rc_params, fn_name_to_variant,
    };

    if group_fns.is_empty() {
        return None;
    }
    let enum_name = super::syntax::generated_ident(&format!("MutualTco{group_id}"));
    let trampoline_name =
        super::syntax::generated_ident(&format!("mutual_tco_trampoline_{group_id}"));
    let state_name = super::syntax::generated_ident("state");
    let ret_type = super::types::type_to_rust_scoped(&group_fns[0].return_type, ctx, scope);

    let names_at = |indices: HashSet<usize>| -> HashSet<String> {
        indices
            .iter()
            .filter_map(|&i| group_fns[0].params.get(i).map(|(name, _)| name.clone()))
            .collect()
    };
    // Invariants read through `&T`, and invariants of a Copy type taken by
    // value; neither is in the state, and every member calls each the same.
    // An invariant some member consumes is taken by value (see
    // [`mutual_tco_invariants`]) and travels in the state instead.
    let rc_names = names_at(
        compute_resolved_rc_params(group_fns)
            .into_iter()
            .filter(|&i| !mutual_param_by_value(ctx, group_fns[0].fn_id, i))
            .collect(),
    );
    let copy_names = names_at(compute_resolved_copy_invariants(group_fns));
    let invariant_names: HashSet<String> = rc_names.union(&copy_names).cloned().collect();
    // Which params of each member are the group's invariants, by position,
    // and which members put the rest of their state on the group's side.
    let side_name = super::syntax::generated_ident(&format!("MutualTco{group_id}Side"));
    let side_fn = super::syntax::generated_ident(&format!("mutual_tco_side_{group_id}"));
    let side_var = super::syntax::generated_ident("side");
    let hot = super::toplevel::hot_mutual_members(group_fns);
    let members: HashMap<crate::ir::FnId, MutualBounce> = group_fns
        .iter()
        .map(|fd| {
            let invariants: Vec<bool> = fd
                .params
                .iter()
                .map(|(name, _)| invariant_names.contains(name))
                .collect();
            let declared_bytes: usize = fd
                .params
                .iter()
                .map(|(_, ty)| super::representation::type_inline_size(ty, ctx, scope))
                .sum();
            let side = (!hot.contains(&fd.fn_id) && declared_bytes > BOXED_STATE_BYTES)
                .then(|| side_fn.clone());
            (fd.fn_id, MutualBounce { invariants, side })
        })
        .collect();

    // Render every member's trampoline-arm body FIRST — bail before
    // emitting anything if a member can't render (all-or-nothing block).
    let mut arm_bodies: Vec<String> = Vec::with_capacity(group_fns.len());
    for (i, mir_fn) in mir_fns.iter().enumerate() {
        // Trampoline arm policy: no borrow-by-default, rc params wrapped.
        // NB: own_param graduation is deliberately NOT applied to the
        // mutual-TCO path — graduating a collection param to owned here
        // would require coordinating the trampoline enum payload type, the
        // wrapper signatures, and the arg passing across every member, a
        // far larger and riskier change for no measured win (the perf
        // flagship `vector_ops` is self-TCO, handled in `emit_mir_tco_fn`).
        // Keeping borrow-by-default is always sound — not graduating never
        // skips a clone.
        let mut policy = MirFnEmitPolicy::from_resolved(group_fns[i], scope, false);
        policy.rc_wrapped = rc_names.clone();
        // The arm binds every param it carries in the state by value, as a
        // `mut` binding of its own, so a record there is written in place
        // as one an owned param holds; the invariants are passed beside the
        // state and stay as they are.
        policy.owned_params = group_fns[i]
            .params
            .iter()
            .filter(|(name, _)| !invariant_names.contains(name))
            .map(|(name, _)| aver_name_to_rust(name))
            .collect();
        // The trampoline signature stays boxed, while the rewritten member
        // body may contain raw compiler-owned character locals. Use the MIR's
        // explicit restricted tags rather than the pre-rewrite whole-function
        // facts so match subjects and their literals agree on `i64`.
        policy.apply_rewritten_bare_i64(mir_fn, ctx);
        // Each arm binds its params by value, so a field read may move out
        // of one exactly as in any other body; the arm's updates then see
        // which records gave a field up.
        policy.apply_field_moves(
            mir_fn,
            ctx.mir_program
                .as_ref()
                .map(|p| p.builtins.as_slice())
                .unwrap_or(&[]),
        );
        policy.apply_taken_fields(mir_fn, ctx);
        policy.apply_lent_options(mir_fn, ctx);
        let mut arm_ctx = MirEmitCtx::for_fn(ctx, &policy);
        // Mutual invariants are `rc_wrapped` for owning reads, but unlike
        // self-TCO's `Shared<T>` representation they are extra `&T` trampoline
        // parameters. Tell equality's operand-shape classifier about that
        // representation; no general clone policy changes.
        arm_ctx.rc_wrapped_are_borrowed_refs = true;
        let body = emit_mir_trampoline_body(&mir_fn.body, &members, &enum_name, &arm_ctx)?;
        arm_bodies.push(body);
    }

    let mut sections = Vec::new();
    let state_types = |fd: &crate::ir::hir::ResolvedFnDef| -> Vec<String> {
        fd.params
            .iter()
            .filter(|(name, _)| !invariant_names.contains(name))
            .map(|(_, ty)| super::types::type_to_rust_scoped(ty, ctx, scope))
            .collect()
    };
    let on_side = |fd: &crate::ir::hir::ResolvedFnDef| members[&fd.fn_id].side.is_some();
    let has_side = group_fns.iter().any(|fd| on_side(fd));

    // 0. The side: a field per member whose params go there, and the
    //    function that allocates it once.
    if has_side {
        let side_members: Vec<_> = group_fns.iter().filter(|fd| on_side(fd)).collect();
        let mut side_lines = vec![
            "#[allow(non_camel_case_types, non_snake_case)]".to_string(),
            format!("struct {side_name} {{"),
        ];
        for fd in &side_members {
            let types = state_types(fd).join(", ");
            side_lines.push(format!(
                "    {}: Option<({types},)>,",
                fn_name_to_variant(&fd.name)
            ));
        }
        side_lines.push("}".to_string());
        let empty: Vec<String> = side_members
            .iter()
            .map(|fd| format!("{}: None", fn_name_to_variant(&fd.name)))
            .collect();
        side_lines.push(format!(
            "fn {side_fn}(side: &mut Option<Box<{side_name}>>) -> &mut {side_name} {{\n    side.get_or_insert_with(|| Box::new({side_name} {{ {} }}))\n}}",
            empty.join(", ")
        ));
        sections.push(side_lines.join("\n"));
    }

    // 1. Enum — one variant per member, payload = non-rc param types; a
    //    member whose params go to the side is a bare tag.
    let mut enum_lines = Vec::new();
    enum_lines.push("#[allow(non_camel_case_types)]".to_string());
    enum_lines.push(format!("enum {} {{", enum_name));
    for fd in group_fns {
        let variant = fn_name_to_variant(&fd.name);
        let param_types = state_types(fd);
        if param_types.is_empty() || on_side(fd) {
            enum_lines.push(format!("    {},", variant));
        } else {
            enum_lines.push(format!("    {}({}),", variant, param_types.join(", ")));
        }
    }
    enum_lines.push("}".to_string());
    sections.push(enum_lines.join("\n"));

    // 2. Trampoline fn — invariants are extra args, `&T` or a Copy value,
    //    in the first member's order.
    let rc_extra_params: String =
        mutual_rc_param_sig(group_fns[0], &rc_names, &copy_names, ctx, scope);
    let side_param = match has_side {
        true => format!(", mut {side_var}: Option<Box<{side_name}>>"),
        false => String::new(),
    };
    let mut tramp_lines = Vec::new();
    tramp_lines.push(format!(
        "fn {}(mut {}: {}{side_param}{}) -> {} {{",
        trampoline_name, state_name, enum_name, rc_extra_params, ret_type
    ));
    tramp_lines.push("    loop {".to_string());
    tramp_lines.push(format!("        {state_name} = match {state_name} {{"));
    for (fd, arm_body) in group_fns.iter().zip(&arm_bodies) {
        let variant = fn_name_to_variant(&fd.name);
        let param_bindings: Vec<String> = fd
            .params
            .iter()
            .filter(|(name, _)| !invariant_names.contains(name))
            .map(|(name, _)| explicit_parameter_pattern(name, true))
            .collect();
        let binding = if param_bindings.is_empty() || on_side(fd) {
            format!("{}::{}", enum_name, variant)
        } else {
            format!("{}::{}({})", enum_name, variant, param_bindings.join(", "))
        };
        tramp_lines.push(format!("            {} => {{", binding));
        // Every bounce that builds this tag filled the field just before.
        if !param_bindings.is_empty() && on_side(fd) {
            tramp_lines.push(format!(
                "                let Some(({},)) = {side_var}.as_mut().and_then(|side| side.{variant}.take()) else {{ unreachable!() }};",
                param_bindings.join(", ")
            ));
        }
        tramp_lines.push(arm_body.clone());
        tramp_lines.push("            }".to_string());
    }
    tramp_lines.push("        };".to_string());
    tramp_lines.push("    }".to_string());
    tramp_lines.push("}".to_string());
    sections.push(tramp_lines.join("\n"));

    // 3. Wrapper fns — borrow-by-default params, clone borrowed into the
    //    enum variant, pass the invariants as extra trampoline args in the
    //    trampoline's order (every member has each under the same name, not
    //    necessarily at the same place).
    let rc_extra_args: String = group_fns[0]
        .params
        .iter()
        .filter(|(name, _)| invariant_names.contains(name))
        .map(|(name, _)| match rc_names.contains(name) {
            true => format!(", &{}", aver_name_to_rust(name)),
            false => format!(", {}", aver_name_to_rust(name)),
        })
        .collect();
    for fd in group_fns {
        let fn_name = aver_name_to_rust(&fd.name);
        let variant = fn_name_to_variant(&fd.name);
        let by_value: Vec<bool> = (0..fd.params.len())
            .map(|i| mutual_param_by_value(ctx, fd.fn_id, i))
            .collect();
        let params = emit_resolved_fn_params(&fd.params, &by_value, ctx, scope);
        let variant_arg_names: Vec<String> = fd
            .params
            .iter()
            .enumerate()
            .filter(|(_, (name, _))| !invariant_names.contains(name))
            .map(|(i, (name, ty))| {
                let rust_name = aver_name_to_rust(name);
                if should_borrow_param(ty) && !by_value[i] {
                    format!("{}.clone()", rust_name)
                } else {
                    rust_name
                }
            })
            .collect();
        let variant_call = mutual_variant_value(
            &enum_name,
            &variant,
            &variant_arg_names,
            members[&fd.fn_id].side.as_deref(),
        );
        let mut wrapper = Vec::new();
        if let Some(desc) = &fd.desc {
            wrapper.push(format!("/// {}", desc));
        }
        wrapper.push(format!(
            "{}fn {}({}) -> {} {{",
            visibility, fn_name, params, ret_type
        ));
        let side_arg = match (has_side, on_side(fd)) {
            (false, _) => String::new(),
            (true, false) => ", None".to_string(),
            (true, true) => {
                wrapper.push(format!("    let mut {side_var} = None;"));
                format!(", {side_var}")
            }
        };
        wrapper.push(format!(
            "    {}({}{side_arg}{})",
            trampoline_name, variant_call, rc_extra_args
        ));
        wrapper.push("}".to_string());
        sections.push(wrapper.join("\n"));
    }

    Some(sections.join("\n\n"))
}

/// Build the invariants' extra params of the mutual trampoline signature
/// (`, x: &T, mut b: bool`), or empty when there are none: `&T` for an rc
/// invariant, the value for a Copy one.
fn mutual_rc_param_sig(
    fd: &crate::ir::hir::ResolvedFnDef,
    rc_names: &HashSet<String>,
    copy_names: &HashSet<String>,
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> String {
    let parts: Vec<String> = fd
        .params
        .iter()
        .filter_map(|(name, ty)| {
            let rust_type = super::types::type_to_rust_scoped(ty, ctx, scope);
            if rc_names.contains(name) {
                Some(format!(
                    "{}: &{rust_type}",
                    explicit_parameter_pattern(name, false)
                ))
            } else if copy_names.contains(name) {
                Some(format!(
                    "{}: {rust_type}",
                    explicit_parameter_pattern(name, true)
                ))
            } else {
                None
            }
        })
        .collect();
    if parts.is_empty() {
        String::new()
    } else {
        format!(", {}", parts.join(", "))
    }
}

/// A mutual tail-call wrapper's params: borrowed by default, by value where
/// `by_value` says so.
fn emit_resolved_fn_params(
    params: &[(String, crate::types::Type)],
    by_value: &[bool],
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> String {
    params
        .iter()
        .enumerate()
        .map(|(i, (name, ty))| {
            let rust_type = super::types::type_to_rust_scoped(ty, ctx, scope);
            if should_borrow_param(ty) && !by_value.get(i).copied().unwrap_or(false) {
                format!("{}: &{rust_type}", explicit_parameter_pattern(name, false))
            } else {
                format!("{}: {rust_type}", explicit_parameter_pattern(name, false))
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Emit one trampoline arm body from MIR: leads with
/// `cancel_checkpoint();`, walks the leading `Let` chain as plain `let`
/// statements, then renders the final expression in trampoline tail
/// position (member-`TailCall` → enum variant bounce, value → `return`).
fn emit_mir_trampoline_body(
    body: &Spanned<MirExpr>,
    members: &HashMap<crate::ir::FnId, MutualBounce>,
    enum_name: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let mut lines = Vec::new();
    lines.push("                crate::cancel_checkpoint();".to_string());

    let mut current = body;
    while let MirExpr::Let(spanned_let) = &current.node {
        let let_node = &spanned_let.node;
        lines.push(format!(
            "                {}",
            emit_mir_let_statement(let_node, ctx)?
        ));
        current = &let_node.body;
    }

    let tail = emit_mir_trampoline_tail_expr(current, members, enum_name, ctx)?;
    lines.push(format!("                {}", tail));
    Some(lines.join("\n"))
}

/// Render a MIR expression in trampoline tail position. A `TailCall` to
/// a group member becomes an enum-variant bounce (excluding rc args); a
/// `TailCall` to a non-member, or any base-case value, becomes a
/// `return`. `Match` / `IfThenElse` recurse (still tail position).
fn emit_mir_trampoline_tail_expr(
    expr: &Spanned<MirExpr>,
    members: &HashMap<crate::ir::FnId, MutualBounce>,
    enum_name: &str,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    match &expr.node {
        MirExpr::TailCall(spanned_tc) => {
            let tc = &spanned_tc.node;
            if let Some(bounce) = members.get(&tc.target) {
                // Bounce → enum variant for the TARGET member, excluding
                // the args at its invariant positions: the caller hands its
                // own copy of each on unchanged, and the trampoline already
                // holds it as an `&T` arg.
                let target_name = ctx.symbol_table.fn_entry(tc.target).key.name.clone();
                let variant = super::toplevel::fn_name_to_variant(&target_name);
                let mut arg_strs = Vec::new();
                for (a, invariant) in tc.args.iter().zip(&bounce.invariants) {
                    if *invariant {
                        continue;
                    }
                    arg_strs.push(mir_clone_arg(emit_mir_expr(a, ctx)?, &a.node, ctx));
                }
                Some(mutual_variant_value(
                    enum_name,
                    &variant,
                    &arg_strs,
                    bounce.side.as_deref(),
                ))
            } else {
                let name = ctx.symbol_table.fn_entry(tc.target).key.canonical();
                Some(format!(
                    "return {}",
                    emit_named_call_to(&name, Some(tc.target), &tc.args, ctx)?
                ))
            }
        }
        MirExpr::Match(spanned_match) => {
            emit_mir_match_with(&spanned_match.node, ctx, &|arm_body, ctx| {
                emit_mir_trampoline_tail_expr(arm_body, members, enum_name, ctx)
            })
        }
        MirExpr::IfThenElse(spanned_ite) => {
            let (cond, then_src, else_src) = mir_if_cond_and_branches(&spanned_ite.node, ctx)?;
            let t = emit_mir_trampoline_tail_expr(then_src, members, enum_name, ctx)?;
            let e = emit_mir_trampoline_tail_expr(else_src, members, enum_name, ctx)?;
            Some(format!("if {} {{ {} }} else {{ {} }}", cond, t, e))
        }
        // A `let` before a bounce (an argument bound first, see
        // `arg_order`) keeps its body in tail position.
        MirExpr::Let(spanned_let) => {
            let let_node = &spanned_let.node;
            let statement = emit_mir_let_statement(let_node, ctx)?;
            let tail = emit_mir_trampoline_tail_expr(&let_node.body, members, enum_name, ctx)?;
            Some(format!("{{ {statement} {tail} }}"))
        }
        _ => Some(format!("return {}", emit_mir_value_return(expr, ctx)?)),
    }
}

// ── MIR-side borrow / clone machinery ───────────────────────────────────
//
// Mirror of the HIR walker's skip-clone / `maybe_clone` /
// `clone_arg` / `borrow_arg` policy (emit_ctx.rs + expr.rs), keyed off
// `MirLocal` (slot + `last_use` + source `name`) instead of
// `ResolvedExpr::Resolved`. The covered arms route every arg /
// field / element / base through these so their output matches HIR
// byte-for-byte on the borrow decisions. When the walker has no
// `CodegenContext` (coverage path), the local-name lookups still
// work off the (empty) policy fields and degrade to the
// conservative `last_use ? move : clone` shape — which is fine
// because the coverage walk only inspects `Some` vs `None`.

/// Whether a nested expression contains a final read of `slot`. Such reads
/// may be emitted in an owning position, so a method receiver using the same
/// local must be detached before evaluating that expression.
fn mir_expr_contains_last_use_of_slot(expr: &MirExpr, slot: LocalId) -> bool {
    if let MirExpr::Local(local) = expr {
        return local.node.slot == slot && local.node.last_use;
    }

    let mut found = false;
    crate::ir::mir::optimize::bare_i64::visit_children(expr, &mut |child| {
        if !found && mir_expr_contains_last_use_of_slot(child, slot) {
            found = true;
        }
    });
    found
}

/// Whether borrowing call argument `arg_index` directly would overlap a move
/// from the same local while Rust evaluates a later argument. A computed
/// argument is bound to a local before the call (see `arg_order`), so the
/// later arguments are mostly variables and fields: only the variable itself
/// in a position the callee owns (`f(&x, x)`) moves it. A computed argument
/// left in place may move it at any last read in it.
fn mir_call_borrow_overlaps_later_move(
    arg_index: usize,
    args: &[Spanned<MirExpr>],
    borrow_mask: &[bool],
    ctx: &MirEmitCtx<'_>,
) -> bool {
    // A field of a local (`f(s.window, g(s))`) is borrowed in place too.
    let Some(local) = args
        .get(arg_index)
        .and_then(|arg| projection_root_local(&arg.node))
    else {
        return false;
    };
    let name = local.name.as_str();
    // None of these representations can be moved by a later owning use:
    // Copy values copy, borrowed / pass-through params clone their referent,
    // and a loop-carried param retains a hidden next-iteration use that makes
    // every visible owning position clone as well.
    if ctx.is_copy(name)
        || ctx.is_borrowed_param(name)
        || ctx.is_rc_wrapped(name)
        || ctx.is_loop_carried_param(name)
    {
        return false;
    }

    args.iter()
        .enumerate()
        .skip(arg_index + 1)
        .any(|(later_index, later)| match &later.node {
            MirExpr::Local(read) => {
                read.node.slot == local.slot
                    && read.node.last_use
                    && !borrow_mask.get(later_index).copied().unwrap_or(false)
            }
            // A field is borrowed in place or cloned; neither moves its base.
            MirExpr::Project(_) if projection_root_local(&later.node).is_some() => false,
            _ => mir_expr_contains_last_use_of_slot(&later.node, local.slot),
        })
}

/// The operand of a two-operand `Int` operation that is given up.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum GivenUp {
    Lhs,
    Rhs,
}

/// Which operand of `+ - *` or `Bits.and / or / xor` on `Int` the
/// operation takes by value: one Rust holds as an owned `AverInt` that
/// moves there, a local at its last use or a computed value. The owned forms
/// of `aver_rt::AverInt` (`add_owned`, `bit_xor_owned_rhs`, ...) then write
/// a large result into that operand's digits when nothing else holds them,
/// so `acc = Bits.xor(acc, x)` or `acc * 3` over megabyte numbers writes
/// `acc` in place instead of copying it into a new integer every step.
///
/// An operand that is one word (an `Int` literal, a machine word boxed)
/// is never large and is not given up: in `3 * acc` it is `acc`. The left
/// operand is preferred; the right one is given up only when the left one
/// does not read its variable: in `x + x` the left read borrows `x` while
/// the right one would move it.
fn int_operand_given_up(
    lhs: &Spanned<MirExpr>,
    rhs: &Spanned<MirExpr>,
    ctx: &MirEmitCtx<'_>,
) -> Option<GivenUp> {
    // A leaf of an `Int` tree's exact path is read from a borrow of the
    // value evaluated ahead (see `int_tree`), whatever the expression is.
    let moves = |expr: &Spanned<MirExpr>| {
        let facts = super::ownership::value_facts(&expr.node, ctx);
        facts.mode == super::ownership::RustValueMode::Owned
            && facts.can_move
            && !int_tree::is_hoisted(expr)
    };
    let one_word = |expr: &MirExpr| {
        matches!(expr, MirExpr::Box(_))
            || matches!(expr, MirExpr::Literal(lit) if matches!(lit.node, crate::ast::Literal::Int(_)))
    };
    if moves(lhs) && !one_word(&lhs.node) {
        return Some(GivenUp::Lhs);
    }
    let rhs_free = projection_root_local(&rhs.node)
        .is_none_or(|root| !super::arg_order::reads_slot(&lhs.node, root.slot));
    (moves(rhs) && !one_word(&rhs.node) && rhs_free).then_some(GivenUp::Rhs)
}

/// Detach an operand Rust holds borrowed while it evaluates later operands.
///
/// A method receiver (`x.add(&rhs)`, `c.ticks.max_ref(&rhs)`), a comparison
/// operand (`x < rhs`) or a `&x` builtin argument stays borrowed until the
/// whole operation runs. When a later operand moves the local at its last
/// read (`x < f(x)`, `c.ticks + reset(c).ticks`), the earlier read is not the
/// last one, so it takes its own value. A later operand that is the local
/// itself (`x + x`) is borrowed by the same operation and keeps the borrow.
fn detach_borrow_before_later_move(
    code: String,
    earlier: &Spanned<MirExpr>,
    later: &[&Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> String {
    let Some(local) = projection_root_local(&earlier.node) else {
        return code;
    };
    let overlaps = later.iter().any(|operand| {
        !matches!(&operand.node, MirExpr::Local(_))
            && mir_last_use_moves_slot(operand, local.slot, ctx)
    });
    if overlaps {
        materialize_owned(code, &earlier.node, ctx)
    } else {
        code
    }
}

/// Whether the last read of `slot` inside `expr` is emitted as a move.
///
/// Rendering the expression once as it is and once with that read marked as
/// not the last tells the two apart: a read that moves turns into a clone,
/// while a read that only borrows (`String.len(s)`, `c.to_lowercase()`)
/// renders the same either way. Anything that fails to render counts as a
/// move.
fn mir_last_use_moves_slot(expr: &Spanned<MirExpr>, slot: LocalId, ctx: &MirEmitCtx<'_>) -> bool {
    fn keep_slot(expr: &mut MirExpr, slot: LocalId) {
        if let MirExpr::Local(local) = expr {
            if local.node.slot == slot {
                local.node.last_use = false;
            }
            return;
        }
        crate::ir::mir::expr::walk_children_mut(expr, &mut |child| {
            keep_slot(&mut child.node, slot)
        });
    }
    if !mir_expr_contains_last_use_of_slot(&expr.node, slot) {
        return false;
    }
    let mut kept = expr.clone();
    keep_slot(&mut kept.node, slot);
    match (emit_mir_expr(expr, ctx), emit_mir_expr(&kept, ctx)) {
        (Some(moved), Some(kept)) => moved != kept,
        _ => true,
    }
}

/// Whether a cloned or computed `T.update` base must be bound before its
/// field values to keep the order the last-use facts assume.
///
/// Aver evaluates the base first; Rust evaluates `..base` last. A computed
/// base (a call, a nested literal) is bound first whatever it reads, so its
/// moves and effects happen where Aver has them. A base read from a local
/// (`s`, `s.window`) is bound first only when it is cloned (`cloned`) and a
/// field value moves that local at its last read, which would leave nothing
/// to clone.
fn update_base_runs_before_fields(
    update: &crate::ir::mir::MirRecordUpdate,
    cloned: bool,
    ctx: &MirEmitCtx<'_>,
) -> bool {
    let Some(root) = projection_root_local(&update.base.node) else {
        return true;
    };
    cloned
        && update
            .updates
            .iter()
            .any(|field| mir_last_use_moves_slot(&field.value, root.slot, ctx))
}

/// Compatibility name for an owning call/aggregate argument. Copy-field
/// elision, last-use moves and borrowed-value clones are all decided by the
/// shared ownership model.
fn mir_clone_arg(code: String, expr: &MirExpr, ctx: &MirEmitCtx<'_>) -> String {
    materialize_owned(code, expr, ctx)
}

/// The facts a call to `callee` is rendered by: none for a member of a
/// mutual tail-call group, whose trampoline wrapper takes every `Int` param
/// and gives its result as an `AverInt` whatever the analysis found, as the
/// rewrite reads it (`bare_i64_rewrite`, `RewriteCtx::callee_facts`).
fn callee_bare_facts(
    callee: crate::ir::FnId,
    codegen: &CodegenContext,
) -> Option<&crate::ir::mir::FnBareFacts> {
    if codegen.mutual_tco_members.contains(&callee) {
        return None;
    }
    codegen.bare_i64.for_fn(callee)
}

/// Emit a named user-function call of `callee` (`Call(Fn)` / a tail call
/// of another function). Mirror of HIR's
/// `emit_named_function_call`: per-arg `borrow_arg` (when the
/// callee's i-th param is borrowed-by-default `&T`) or `clone_arg`
/// (owned), and `resolve_module_call` head path-mangling.
///
/// `callee_borrow_mask` needs the full `CodegenContext`; on the
/// coverage path (`codegen == None`) there's no mask, so every arg
/// rides `clone_arg` (conservative — coverage only reads Some/None,
/// and the production parity gate never runs without a ctx).
///
/// With the callee's `FnId` the Int unboxing facts render each arg at the
/// call boundary: when the callee's i-th param is bare `i64`, the arg is
/// emitted as a raw `i64`.
fn emit_named_call_to(
    name: &str,
    callee: Option<crate::ir::FnId>,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    emit_named_call_with(name, callee, args, ctx, None)
}

/// [`emit_named_call_to`], or with `ret` the call of the callee's borrowing
/// version (see [`super::lent_result`]), where `ret` renders the args it
/// gives `Some` for.
#[allow(clippy::type_complexity)]
fn emit_named_call_with(
    name: &str,
    callee: Option<crate::ir::FnId>,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
    ret: Option<&dyn Fn(usize, &Spanned<MirExpr>) -> Option<String>>,
) -> Option<String> {
    let (borrow_mask, lent_mask) = match ctx.codegen {
        Some(cg) => (
            callee_borrow_mask(name, args.len(), cg),
            super::expr::callee_lent_option_mask(name, args.len(), cg),
        ),
        None => (vec![false; args.len()], vec![false; args.len()]),
    };
    // ETAP-2 SLICE 1: the call-arg representation BOUNDARY (the `from_i64` /
    // `to_i64` CONVERSION for a value whose representation differs from the
    // param's) is now an EXPLICIT `Box`/`Unbox` node the `bare_i64_rewrite`
    // pass inserted, lowered by `emit_mir_expr`. Codegen no longer decides
    // those conversions here. It still RENDERS a bare-param arg raw — that
    // is representation, not a boundary: a literal / bare leaf / bare
    // arithmetic tree at a `i64` param emits its native `i64` form
    // (`emit_bare_i64`), and an `Unbox`-wrapped boxed arg falls through to
    // `emit_mir_expr` (which lowers the `Unbox`).
    let callee_bare = callee.and_then(|id| ctx.codegen.and_then(|cg| callee_bare_facts(id, cg)));
    let mut arg_strs = Vec::with_capacity(args.len());
    for (i, a) in args.iter().enumerate() {
        if let Some(rendered) = ret.and_then(|ret| ret(i, a)) {
            arg_strs.push(rendered);
            continue;
        }
        if callee_bare.is_some_and(|f| f.param_is_bare(i)) {
            // Bare `i64` param: render the arg in its raw form. A raw leaf /
            // compound / literal renders via `emit_bare_i64`; anything else
            // (an `Unbox` node the rewrite inserted for a genuinely-boxed
            // arg) falls through to `emit_mir_expr`.
            let rendered = emit_bare_i64(a, ctx).or_else(|| emit_mir_expr(a, ctx));
            arg_strs.push(rendered?);
            continue;
        }
        let code = emit_mir_expr(a, ctx)?;
        let lent = lent_mask[i];
        let s = if lent && super::ownership::is_lent_option(&a.node, ctx) {
            // An `Option<&T>` goes on as it is.
            code
        } else if borrow_mask.get(i).copied().unwrap_or(false) {
            // Rust keeps this borrow live through evaluation of every later
            // argument. Detach it when a later argument moves the same local
            // (`f(&x, x)`), otherwise rustc rejects the valid Aver program
            // with E0505.
            let code = if mir_call_borrow_overlaps_later_move(i, args, &borrow_mask, ctx) {
                materialize_owned(code, &a.node, ctx)
            } else {
                code
            };
            let borrowed = mir_borrow_arg(code, &a.node, ctx);
            match lent {
                true => format!("({borrowed}).as_ref()"),
                false => borrowed,
            }
        } else {
            let rendered = mir_clone_arg(code.clone(), &a.node, ctx);
            super::perf_notes::owned_call_arg(&code, &rendered, &a.node, callee, i, ctx);
            rendered
        };
        arg_strs.push(s);
    }
    let head = exact_callee_head(callee).unwrap_or_else(|| named_call_head(name, ctx));
    let head = match in_lent_world()
        && ctx.codegen.is_some_and(|cg| {
            callee
                .or_else(|| super::expr::callee_fn_id(name, cg))
                .is_some_and(|id| cg.rust_dual_fns.contains(&id))
        }) {
        true => match head.rsplit_once("::") {
            Some((path, last)) => format!("{path}::{}", lent_name(last)),
            None => lent_name(&head),
        },
        false => head,
    };
    let head = match ret {
        Some(_) => match head.rsplit_once("::") {
            Some((path, last)) => format!("{path}::{}", super::lent_result::ret_name(last)),
            None => super::lent_result::ret_name(&head),
        },
        None => head,
    };
    Some(format!("{}({})", head, arg_strs.join(", ")))
}

thread_local! {
    /// Whether the body being emitted is the lent version of a traversal
    /// (see [`compute_dual_fns`]): there the params of `rust_lent_spines`
    /// are borrowed and a call of a function with two versions goes to its
    /// lent one. Everywhere else every function keeps its by-value ABI.
    static LENT_WORLD: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// While the by-value version of a function with two versions is
    /// emitted: how its root match hands a shared node to the lent version.
    static DELEGATE: std::cell::RefCell<Option<Delegate>> = const { std::cell::RefCell::new(None) };
}

/// See [`DELEGATE`].
pub(super) struct Delegate {
    pub fn_id: crate::ir::FnId,
    /// The lent version's name.
    pub head: String,
    /// Per param: its slot, its Rust name, and whether the lent version
    /// borrows it where this one takes it by value.
    pub params: Vec<(LocalId, String, bool)>,
    /// The root match of the body (by address), once the body is emitted.
    pub root: usize,
    /// Whether some arm handed a shared node to the lent version.
    pub used: bool,
}

pub(super) fn in_lent_world() -> bool {
    LENT_WORLD.with(|w| w.get())
}

/// Emits within the lent world, until dropped.
pub(super) struct LentWorld(bool);

impl LentWorld {
    pub(super) fn enter(on: bool) -> Self {
        LentWorld(LENT_WORLD.with(|w| w.replace(on)))
    }
}

impl Drop for LentWorld {
    fn drop(&mut self) {
        LENT_WORLD.with(|w| w.set(self.0));
    }
}

pub(super) fn set_delegate(d: Option<Delegate>) -> Option<Delegate> {
    DELEGATE.with(|c| std::mem::replace(&mut *c.borrow_mut(), d))
}

/// The name of the lent version of a function with two versions.
pub(super) fn lent_name(rust_name: &str) -> String {
    format!("__lent_{rust_name}")
}

/// The functions emitted in two versions: a traversal whose by-value ABI
/// takes some param of `rust_lent_spines` by value. The by-value version
/// keeps its name, its ABI and its body, so a match on a node it owns alone
/// still takes the node apart and builds in its memory; where the node
/// turns out shared (`try_take` fails), it hands the whole call to the lent
/// version, which borrows the tree all the way down instead of copying the
/// children out of the shared node. A by-value version whose body takes no
/// node apart is only a wrapper that lends its params to the lent version.
/// The lent version's calls of functions with two versions go to their lent
/// versions; every other call goes to the by-value ones.
pub(super) fn compute_dual_fns(ctx: &CodegenContext) -> HashSet<crate::ir::FnId> {
    let ids: BTreeMap<crate::ir::FnId, ()> = ctx
        .rust_lent_spines
        .iter()
        .map(|(id, _)| (*id, ()))
        .collect();
    let mut out = HashSet::new();
    for id in ids.keys() {
        if ctx.rust_word_spec.wrapped.contains(id) {
            continue;
        }
        let Some(resolved) = ctx.resolved_program.fn_by_id(*id) else {
            continue;
        };
        if super::toplevel::resolved_fn_has_self_tailcall(resolved) {
            continue;
        }
        let by_value = {
            let _w = LentWorld::enter(false);
            super::expr::param_borrow_mask(*id, resolved, ctx)
        };
        let lent = {
            let _w = LentWorld::enter(true);
            super::expr::param_borrow_mask(*id, resolved, ctx)
        };
        if by_value != lent {
            out.insert(*id);
        }
    }
    out
}

/// The call of the lent version a by-value version hands a shared node to,
/// for a match on `subject` (bound to `temp`), when `m` is the root match of
/// the body being emitted and its subject a param the lent version borrows.
fn delegate_call(m: &MirMatch, temp: &str) -> Option<String> {
    let MirExpr::Local(local) = &m.subject.node else {
        return None;
    };
    let slot = local.node.slot;
    DELEGATE.with(|c| {
        let mut d = c.borrow_mut();
        let d = d.as_mut()?;
        if d.root != m as *const MirMatch as usize {
            return None;
        }
        if !d.params.iter().any(|(s, _, lent)| *s == slot && *lent) {
            return None;
        }
        let args: Vec<String> = d
            .params
            .iter()
            .map(|(s, name, lent)| match (*s == slot, lent) {
                (true, _) => format!("&{temp}"),
                (false, true) => format!("&{name}"),
                (false, false) => name.clone(),
            })
            .collect();
        d.used = true;
        Some(format!("{}({})", d.head, args.join(", ")))
    })
}

thread_local! {
    /// While the exact body of a word-speculation entry is emitted: the
    /// functions it calls by their exact body, with that body's path.
    static EXACT_CALLEES: std::cell::RefCell<std::collections::BTreeMap<crate::ir::FnId, String>> =
        const { std::cell::RefCell::new(std::collections::BTreeMap::new()) };
}

/// The exact callees of the body being emitted, until dropped.
pub(super) struct ExactCallees;

impl ExactCallees {
    pub(super) fn set(callees: std::collections::BTreeMap<crate::ir::FnId, String>) -> Self {
        EXACT_CALLEES.with(|c| *c.borrow_mut() = callees);
        ExactCallees
    }
}

impl Drop for ExactCallees {
    fn drop(&mut self) {
        EXACT_CALLEES.with(|c| c.borrow_mut().clear());
    }
}

/// The path a call of `callee` is made by in the exact body being emitted,
/// when it calls that function's exact body.
fn exact_callee_head(callee: Option<crate::ir::FnId>) -> Option<String> {
    let id = callee?;
    EXACT_CALLEES.with(|c| c.borrow().get(&id).cloned())
}

/// The path a call of the function `name` is made by.
fn named_call_head(name: &str, ctx: &MirEmitCtx<'_>) -> String {
    match resolve_module_call(name, ctx.module_prefixes) {
        Some((prefix, suffix)) => format!(
            "{}::{}",
            module_prefix_to_rust_path(prefix),
            aver_name_to_rust(suffix)
        ),
        None => aver_name_to_rust(name),
    }
}

/// A call of a smart constructor of a carrier held as a raw `i64` on a
/// machine word: the word is checked against what that constructor's own
/// check admits (the carrier's bound only when it is the type's one
/// constructor) and becomes its field. Only a word outside it is boxed, for
/// the constructor to build its `Err`.
fn emit_carrier_ctor_on_word(
    name: &str,
    fn_id: crate::ir::FnId,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    use crate::ir::interval::Bound;
    let codegen = ctx.codegen?;
    let ctor = codegen.rust_i64_carrier_ctors.get(&fn_id)?;
    let (type_id, field, interval) = (&ctor.type_id, &ctor.field, &ctor.admits);
    let storage = super::carrier::storage_of(codegen, Some(*type_id))?;
    let ([arg], Bound::Finite(lo), Bound::Finite(hi)) = (args, interval.lo, interval.hi) else {
        return None;
    };
    let MirExpr::Box(word) = &arg.node else {
        return None;
    };
    let record = &ctx.symbol_table.type_entry(*type_id).key.name;
    if record_is_boxed(Some(*type_id), record, ctx) {
        return None;
    }
    let bound = |k: i128| match i64::try_from(k) {
        Ok(i64::MIN) => Some("i64::MIN".to_string()),
        Ok(k) => Some(format!("{k}i64")),
        Err(_) => None,
    };
    // A word whose own interval is inside what the check admits cannot fail
    // it (`FnBareFacts::proven_interval`: a `bare_i64::WordOp`, a carrier's
    // field, raw arithmetic over them): the carrier is built from it as it is.
    let proven = ctx.bare.proven_interval(&word.node).is_some_and(
        |iv| matches!((iv.lo, iv.hi), (Bound::Finite(a), Bound::Finite(b)) if lo <= a && b <= hi),
    );
    let (lo, hi) = (bound(lo)?, bound(hi)?);
    let word = emit_mir_expr(word, ctx)?;
    if proven {
        // The unreached arm only names the constructor's `Err` type.
        return Some(format!(
            "{{ let __word: i64 = {word}; if true {{ Ok({} {{ {}: {} }}) }} else {{ {}(aver_rt::AverInt::from_i64(__word)) }} }}",
            mir_record_rust_type(Some(*type_id), record, ctx),
            aver_name_to_rust(field),
            super::carrier::narrowed("__word", storage, false),
            named_call_head(name, ctx),
        ));
    }
    Some(format!(
        "{{ let __word: i64 = {word}; if ({lo}..={hi}).contains(&__word) {{ Ok({} {{ {}: {} }}) }} else {{ {}(aver_rt::AverInt::from_i64(__word)) }} }}",
        mir_record_rust_type(Some(*type_id), record, ctx),
        aver_name_to_rust(field),
        super::carrier::narrowed("__word", storage, false),
        named_call_head(name, ctx),
    ))
}

/// `lazy name(args)` (see `aver_rt::thin::Lazy`): the arguments computed
/// now, as owned values in nested pairs ending in `()` — a value holding
/// nodes of a recursive sum as it is, so that dropping a call never made
/// hands them over, any other in `aver_rt::thin::Kept` — and the call made
/// from them when the value is first looked at, with each one passed as the
/// callee's signature takes it.
///
/// With `knows`, the law of a `knowing`: the arguments are computed first,
/// the law's function of the givens says whether its `when` holds, and the
/// node keeps the value of the law's projection when it does; when it does
/// not, the call is made at once. A law `--trust-laws` let through unproved
/// is checked when the call is made.
fn emit_deferred_call(
    name: &str,
    callee: crate::ir::FnId,
    args: &[Spanned<MirExpr>],
    knows: Option<crate::codegen::knowing::Law<'_>>,
    codegen: &crate::codegen::CodegenContext,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    let resolved = codegen.resolved_program.fn_by_id(callee)?;
    let scope = codegen.symbol_table.fn_entry(callee).key.scope_str();
    // The thunk owns its arguments and calls the by-value version of a
    // function with two versions (see [`compute_dual_fns`]), so its ABI is
    // the by-value one, also in a lent version's body.
    let borrowed = {
        let _by_value = LentWorld::enter(false);
        callee_borrow_mask(name, args.len(), codegen)
    };
    let bare = callee_bare_facts(callee, codegen);
    let (mut values, mut pattern) = ("()".to_string(), "()".to_string());
    let mut passed = Vec::with_capacity(args.len());
    // With a law, each argument is computed into its own variable first.
    let arg_var = |i: usize| generated_ident(&format!("arg{i}"));
    let mut computed = Vec::new();
    for (i, arg) in args.iter().enumerate().rev() {
        let is_bare = bare.is_some_and(|f| f.param_is_bare(i));
        let mut value = match is_bare {
            true => emit_bare_i64(arg, ctx).or_else(|| emit_mir_expr(arg, ctx))?,
            false => mir_clone_arg(emit_mir_expr(arg, ctx)?, &arg.node, ctx),
        };
        if knows.is_some() {
            computed.push(format!("let {} = {value};", arg_var(i)));
            value = arg_var(i);
        }
        let held = !is_bare
            && resolved
                .params
                .get(i)
                .is_some_and(|(_, ty)| super::representation::hands_over(ty, codegen, scope));
        let (value, bound) = match held {
            true => (value, format!("a{i}")),
            false => (
                format!("aver_rt::thin::Kept({value})"),
                format!("aver_rt::thin::Kept(a{i})"),
            ),
        };
        values = format!("({value}, {values})");
        pattern = format!("({bound}, {pattern})");
        let lent = super::lent_option::is_lent(&codegen.rust_lent_options, callee, i);
        passed.push(match borrowed.get(i).copied().unwrap_or(false) {
            true if lent => format!("a{i}.as_ref()"),
            true => format!("&a{i}"),
            false => format!("a{i}"),
        });
    }
    passed.reverse();
    let head = match resolve_module_call(name, ctx.module_prefixes) {
        Some((prefix, suffix)) => format!(
            "{}::{}",
            module_prefix_to_rust_path(prefix),
            aver_name_to_rust(suffix)
        ),
        None => aver_name_to_rust(name),
    };
    let sum =
        super::types::type_to_rust_scoped(&resolved.return_type, codegen, ctx.current_module_scope);
    let call = format!("{head}({})", passed.join(", "));
    let Some(law) = knows else {
        return Some(format!("<{sum}>::deferred({values}, |{pattern}| {call})"));
    };
    computed.reverse();
    let kept = generated_ident("kept");
    let givens = law
        .given_args
        .iter()
        .map(|&i| match bare.is_some_and(|f| f.param_is_bare(i)) {
            true => format!("aver_rt::AverInt::from_i64({})", arg_var(i)),
            false => format!("{}.clone()", arg_var(i)),
        })
        .collect::<Vec<_>>()
        .join(", ");
    let eager = (0..args.len())
        .map(|i| match borrowed.get(i).copied().unwrap_or(false) {
            true if super::lent_option::is_lent(&codegen.rust_lent_options, callee, i) => {
                format!("{}.as_ref()", arg_var(i))
            }
            true => format!("&{}", arg_var(i)),
            false => arg_var(i),
        })
        .collect::<Vec<_>>()
        .join(", ");
    let (values, pattern, call) = match codegen.knowing_trusted.contains(&law.key) {
        false => (values, pattern, call),
        true => {
            let made = generated_ident("made");
            let projected = generated_ident("projected");
            let projection = super::knowing::fn_path(law.projection, codegen);
            let projection_name = codegen
                .symbol_table
                .fn_entry(law.projection)
                .key
                .canonical();
            // The projection is called by its by-value path.
            let by_value = LentWorld::enter(false);
            let of_made = match callee_borrow_mask(&projection_name, 1, codegen)[0] {
                true => format!("&{made}"),
                false => format!("{made}.clone()"),
            };
            drop(by_value);
            let holds =
                match callee_bare_facts(law.projection, codegen).is_some_and(|f| f.bare_return) {
                    true => format!("{projected} == {kept}"),
                    false => format!("aver_rt::AverInt::to_i64(&{projected}) == Some({kept})"),
                };
            (
                format!("(aver_rt::thin::Kept({kept}), {values})"),
                format!("(aver_rt::thin::Kept({kept}), {pattern})"),
                format!(
                    "{{ let {made} = {call}; let {projected} = {projection}({of_made}); if !({holds}) {{ panic!(\"law `{}` of module {} does not hold: it says `{}` of the call is {{}}, and it is {{:?}}\", {kept}, {projected}); }} {made} }}",
                    law.key,
                    law.scope
                        .clone()
                        .or_else(|| codegen.entry_module_name())
                        .unwrap_or_default(),
                    projection_name,
                ),
            )
        }
    };
    Some(format!(
        "{{ {} match {}({givens}) {{ Some({kept}) => <{sum}>::deferred_knowing({values}, |{pattern}| {call}, {}, {kept}), None => {head}({eager}) }} }}",
        computed.join(" "),
        super::knowing::helper_path(&law),
        super::knowing::projection_id(&law),
    ))
}

/// The recursive sums some `lazy f(…)` in the MIR returns, by backend type
/// key (see `CodegenContext::rust_lazy_sums`).
pub(super) fn compute_lazy_sums(ctx: &crate::codegen::CodegenContext) -> HashSet<String> {
    fn visit(expr: &MirExpr, ctx: &crate::codegen::CodegenContext, out: &mut HashSet<String>) {
        if let MirExpr::Call(call) = expr
            && call.lazy.is_deferred()
            && let MirCallee::Fn(callee) = call.node.callee
            && let Some(sum) = super::representation::deferred_sum(callee, ctx)
        {
            out.insert(crate::codegen::common::backend_type_def_key(ctx, sum));
        }
        crate::ir::mir::expr::walk_children(expr, &mut |child| visit(child, ctx, out));
    }
    let mut out = HashSet::new();
    for (_, mir_fn) in ctx.mir_program.iter().flat_map(|program| program.iter()) {
        visit(&mir_fn.body.node, ctx, &mut out);
    }
    out
}

/// Mirror of HIR's `borrow_arg`: emit an expression for passing to
/// a user fn whose param is `&T`. `code` is the already-emitted
/// text for `expr`.
fn mir_borrow_arg(code: String, expr: &MirExpr, ctx: &MirEmitCtx<'_>) -> String {
    materialize_borrowed(code, expr, ctx)
}

// ── Wave 3a: PURE builtin calls + deforestation intrinsics ──────────────
//
// Mirror of the HIR oracle `emit_builtin_call` / `emit_builtin_call_inner`
// (`builtins.rs`) for the ~88 PURE builtins (Result / Option / Int /
// Float / String / List / Map / Vector / Bool / Char). The
// EFFECTFUL families (Args / Console / Http / Disk / Env /
// Random / Tcp / Terminal / Time) are split off at the
// `Call(Builtin)` arm to `emit_mir_effectful_builtin_call` (Wave 3b,
// below) — they are NOT handled here.
//
// Each arm copies its HIR sibling's shape verbatim, substituting:
//   `emit_arg(i)`                  → `emit_mir_expr(&args[i], ctx)?`
//   `clone_arg(&args[i].node, …)`  → `mir_clone_arg(emit_mir_expr(…)?, …)`
//   `emit_str_arg_or_deref(…)`     → `mir_str_arg_or_deref(&args[i], ctx)?`
// then runs the `builtin_needs_str_conversion` `.into_aver()` post-step
// that `emit_builtin_call` applies (Int.mod, Int/Float.fromString; the
// String builtins build their `AverStr` directly). The byte-parity
// gate is the safety net: any arm whose output diverges from HIR blocks
// graduation and the fn falls back to HIR.

/// Mirror of HIR's `emit_str_arg_or_deref`: emit a string-accepting
/// argument (`String.contains` / `startsWith` / `endsWith`) as a bare
/// `"foo"` literal (no allocation) or, for any other expression, the
/// deref form `&*code`. Returns `None` when the inner expr can't emit.
fn mir_str_arg_or_deref(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let MirExpr::Literal(lit) = &expr.node
        && let crate::ast::Literal::Str(s) = &lit.node
    {
        return Some(format!("{:?}", s));
    }
    let code = emit_mir_expr(expr, ctx)?;
    Some(format!("&*{}", code))
}

/// The byte of a string literal one byte long (an ASCII character).
fn mir_one_byte_literal(expr: &Spanned<MirExpr>) -> Option<u8> {
    match &expr.node {
        MirExpr::Literal(lit) => match &lit.node {
            crate::ast::Literal::Str(s) => match s.as_bytes() {
                [byte] => Some(*byte),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

/// A search pattern for `str::contains` / `starts_with` / `ends_with` /
/// `split`: a literal of exactly one character becomes a `char` pattern,
/// which std serves with `memchr` instead of the substring searcher. Same
/// matches either way; anything else goes through [`mir_str_arg_or_deref`].
fn mir_str_pattern_arg(expr: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let MirExpr::Literal(lit) = &expr.node
        && let crate::ast::Literal::Str(s) = &lit.node
        && let mut chars = s.chars()
        && let (Some(c), None) = (chars.next(), chars.next())
    {
        return Some(format!("{:?}", c));
    }
    mir_str_arg_or_deref(expr, ctx)
}

/// Resolve a nested expression that is itself a `Call(Builtin(id))` to
/// its canonical dotted name + arg slice. MIR lowering wipes the
/// syntactic shape the HIR `ResolvedLeafOp` classifiers key off
/// (`Option.withDefault` / `Result.withDefault` / `Vector.get` over a
/// nested builtin), so the fusion recognizers
/// ([`try_emit_mir_fusion`]) re-match the pattern over this resolved
/// `(name, args)` form instead. Returns `None` for any non-`Call`, a
/// non-`Builtin` callee, or an out-of-range / unresolved `BuiltinId`
/// (the same defensive fallthrough the `Call(Builtin)` arm takes).
fn mir_builtin_call_parts<'a, 'c>(
    expr: &'a MirExpr,
    ctx: &MirEmitCtx<'c>,
) -> Option<(&'c str, &'a [Spanned<MirExpr>])> {
    let MirExpr::Call(spanned_call) = expr else {
        return None;
    };
    let call = &spanned_call.node;
    let MirCallee::Builtin(id) = &call.callee else {
        return None;
    };
    let name = ctx.mir_builtins.get(id.0 as usize)?.as_str();
    Some((name, &call.args))
}

/// Two MIR exprs that name the SAME source local. Used by the
/// `VectorSetOrDefaultSameVector` fusion's same-vector guard (HIR's
/// `default_expr.node != inner_args[0].node` check). Compares by slot,
/// not the whole `MirLocal`, because the two reads can carry different
/// `last_use` flags (the outer default read is typically the last use
/// of the slot, the inner `Vector.set` read is not) yet still denote
/// the same vector. Synthetic / unnamed locals never match.
fn mir_same_local(a: &MirExpr, b: &MirExpr) -> bool {
    match (local_of(a), local_of(b)) {
        (Some(la), Some(lb)) => la.slot == lb.slot,
        _ => false,
    }
}

/// Re-recognize the three codegen FUSIONS the HIR walker performs over
/// pre-lowering `ResolvedLeafOp` shapes but MIR lowering flattens into
/// nested builtin `Call`s. The HIR classifiers
/// (`classify_vector_set_or_default` / `classify_int_mod_or_default` /
/// `classify_list_index_get` in `ir::hir::classify`) match the
/// syntactic AST; here we re-match the equivalent `MirExpr::Call`
/// nesting and emit the EXACT fused Rust form the HIR `ResolvedLeafOp`
/// emitter (`emit_leaf_op_with_options`, `expr.rs`) produces, so the
/// byte-parity gate graduates these fns instead of falling back to the
/// (un-fused, slower) generic builtin emit. Returns `None` when the
/// outer call isn't one of the three fusion heads or the nested shape
/// doesn't match — the caller then emits the generic builtin form.
fn try_emit_mir_fusion(
    name: &str,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    match name {
        // Fusion #1: `Option.withDefault(Vector.set(v, i, x), v)` where
        // both `v` are the SAME local → in-place bounds-checked set.
        // HIR: `ResolvedLeafOp::VectorSetOrDefaultSameVector`.
        "Option.withDefault" if args.len() == 2 => {
            if let Some((set, name)) = ctx.taken_vector
                && set == &args[0].node as *const MirExpr as usize
            {
                return Some(name.to_string());
            }
            let (inner_name, inner_args) = mir_builtin_call_parts(&args[0].node, ctx)?;
            if inner_name != "Vector.set" || inner_args.len() != 3 {
                return None;
            }
            // Same-vector guard: the default arm (`args[1]`) must be the
            // same local, or the same field path of one local, as the
            // vector being set (`inner_args[0]`).
            let same_field =
                crate::ir::mir::field_moves::same_field_path(&args[1].node, &inner_args[0].node);
            if !same_field && !mir_same_local(&args[1].node, &inner_args[0].node) {
                return None;
            }
            // own_param self-keep collapse (the perf flagship): when the
            // set-target is an OWNED collection param (its `aliased_slots`
            // bit was cleared by `own_param` → in `ctx.owned_params`) and
            // the slot is dead after this fusion, MOVE it into `__vec`
            // instead of cloning. The fusion consumes the slot exactly
            // once (it returns either the mutated handle or the same
            // handle), so liveness is the OR of the two `v` occurrences'
            // `last_use` bits — the inner `Vector.set` read carries
            // `last_use=false` (the textually-last read is the default
            // arm), so without the OR we would wrongly clone and the
            // refcount-2 `Rc::make_mut` would deep-copy every iteration
            // (the O(n²) the VM/own_param fix already eliminated). This is
            // the exact mirror of own_param's `Option.withDefault` self-
            // keep shape + the VM fusion-collapse in `vm/compiler/mir.rs`.
            let set_local = local_of(&inner_args[0].node);
            let default_local = local_of(&args[1].node);
            // A field path is read once by this fusion; `field_moves`
            // records that read at the target and says whether it moves.
            let move_vec = match (set_local, default_local) {
                _ if same_field => projection_root_local(&inner_args[0].node)
                    .is_some_and(|root| projection_moves(&inner_args[0].node, root, ctx)),
                // An owned local (a `let`, or a param taken by value) named
                // only here moves in: either occurrence may be its last use.
                (Some(sv), Some(dv)) => {
                    super::ownership::root_is_owned(sv, ctx) && (sv.last_use || dv.last_use)
                }
                _ => false,
            };
            let vector = if move_vec {
                // Owned + dead-after: move (no `.clone()`) → in-place
                // `set_unchecked` on a refcount-1 `Rc`.
                emit_mir_expr(&inner_args[0], ctx)?
            } else {
                // HIR: vector via `clone_arg` (borrowed / not-proven-owned).
                super::perf_notes::owned_write_target(
                    emit_mir_expr(&inner_args[0], ctx)?,
                    &inner_args[0].node,
                    "Vector.set",
                    Some(&args[1].node),
                    ctx,
                )
            };
            let index = emit_mir_expr(&inner_args[1], ctx)?;
            let value = mir_clone_arg(
                emit_mir_expr(&inner_args[2], ctx)?,
                &inner_args[2].node,
                ctx,
            );
            let vector_temp = generated_ident("vec");
            let index_temp = generated_ident("idx");
            if move_vec {
                // The index and the value may read the Vector the set takes
                // (`Vector.set(v, i, f(v))`): they are computed before it
                // moves, as Aver computes every argument before the call.
                let value_temp = generated_ident("value");
                let usize_index = index_usize_of(&inner_args[1], &index, ctx);
                return Some(format!(
                    "{{ let {index_temp} = {usize_index}; let {value_temp} = {value}; let {vector_temp} = {vector}; match {index_temp} {{ Some({index_temp}) if {index_temp} < {vector_temp}.len() => {vector_temp}.set_unchecked({index_temp}, {value_temp}), _ => {vector_temp} }} }}"
                ));
            }
            let usize_index = index_usize_of(&inner_args[1], &index, ctx);
            Some(format!(
                "{{ let {vector_temp} = {vector}; match {usize_index} {{ Some({index_temp}) if {index_temp} < {vector_temp}.len() => {vector_temp}.set_unchecked({index_temp}, {value}), _ => {vector_temp} }} }}"
            ))
        }
        // Fusion #2: `Result.withDefault(Int.mod(a, b), default)` and the
        // parallel `Result.withDefault(Int.div(a, b), default)` → skip the
        // `Result` allocation. HIR:
        // `ResolvedLeafOp::IntModOrDefaultLiteral` /
        // `ResolvedLeafOp::IntDivOrDefaultLiteral`.
        "Result.withDefault" if args.len() == 2 => {
            let (inner_name, inner_args) = mir_builtin_call_parts(&args[0].node, ctx)?;
            // `Int.mod` fuses to `rem_euclid`; `Int.div` to `div_euclid`
            // (both Euclidean — see the emission below).
            let op = match inner_name {
                "Int.mod" => "rem_euclid",
                "Int.div" => "div",
                _ => return None,
            };
            if inner_args.len() != 2 {
                return None;
            }
            // The default arm must be a literal (HIR's
            // `classify_int_mod_or_default` requires a literal default).
            let MirExpr::Literal(default_lit) = &args[1].node else {
                return None;
            };
            let a = &inner_args[0];
            let b = &inner_args[1];
            let a_str = emit_mir_expr(a, ctx)?;
            let default = emit_literal(&default_lit.node);
            match op {
                // Euclidean division (partner of Euclidean `Int.mod`).
                // `AverInt::div_euclid` is `None` ONLY on a zero divisor
                // (the `i64::MIN / -1` edge promotes to `Big` over ℤ), so
                // `.unwrap_or(default)` yields the default exactly when the
                // divisor is zero — matching the VM.
                "div" => {
                    let b_str = emit_mir_expr(b, ctx)?;
                    Some(format!(
                        "({}).div_euclid(&({})).unwrap_or({})",
                        a_str, b_str, default
                    ))
                }
                // `rem_euclid` is total except on a zero divisor, so a
                // non-zero literal divisor can skip the runtime zero check —
                // the `.unwrap()` is total there (divisor proven non-zero).
                _ => {
                    if let MirExpr::Literal(b_lit) = &b.node
                        && let crate::ast::Literal::Int(n) = &b_lit.node
                        && *n != 0
                    {
                        let b_str = emit_literal(&crate::ast::Literal::Int(*n));
                        Some(format!("({}).rem_euclid(&({})).unwrap()", a_str, b_str))
                    } else {
                        // The generated temporary owns the divisor so the zero and remainder
                        // branches can share it. Preserve an outer local that
                        // remains live after this fused expression (notably a
                        // loop-carried TCO parameter) instead of moving it
                        // into the temporary. The unfused `Int.mod` path only
                        // borrows its divisor, so the fusion owes the source
                        // program the same ownership behaviour.
                        let b_str = mir_clone_arg(emit_mir_expr(b, ctx)?, &b.node, ctx);
                        let divisor = generated_ident("b");
                        Some(format!(
                            "{{ let {divisor} = {b_str}; if {divisor}.is_zero() {{ {default} }} else {{ ({a_str}).rem_euclid(&{divisor}).unwrap() }} }}"
                        ))
                    }
                }
            }
        }
        // Fusion #3: `Vector.get(Vector.fromList(list), index)` → index
        // the materialized `Vec` directly, skipping the intermediate
        // `AverVector::from_vec` (an extra `Rc::new`). HIR:
        // `ResolvedLeafOp::ListIndexGet`.
        "Vector.get" if args.len() == 2 => {
            let (inner_name, inner_args) = mir_builtin_call_parts(&args[0].node, ctx)?;
            if inner_name != "Vector.fromList" || inner_args.len() != 1 {
                return None;
            }
            let list = emit_mir_expr(&inner_args[0], ctx)?;
            let index = emit_mir_expr(&args[1], ctx)?;
            let index_temp = generated_ident("i");
            // Index lookup in place: out-of-`usize` index → `None` (matches
            // the unfused `Vector.get`). A `List<Int>` gives its element by
            // value.
            let cloned = if type_is_int_list(inner_args[0].ty()) {
                ""
            } else {
                ".cloned()"
            };
            let usize_index = index_usize_of(&args[1], &index, ctx);
            Some(format!(
                "{usize_index}.and_then(|{index_temp}| ({list}).get({index_temp}){cloned})"
            ))
        }
        _ => None,
    }
}

/// Whether `e` costs so little that evaluating it where Rust would skip it
/// is cheaper than the branch that skips it: literals, locals, field reads,
/// arithmetic and comparisons on `Int`, `Float` and `Bool` (no division, no
/// structural `==` on anything else), a list's length (kept in its node),
/// `let`s of such, and `Bool.and` / `Bool.or` / `Bool.not` of such, within
/// `budget` nodes.
fn cheap_bool_operand(e: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>, budget: &mut u32) -> bool {
    use crate::ast::{BinOp, Type};
    if *budget == 0 {
        return false;
    }
    *budget -= 1;
    let scalar =
        |x: &Spanned<MirExpr>| matches!(x.ty(), Some(Type::Int | Type::Float | Type::Bool));
    match &e.node {
        MirExpr::Literal(_) | MirExpr::Local(_) => true,
        MirExpr::Let(l) => {
            cheap_bool_operand(&l.node.value, ctx, budget)
                && cheap_bool_operand(&l.node.body, ctx, budget)
        }
        MirExpr::Project(p) => cheap_bool_operand(&p.node.base, ctx, budget),
        MirExpr::Neg(x) | MirExpr::Box(x) | MirExpr::Unbox(x) => cheap_bool_operand(x, ctx, budget),
        MirExpr::BinOp(b) => {
            !matches!(b.node.op, BinOp::Div)
                && scalar(&b.node.lhs)
                && scalar(&b.node.rhs)
                && cheap_bool_operand(&b.node.lhs, ctx, budget)
                && cheap_bool_operand(&b.node.rhs, ctx, budget)
        }
        MirExpr::Call(call) => {
            let MirCallee::Builtin(id) = call.node.callee else {
                return false;
            };
            matches!(
                ctx.mir_builtins.get(id.0 as usize).map(String::as_str),
                Some("Bool.and" | "Bool.or" | "Bool.not" | "List.len")
            ) && call
                .node
                .args
                .iter()
                .all(|a| cheap_bool_operand(a, ctx, budget))
        }
        _ => false,
    }
}

/// Emit a PURE builtin call from MIR, byte-identical to the HIR
/// oracle's `emit_builtin_call` (minus the effectful / replay / policy
/// branches, which never reach here). Returns `None` for any builtin
/// the oracle doesn't cover here (→ HIR fallback). `name` is already
/// known non-effectful (the `Call(Builtin)` arm gated it).
fn emit_mir_builtin_call(
    name: &str,
    args: &[Spanned<MirExpr>],
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    // FUSIONS first: the HIR walker recognizes these
    // `Option.withDefault` / `Result.withDefault` / `Vector.get` over a
    // nested builtin shapes PRE-lowering and emits a fused form. MIR
    // lowering flattens the shape, so re-recognize it here before the
    // generic per-builtin arms below produce the un-fused (slower)
    // output. Anything that doesn't match falls through to the generic
    // emit, byte-identical to HIR's non-fused path.
    if let Some(fused) = try_emit_mir_fusion(name, args, ctx) {
        return Some(fused);
    }

    // An empty collection operand names its element type; see
    // `mir_typed_empty_literal`.
    let collection_op = ["List.", "Map.", "Vector."]
        .iter()
        .any(|namespace| name.starts_with(namespace));
    let emit_operand = |arg: &Spanned<MirExpr>| {
        collection_op
            .then(|| mir_typed_empty_literal(arg, ctx))
            .flatten()
            .or_else(|| emit_mir_expr(arg, ctx))
    };
    // `emit_arg(i)`: raw emit (HIR's `emit_expr(&args[i].node, …)`). A
    // raw argument is often a receiver or a `&` borrow that lives until the
    // builtin runs, so it is detached when a later argument moves it.
    macro_rules! arg {
        ($i:expr) => {{
            let later: Vec<&Spanned<MirExpr>> = args.iter().skip($i + 1).collect();
            detach_borrow_before_later_move(emit_operand(&args[$i])?, &args[$i], &later, ctx)
        }};
    }
    // `clone_arg(&args[i].node, …)`: owning clone.
    macro_rules! clone {
        ($i:expr) => {
            mir_clone_arg(emit_operand(&args[$i])?, &args[$i].node, ctx)
        };
    }
    // The collection a write takes, owned (see `perf_notes`).
    macro_rules! target {
        ($write:expr) => {
            super::perf_notes::owned_write_target(
                emit_operand(&args[0])?,
                &args[0].node,
                $write,
                None,
                ctx,
            )
        };
    }

    // The fallback of a `withDefault` or a `fromOption` goes in a closure
    // when it may run only when the value is missing (see
    // `MirProgram::fallback_runs_only_when_missing`), and so does a quiet
    // fallback the owned form copies, such as a lent value: the copy is
    // made only when it is the result.
    let lazy_fallback = || {
        ctx.codegen
            .and_then(|codegen| codegen.mir_program.as_ref())
            .zip(args.get(1))
            .is_some_and(|(program, fallback)| {
                program.fallback_runs_only_when_missing(&fallback.node)
                    || (!program.fallback_has_effect(&fallback.node)
                        && emit_operand(fallback).is_some_and(|raw| {
                            mir_clone_arg(raw.clone(), &fallback.node, ctx) != raw
                        }))
            })
    };

    let result = match name {
        // ---- Result ----
        "Result.Ok" => format!("Ok({})", clone!(0)),
        "Result.Err" => format!("Err({})", clone!(0)),
        "Result.withDefault" if lazy_fallback() => {
            format!("{}.unwrap_or_else(|_| {})", clone!(0), clone!(1))
        }
        "Result.withDefault" => format!("{}.unwrap_or({})", clone!(0), clone!(1)),

        // ---- Option ----
        "Option.Some" => format!("Some({})", clone!(0)),
        "Option.withDefault" if lazy_fallback() => {
            format!("{}.unwrap_or_else(|| {})", clone!(0), clone!(1))
        }
        "Option.withDefault" => format!("{}.unwrap_or({})", clone!(0), clone!(1)),
        "Result.fromOption" if lazy_fallback() => {
            format!("{}.ok_or_else(|| {})", clone!(0), clone!(1))
        }
        "Result.fromOption" => format!("{}.ok_or({})", clone!(0), clone!(1)),

        // ---- Int ----
        // `AverInt::abs` promotes `|i64::MIN|` to `Big` (no wrap/panic).
        "Int.abs" => format!("{}.abs()", arg!(0)),
        // Read where the value lies; the hash is always an inline `Int`.
        "Int.sampleHash" => format!("({}).sample_hash_int()", arg!(0)),
        // Float→Int truncation MUST funnel through `from_f64_trunc` (NOT
        // `from_i64(f as i64)`, which saturates a huge finite float to
        // `i64::MAX`). Mirrors the VM's `float_to_aver_int`.
        "Int.fromFloat" => format!("aver_rt::AverInt::from_f64_trunc({})", arg!(0)),
        "Int.fromString" => {
            // Match the VM's Err message BYTE-FOR-BYTE: `Int.fromString`
            // in `src/types/int.rs` returns `Cannot parse '{input}' as
            // Int`, not rustc's native `parse` error ("invalid digit
            // found in string"). A program that reads the `Result.Err`
            // string (and verify cases asserting it) must see identical
            // bytes on rust and the VM. Bind a *reference* to the input
            // (parse + the message both borrow), so a non-trivial arg
            // expr is evaluated once and the original owned value stays
            // available to surrounding code. `AverInt::from_str` parses
            // arbitrary-length integers (the no-wrap guarantee).
            let s = arg!(0);
            let input = generated_ident("s");
            format!(
                "{{ let {input} = &({s}); {input}.parse::<aver_rt::AverInt>().map_err(|_| format!(\"Cannot parse '{{}}' as Int\", {input})) }}"
            )
        }
        // `AverInt` has no by-value `Ord::min`/`max`; use the borrowing
        // `min_ref`/`max_ref` (which keep the small-int clone cheap).
        "Int.min" => format!("{}.min_ref(&{})", arg!(0), arg!(1)),
        "Int.max" => format!("{}.max_ref(&{})", arg!(0), arg!(1)),
        "Int.mod" => {
            let a = arg!(0);
            let b = arg!(1);
            let result = generated_ident("r");
            // Euclidean remainder over ℤ. `rem_euclid` returns `None` only
            // on a zero divisor; the error string is verbatim from the VM
            // (`src/types/int.rs`) so the boxed `Result.Err` is
            // byte-identical across backends.
            format!(
                "match ({a}).rem_euclid(&({b})) {{ Some({result}) => Ok({result}), None => Err(\"division by zero\".to_string()) }}"
            )
        }
        "Int.div" => {
            let a = arg!(0);
            let b = arg!(1);
            let result = generated_ident("q");
            // Euclidean division over ℤ (partner of Euclidean `Int.mod`).
            // `div_euclid` is `None` ONLY for a zero divisor — the
            // `i64::MIN / -1` "overflow" edge promotes to `Big` (it is just
            // `i64::MAX + 1`), so the VM's old "division overflow" branch is
            // DEAD here (VM agrees: both are ℤ now). Keep the
            // "division by zero" string byte-identical to the VM.
            format!(
                "match ({a}).div_euclid(&({b})) {{ Some({result}) => Ok({result}), None => Err(\"division by zero\".to_string()) }}"
            )
        }
        "Int.toBigEndian" | "Int.toLittleEndian" => {
            let value = arg!(0);
            let width = arg!(1);
            let helper = if name == "Int.toBigEndian" {
                "int_to_big_endian"
            } else {
                "int_to_little_endian"
            };
            let encoded = generated_ident("bytes");
            let carrier = if ctx
                .codegen
                .is_some_and(|codegen| super::uses_packed_u8(codegen, "Bytes"))
            {
                format!("aver_rt::AverPackedU8::from_vec({encoded})")
            } else {
                format!(
                    "aver_rt::AverIntList::from_packed(aver_rt::AverPackedU8::from_vec({encoded}))"
                )
            };
            format!(
                "aver_rt::{helper}(&({value}), &({width})).map(|{encoded}| crate::aver_generated::bytes::Bytes {{ values: {carrier} }}).map_err(aver_rt::AverStr::from)"
            )
        }
        "Int.fromBigEndian" | "Int.fromLittleEndian" => {
            let bytes = arg!(0);
            let helper = if name == "Int.fromBigEndian" {
                "int_from_big_endian"
            } else {
                "int_from_little_endian"
            };
            if ctx
                .codegen
                .is_some_and(|codegen| super::uses_packed_u8(codegen, "Bytes"))
            {
                format!("aver_rt::{helper}(({bytes}).values.as_slice())")
            } else {
                let bytes_temp = generated_ident("bytes");
                format!(
                    "{{ let {bytes_temp} = ({bytes}).values.clone().into_packed().expect(\"Bytes invariant violated\"); aver_rt::{helper}({bytes_temp}.as_slice()) }}"
                )
            }
        }

        // ---- Float ----
        "Float.abs" => format!("{}.abs()", arg!(0)),
        // The VM applies `float_to_aver_int(f.round())` etc. — round/floor/
        // ceil the f64, then truncate into ℤ via `from_f64_trunc` (NOT
        // `as i64`, which saturates huge finite floats to `i64::MAX`).
        "Float.round" => format!("aver_rt::AverInt::from_f64_trunc({}.round())", arg!(0)),
        "Float.floor" => format!("aver_rt::AverInt::from_f64_trunc({}.floor())", arg!(0)),
        "Float.ceil" => format!("aver_rt::AverInt::from_f64_trunc({}.ceil())", arg!(0)),
        "Float.fromString" => {
            // Match the VM's Err message BYTE-FOR-BYTE: `Float.fromString`
            // in `src/types/float.rs` returns `Cannot parse '{input}' as
            // Float`, not rustc's native `parse` error.
            let s = arg!(0);
            let input = generated_ident("s");
            format!(
                "{{ let {input} = &({s}); {input}.parse::<f64>().map_err(|_| format!(\"Cannot parse '{{}}' as Float\", {input})) }}"
            )
        }
        "Float.sqrt" => format!("{}.sqrt()", arg!(0)),
        "Float.pow" => format!("{}.powf({})", arg!(0), arg!(1)),
        "Float.min" => format!("{}.min({})", arg!(0), arg!(1)),
        "Float.max" => format!("{}.max({})", arg!(0), arg!(1)),
        "Float.sin" => format!("{}.sin()", arg!(0)),
        "Float.cos" => format!("{}.cos()", arg!(0)),
        "Float.atan2" => format!("{}.atan2({})", arg!(0), arg!(1)),
        "Float.pi" => "std::f64::consts::PI".to_string(),
        // The arg is now `AverInt`; `to_f64` saturates huge magnitudes to
        // `±∞` (never `NaN`), mirroring the VM's `AverInt::to_f64`.
        "Float.fromInt" => format!("{}.to_f64()", arg!(0)),
        // The binary64 pattern read as an unsigned Int, and back from the
        // lowest 64 bits of any Int (`Bits.low(b, 64)`), as the VM does.
        "Float.toBits" => format!("aver_rt::AverInt::from_u64(({}).to_bits())", arg!(0)),
        "Float.fromBits" => format!("f64::from_bits(({}).low_u64())", arg!(0)),

        // ---- String ----
        // `AverInt: Display` renders Small and Big byte-identically to the
        // VM's `Value::Int` formatting.
        "String.fromInt" | "String.fromFloat" => {
            format!("aver_rt::display_str(&({}))", arg!(0))
        }
        "String.fromBool" => format!("aver_rt::bool_str({})", arg!(0)),
        "String.charAt" => {
            let s = arg!(0);
            let idx = arg!(1);
            let index = generated_ident("i");
            // Index lookup: an out-of-`usize` index is out of range → `None`
            // (charAt already returns `Option<String>`), never a wrapped
            // index. `to_usize()` is the checked conversion.
            format!(
                "({idx}).to_usize().and_then(|{index}| {s}.chars().nth({index})).map(aver_rt::char_str)"
            )
        }
        // Producer: wrap the `usize` length in `AverInt`.
        "String.len" => format!(
            "aver_rt::AverInt::from_i64({}.chars().count() as i64)",
            arg!(0)
        ),
        "String.slice" => {
            let s = arg!(0);
            let from = arg!(1);
            let to = arg!(2);
            // `string_slice` clamps internally (`from.max(0)`, end past the
            // length saturates) and takes `i64` bounds. A Big bound is out of
            // any string's range, so saturate it sign-aware to `i64::MIN`/
            // `i64::MAX` (`aver_int_clamp_i64`): a huge positive clamps to the
            // string end, a huge negative clamps to 0 — behaviorally identical
            // to the VM.
            format!(
                "aver_rt::string_slice_part(&{}, crate::aver_int_clamp_i64(&{}), crate::aver_int_clamp_i64(&{}))",
                s, from, to
            )
        }
        "String.contains" => {
            let s = arg!(0);
            let sub = mir_str_pattern_arg(&args[1], ctx)?;
            format!("{}.contains({})", s, sub)
        }
        "String.startsWith" => {
            let s = arg!(0);
            let prefix = mir_str_pattern_arg(&args[1], ctx)?;
            format!("{}.starts_with({})", s, prefix)
        }
        "String.endsWith" => {
            let s = arg!(0);
            let suffix = mir_str_pattern_arg(&args[1], ctx)?;
            format!("{}.ends_with({})", s, suffix)
        }
        "String.trim" => format!("aver_rt::string_trim(&{})", arg!(0)),
        "String.toUpper" => format!("aver_rt::string_case(&{}, true)", arg!(0)),
        "String.toLower" => format!("aver_rt::string_case(&{}, false)", arg!(0)),
        "String.split" => {
            let s = arg!(0);
            // A separator of one byte is looked for a word at a time.
            match mir_one_byte_literal(&args[1]) {
                Some(byte) => format!("aver_rt::string_split_byte(&{s}, {byte}u8)"),
                None => format!(
                    "aver_rt::AverList::from_items({}.split({}).map(aver_rt::AverStr::from))",
                    s,
                    mir_str_pattern_arg(&args[1], ctx)?
                ),
            }
        }
        "String.join" => {
            let parts = arg!(0);
            let delim = arg!(1);
            format!("aver_rt::string_join(&{}, &{})", parts, delim)
        }
        "String.replace" => {
            let s = arg!(0);
            let from = arg!(1);
            let to = arg!(2);
            format!("aver_rt::string_replace(&{}, &{}, &{})", s, from, to)
        }
        "String.chars" => format!("aver_rt::string_chars(&{})", arg!(0)),
        "String.byteLength" => {
            format!("aver_rt::AverInt::from_i64({}.len() as i64)", arg!(0))
        }
        // `String` already stores valid UTF-8. Encoding therefore copies its
        // bytes exactly once into the proof-selected Bytes carrier; it never
        // walks Unicode scalar values or inflates octets into `AverInt`s.
        "String.toUtf8" => {
            let text = arg!(0);
            if ctx
                .codegen
                .is_some_and(|codegen| super::uses_packed_u8(codegen, "Bytes"))
            {
                format!(
                    "crate::aver_generated::bytes::Bytes {{ values: aver_rt::AverPackedU8::from_vec(({text}).as_bytes().to_vec()) }}"
                )
            } else {
                format!(
                    "crate::aver_generated::bytes::Bytes {{ values: aver_rt::AverIntList::from_packed(aver_rt::AverPackedU8::from_vec(({text}).as_bytes().to_vec())) }}"
                )
            }
        }
        // Validate directly over packed storage. The normal proof-selected
        // path borrows the byte slice (no intermediate Vec); the fallback
        // clones its hybrid carrier cheaply when it is packed and validates a
        // wide carrier once before decoding.
        "String.fromUtf8" => {
            let bytes = arg!(0);
            if ctx
                .codegen
                .is_some_and(|codegen| super::uses_packed_u8(codegen, "Bytes"))
            {
                format!(
                    "std::str::from_utf8(({bytes}).values.as_slice()).map(aver_rt::AverStr::from).map_err(|_| aver_rt::AverStr::from(\"invalid UTF-8\"))"
                )
            } else {
                let bytes_temp = generated_ident("bytes");
                format!(
                    "{{ let {bytes_temp} = ({bytes}).values.clone().into_packed().expect(\"Bytes invariant violated\"); std::str::from_utf8({bytes_temp}.as_slice()).map(aver_rt::AverStr::from).map_err(|_| aver_rt::AverStr::from(\"invalid UTF-8\")) }}"
                )
            }
        }

        // ---- List ----
        "List.len" => {
            if let MirExpr::List(items) = &args[0].node
                && items.is_empty()
            {
                "aver_rt::AverInt::from_i64(0)".to_string()
            } else {
                // Producer: wrap the `usize` length in `AverInt`. A packed
                // carrier's field is counted where it lies, not through the
                // `List<Int>` view it would otherwise be made into.
                let list = arg!(0);
                let list = packed_field_read(&list).unwrap_or(&list);
                format!("aver_rt::AverInt::from_i64({list}.len() as i64)")
            }
        }
        "List.prepend" => {
            let list_type = if type_is_int_list(args[1].ty()) {
                "aver_rt::AverIntList"
            } else {
                "aver_rt::AverList"
            };
            // A list handed over (its last read, or a computed one) goes into
            // the node as it is; any other is borrowed, and the node counts
            // its one copy.
            let head = clone!(0);
            let list = emit_operand(&args[1])?;
            if ctx.list_slot == Some(args.as_ptr() as usize) {
                let list = super::ownership::materialize_owned(list, &args[1].node, ctx);
                let slot = generated_ident("list_slot");
                return Some(format!("{slot}.prepend({head}, {list})"));
            }
            let owned = super::ownership::moves_when_owned(&args[1].node, ctx);
            // A word onto a list of `Int`s it hands over: no `AverInt` for an
            // octet the list keeps as a byte.
            if owned
                && list_type == "aver_rt::AverIntList"
                && let MirExpr::Box(word) = &args[0].node
                && ctx.bare.length_interval(&word.node).is_none()
                && let Some(word) = emit_mir_expr(word, ctx)
            {
                return Some(format!("{list_type}::prepend_word_owned({word}, {list})"));
            }
            match owned {
                true => format!("{list_type}::prepend_owned({head}, {list})"),
                false => format!(
                    "{list_type}::prepend({head}, {})",
                    mir_borrow_arg(list, &args[1].node, ctx)
                ),
            }
        }
        "List.take" => {
            let list = arg!(0);
            let count = emit_list_count(&args[1], arg!(1), ctx);
            let count_temp = generated_ident("n");
            let list_temp = generated_ident("xs");
            // `clamp_list_count` is the same clamp the VM and the interpreter
            // apply: a negative count takes nothing, a count past `usize`
            // takes everything. Reading `to_usize().unwrap_or(usize::MAX)`
            // straight had those two backwards, so a negative count took the
            // whole list here and nothing everywhere else. The list is read
            // before the count, in source order: ownership decided which of
            // them makes the last read of a variable both use.
            if let Some(carrier) = packed_field_read(&list) {
                // A packed carrier's field is cut where it lies, as in
                // `List.drop`.
                format!(
                    "{{ let {list_temp} = &{carrier}; let {count_temp} = {count}; aver_rt::AverIntList::from_packed({list_temp}.take_first({count_temp})) }}"
                )
            } else if type_is_int_list(args[0].ty()) {
                format!(
                    "{{ let {list_temp} = &({list}); let {count_temp} = {count}; {list_temp}.take_first({count_temp}) }}"
                )
            } else {
                format!(
                    "{{ let {list_temp} = &({list}); let {count_temp} = {count}; aver_rt::AverList::from_items_len({list_temp}.len().min({count_temp}), {list_temp}.iter().cloned()) }}"
                )
            }
        }
        "List.drop" => {
            let list = arg!(0);
            let count = emit_list_count(&args[1], arg!(1), ctx);
            let count_temp = generated_ident("n");
            let list_temp = generated_ident("xs");
            // `drop_first` shares the body and advances the offset, so the
            // step costs what it steps over rather than what is left behind.
            // The list is read before the count, as in `List.take`. A packed
            // carrier's field steps where it lies: the view shares its body,
            // so it is not first made into a `List<Int>` view of its own.
            if let Some(carrier) = packed_field_read(&list) {
                return Some(format!(
                    "{{ let {list_temp} = &{carrier}; let {count_temp} = {count}; aver_rt::AverIntList::from_packed({list_temp}.drop_first({count_temp})) }}"
                ));
            }
            format!(
                "{{ let {list_temp} = &({list}); let {count_temp} = {count}; {list_temp}.drop_first({count_temp}) }}"
            )
        }
        "List.concat" => {
            // A `List<Int>` handed over (its last read, or a computed one)
            // can grow in place: an accumulator joined with a chunk per step
            // copies the chunk, not the whole accumulator.
            if type_is_int_list(args[0].ty())
                && super::ownership::moves_when_owned(&args[0].node, ctx)
            {
                let left = emit_operand(&args[0])?;
                let right = mir_borrow_arg(emit_operand(&args[1])?, &args[1].node, ctx);
                return Some(format!(
                    "aver_rt::AverIntList::concat_owned({left}, {right})"
                ));
            }
            let list_type = if type_is_int_list(args[0].ty()) {
                "aver_rt::AverIntList"
            } else {
                "aver_rt::AverList"
            };
            format!("{list_type}::concat(&{}, &{})", clone!(0), clone!(1))
        }
        "List.reverse" => match super::ownership::moves_when_owned(&args[0].node, ctx) {
            true => format!("({}).reverse_owned()", emit_operand(&args[0])?),
            false => format!("{}.reverse()", arg!(0)),
        },
        "List.contains" => {
            let list = arg!(0);
            let item = arg!(1);
            format!("{}.contains(&{})", list, item)
        }
        "List.zip" => {
            let a = arg!(0);
            let b = arg!(1);
            // Both lists are read twice, for the length and the items, so
            // the pairs go straight into a block of the shorter length.
            let left = generated_ident("left");
            let right = generated_ident("right");
            let a_iter = if type_is_int_list(args[0].ty()) {
                format!("{left}.iter_cloned()")
            } else {
                format!("{left}.iter().cloned()")
            };
            let b_iter = if type_is_int_list(args[1].ty()) {
                format!("{right}.iter_cloned()")
            } else {
                format!("{right}.iter().cloned()")
            };
            format!(
                "{{ let {left} = &({a}); let {right} = &({b}); aver_rt::AverList::from_items_len({left}.len().min({right}.len()), {a_iter}.zip({b_iter})) }}"
            )
        }
        "List.fromVector" => {
            if type_is_int_vector(args[0].ty()) {
                format!("aver_rt::AverIntList::from_vec({}.to_vec())", arg!(0))
            } else {
                format!("{}.to_list()", arg!(0))
            }
        }

        // ---- Map ----
        "Map.fromList" => {
            let map = generated_ident("map");
            let key = generated_ident("key");
            let value = generated_ident("value");
            let entries = clone!(0);
            format!(
                "{{ let mut {map} = HashMap::new(); for ({key}, {value}) in {entries}.iter().cloned() {{ {map} = {map}.insert_owned({key}, {value}); }} {map} }}"
            )
        }
        "Map.entries" => format!(
            "{{ let mut es: Vec<_> = {}.iter().map(|(k, v)| (k.clone(), v.clone())).collect(); es.sort_by(|a, b| a.0.cmp(&b.0)); aver_rt::AverList::from_vec(es) }}",
            arg!(0)
        ),
        "Map.get" => {
            let map = arg!(0);
            let key = arg!(1);
            format!("{}.get(&{}).cloned()", map, key)
        }
        "Map.set" => format!(
            "{}.insert_owned({}, {})",
            target!("Map.set"),
            clone!(1),
            clone!(2)
        ),
        "Map.has" => {
            let map = arg!(0);
            let key = arg!(1);
            format!("{}.contains_key(&{})", map, key)
        }
        "Map.remove" => {
            let map = target!("Map.remove");
            let key = arg!(1);
            format!("{}.remove_owned(&{})", map, key)
        }
        "Map.keys" => {
            let list_type = if matches!(args[0].ty(), Some(Type::Map(key, _)) if **key == Type::Int)
            {
                "aver_rt::AverIntList"
            } else {
                "aver_rt::AverList"
            };
            if list_type == "aver_rt::AverList" {
                // Gathered and sorted in the list's own block.
                let map = generated_ident("map");
                format!(
                    "{{ let {map} = &({}); aver_rt::AverList::from_items_sorted({map}.len(), {map}.keys().cloned()) }}",
                    arg!(0)
                )
            } else {
                format!(
                    "{{ let mut ks: Vec<_> = {}.keys().cloned().collect(); ks.sort(); {list_type}::from_vec(ks) }}",
                    arg!(0)
                )
            }
        }
        // Sorted by key, like `Map.keys` and `Map.entries` above and like
        // the VM. Walking `HashMap::values()` directly gave a per-process
        // order, so two runs of the same binary could disagree and
        // `keys[i]` did not pair with `values[i]`.
        "Map.values" => {
            let list_type = if matches!(args[0].ty(), Some(Type::Map(_, value)) if **value == Type::Int)
            {
                "aver_rt::AverIntList"
            } else {
                "aver_rt::AverList"
            };
            // The entries are sorted as borrows; only the values are cloned.
            let map = generated_ident("map");
            format!(
                "{{ let {map} = &({}); let mut es: Vec<_> = {map}.iter().collect(); es.sort_by(|a, b| a.0.cmp(b.0)); {list_type}::from_vec(es.into_iter().map(|(_, v)| v.clone()).collect::<Vec<_>>()) }}",
                arg!(0)
            )
        }
        "Map.len" => format!("aver_rt::AverInt::from_i64({}.len() as i64)", arg!(0)),

        // ---- Crypto ----
        // `Bytes` and `Digest32` are nominal source-defined records, but the
        // builtin is allowed to cross their opaque boundary. The generated
        // Rust stays on the public semantic shape: validated octets in,
        // exactly 32 validated octets out. The builtin is total, so a
        // malformed carrier (a value outside 0..=255 behind the `Bytes`
        // boundary) has no error channel — it must panic rather than
        // silently truncate into a wrong digest.
        "Crypto.sha256" => {
            let bytes = arg!(0);
            let digest = generated_ident("digest");
            if ctx
                .codegen
                .is_some_and(|codegen| super::uses_packed_u8(codegen, "Bytes"))
            {
                format!(
                    "{{ let {digest} = aver_rt::crypto::sha256(({bytes}).values.as_slice()); crate::aver_generated::crypto::digest32::Digest32 {{ bytes: crate::aver_generated::bytes::Bytes {{ values: aver_rt::AverPackedU8::from_vec({digest}.to_vec()) }} }} }}"
                )
            } else {
                let input = generated_ident("input");
                let byte = generated_ident("b");
                format!(
                    "{{ let {input}: Vec<u8> = ({bytes}).values.iter_cloned().map(|{byte}| {byte}.to_u32().and_then(|{byte}| u8::try_from({byte}).ok()).expect(\"Bytes invariant violated\")).collect(); let {digest} = aver_rt::crypto::sha256(&{input}); crate::aver_generated::crypto::digest32::Digest32 {{ bytes: crate::aver_generated::bytes::Bytes {{ values: aver_rt::AverIntList::from_vec({digest}.into_iter().map(|{byte}| aver_rt::AverInt::from_i64({byte} as i64)).collect()) }} }} }}"
                )
            }
        }

        // ---- Bits ----
        // A bit-level VIEW of `Int` under infinite two's complement, on the
        // same `AverInt` routines the VM calls (`src/types/bits.rs`), so
        // there is one implementation of the semantics and two callers.
        // `and` / `or` / `xor` / `not` are total. Count-taking operations
        // refuse negatives; only paths that may grow/materialize a result
        // apply the fixed bound (`shiftLeft`, plus `low` for negative input).
        // `shiftRight` reaches the 0/-1 sign tail without allocating.
        // An operand moved at its last use is given up to the owned form,
        // which writes a large result into its digits (see
        // `int_operand_given_up`).
        "Bits.and" | "Bits.or" | "Bits.xor" => {
            let method = match name {
                "Bits.and" => "bit_and",
                "Bits.or" => "bit_or",
                _ => "bit_xor",
            };
            match int_operand_given_up(&args[0], &args[1], ctx) {
                Some(GivenUp::Lhs) => format!("({}).{method}_owned(&({}))", clone!(0), arg!(1)),
                Some(GivenUp::Rhs) => format!("({}).{method}_owned_rhs({})", arg!(0), clone!(1)),
                None => format!("({}).{method}(&({}))", arg!(0), arg!(1)),
            }
        }
        "Bits.not" => format!("({}).bit_not()", arg!(0)),
        "Bits.shiftLeft" => emit_bits_counted(
            "shift_left",
            arg!(0),
            arg!(1),
            "negative shift count",
            "shift_count_too_large_message",
        ),
        "Bits.shiftRight" => emit_bits_counted(
            "shift_right",
            arg!(0),
            arg!(1),
            "negative shift count",
            "shift_count_too_large_message",
        ),
        "Bits.low" => emit_bits_counted(
            "low_bits",
            arg!(0),
            arg!(1),
            "negative bit width",
            "bit_width_too_large_message",
        ),
        // `pop_count` never answers `TooLarge`; the arm is only there for
        // the shared shape.
        "Bits.popCount" => emit_bits_counted(
            "pop_count",
            arg!(0),
            arg!(1),
            "negative bit width",
            "bit_width_too_large_message",
        ),

        // ---- Bool ----
        // `Bool.and` / `Bool.or` are functions: both operands are values
        // before the call. Rust's `&&` / `||` skip the second one, which only
        // pays when it costs something; a cheap one (see `cheap_bool_operand`)
        // is joined by `&` / `|`, with no branch between the two.
        "Bool.or" => match cheap_bool_operand(&args[1], ctx, &mut 12) {
            true => format!("({} | {})", arg!(0), arg!(1)),
            false => format!("({} || {})", arg!(0), arg!(1)),
        },
        "Bool.and" => match cheap_bool_operand(&args[1], ctx, &mut 12) {
            true => format!("({} & {})", arg!(0), arg!(1)),
            false => format!("({} && {})", arg!(0), arg!(1)),
        },
        "Bool.not" => format!("(!{})", arg!(0)),

        // ---- Unicode code points ----
        "String.firstCodePoint" => format!(
            "({}).chars().next().map(|c| aver_rt::AverInt::from_i64(c as i64))",
            arg!(0)
        ),
        // Index-like lookup: an out-of-`u32` (or invalid) code → `None`.
        "String.fromCodePoint" => format!(
            "({}).to_u32().and_then(char::from_u32).map(aver_rt::char_str)",
            arg!(0)
        ),

        // ---- Vector ----
        "Vector.new" => {
            let size = arg!(0);
            let default = clone!(1);
            let checked_size = generated_ident("n");
            format!(
                "match aver_rt::checked_vector_size(&({size})) {{ Some({checked_size}) => Ok(aver_rt::AverVector::new({checked_size}, {default})), None => Err(aver_rt::AverStr::from(aver_rt::vector_size_error_message())) }}"
            )
        }
        "Vector.get" => {
            let vec = arg!(0);
            let idx = arg!(1);
            let index = generated_ident("i");
            // Index lookup: an out-of-`usize` index → `None` (Vector.get
            // already returns `Option`).
            format!(
                "{__usize}.and_then(|{index}| {vec}.get({index}).cloned())",
                __usize = index_usize_of(&args[1], &idx, ctx)
            )
        }
        "Vector.set" => {
            let vec = target!("Vector.set");
            let idx = arg!(1);
            let val = clone!(2);
            let index = generated_ident("i");
            // `set_owned` returns `Option<Vector>` (None on out-of-range),
            // mirroring the VM. An out-of-`usize` index is likewise `None`,
            // via the checked conversion — never a wrapped index.
            format!(
                "{__usize}.and_then(|{index}| {vec}.set_owned({index}, {val}))",
                __usize = index_usize_of(&args[1], &idx, ctx)
            )
        }
        "Vector.len" => format!("aver_rt::AverInt::from_i64({}.len() as i64)", arg!(0)),
        // A flat list's body is shared with the vector, not copied.
        "Vector.fromList" if !type_is_int_list(args[0].ty()) => format!(
            "aver_rt::AverVector::from_list({})",
            mir_borrow_arg(emit_operand(&args[0])?, &args[0].node, ctx)
        ),
        "Vector.fromList" => format!("aver_rt::AverVector::from_vec({}.to_vec())", arg!(0)),

        // ---- BranchPath ----
        // Oracle structural-addressing constructors. The `aver_rt`
        // `BranchPath` struct (+ `root`/`child`/`parse` impls) is
        // re-exported into the generated crate. `BranchPath.Root` is a
        // nullary value, not a call — it lowers to a `FnValue` and is
        // handled in `emit_mir_static_ref`. `.child` / `.parse` are
        // builtin method calls and land here.
        //
        // `child(path: &BranchPath, idx: &AverInt)`: the path arg goes
        // through `mir_borrow_arg` so a borrowed-param `&BranchPath` is
        // passed directly while a fresh owned value (e.g. a nested
        // `BranchPath.child(...)` or `BranchPath.Root`) gets a `&`.
        "BranchPath.child" => {
            let path = mir_borrow_arg(emit_mir_expr(&args[0], ctx)?, &args[0].node, ctx);
            let idx = arg!(1);
            format!("aver_rt::BranchPath::child({}, &({}))", path, idx)
        }
        // `parse(raw: &str)`: `mir_str_arg_or_deref` yields a bare
        // string literal or the `&*` deref form, both `&str`.
        "BranchPath.parse" => {
            let raw = mir_str_arg_or_deref(&args[0], ctx)?;
            format!("aver_rt::BranchPath::parse({})", raw)
        }

        // Not a covered pure builtin (effectful builtins never reach
        // here — gated at the call arm). HIR fallback.
        _ => return None,
    };

    // Mirror of `emit_builtin_call`'s `.into_aver()` post-step for the
    // pure builtins whose Rust answer holds a `String` (Int.mod /
    // Int.fromString / Float.fromString, ...).
    if super::builtins::builtin_needs_str_conversion(name) {
        Some(format!("({}).into_aver()", result))
    } else {
        Some(result)
    }
}

/// The statement that appends one piece of a string being built to the
/// `Buffer` named `buffer`. An interpolated value is written straight into
/// the buffer, without a string of its own.
fn emit_buf_push(buffer: &str, piece: &Spanned<MirExpr>, ctx: &MirEmitCtx<'_>) -> Option<String> {
    if let MirExpr::Call(call) = &piece.node
        && let MirCallee::Intrinsic(BuiltinIntrinsic::ToStr) = &call.node.callee
        && let [value] = call.node.args.as_slice()
    {
        let value = emit_mir_expr(value, ctx)?;
        return Some(format!("{buffer}.push_display(&({value}));"));
    }
    let s = emit_mir_expr(piece, ctx)?;
    Some(format!("{buffer}.push_str(&{s});"))
}

/// An interpolation that starts with a `String` local at its last use,
/// `"{acc}{name}: {qty}"`: the other pieces are gathered in a buffer and
/// appended to the local's own string, in place when nothing else holds
/// it, as `acc + part` is. A loop that grows its accumulator this way then
/// costs what the string holds, not the sum of every step. `None` for any
/// other shape (the buffer then starts empty, as written); `Some(None)`
/// when a piece cannot be emitted.
fn emit_interpolation_onto_leading_string(
    buf: &Spanned<MirExpr>,
    ctx: &MirEmitCtx<'_>,
) -> Option<Option<String>> {
    fn intrinsic_args(
        e: &Spanned<MirExpr>,
        which: BuiltinIntrinsic,
    ) -> Option<&[Spanned<MirExpr>]> {
        match &e.node {
            MirExpr::Call(call) if call.node.callee == MirCallee::Intrinsic(which) => {
                Some(call.node.args.as_slice())
            }
            _ => None,
        }
    }
    let mut pieces = Vec::new();
    let mut at = buf;
    let cap = loop {
        if let Some([inner, piece]) = intrinsic_args(at, BuiltinIntrinsic::BufAppend) {
            pieces.push(piece);
            at = inner;
        } else if let Some([cap]) = intrinsic_args(at, BuiltinIntrinsic::BufNew) {
            break cap;
        } else {
            return None;
        }
    };
    let first = pieces.pop()?;
    let [lead] = intrinsic_args(first, BuiltinIntrinsic::ToStr)? else {
        return None;
    };
    // Only a local this interpolation may take: a copy of a string read
    // again later would be a new string anyway, so it is built as written.
    let facts = super::ownership::value_facts(&lead.node, ctx);
    if !matches!(lead.ty(), Some(Type::Str))
        || local_of(&lead.node).is_none()
        || facts.mode != super::ownership::RustValueMode::Owned
        || !facts.can_move
    {
        return None;
    }
    let cap = literal_usize(cap)?;
    Some((|| {
        let lead_code = emit_mir_expr(lead, ctx)?;
        let head = generated_ident("s");
        let buffer = generated_ident("b");
        let mut code = format!(
            "{{ let {head} = {lead_code}; let mut {buffer} = aver_rt::Buffer::with_capacity({cap});"
        );
        for piece in pieces.iter().rev() {
            code.push(' ');
            code.push_str(&emit_buf_push(&buffer, piece, ctx)?);
        }
        code.push_str(&format!(" {head}.append_buffer({buffer}) }}"));
        Some(code)
    })())
}

/// Emit one of the 5 deforestation intrinsics from MIR, byte-identical
/// to the HIR oracle's `emit_builtin_call_inner` intrinsic arms. Args
/// are by-value (raw `emit_mir_expr`, no clone / borrow), matching the
/// loop-rebind shape the deforestation synthesizer emits. The Rust
/// backend deforests differently, so a buffered fn's MIR shape may not
/// byte-match HIR — the parity gate then falls back safely.
///
/// The surface-call discharge intrinsics (`VectorNew`, `BranchPathChild`,
/// …) take user values, not synthesized loop state: an operand they hand
/// over owned goes through the ownership model (`mir_clone_arg`), as the
/// builtin they stand in for hands it over.
fn emit_mir_intrinsic_call(
    intrinsic: BuiltinIntrinsic,
    args: &[Spanned<MirExpr>],
    result_ty: Option<&Type>,
    raw_result: bool,
    ctx: &MirEmitCtx<'_>,
) -> Option<String> {
    match intrinsic {
        BuiltinIntrinsic::BufNew => {
            let cap = emit_mir_expr(&args[0], ctx)?;
            // The capacity is a pure allocation HINT (no semantic effect): a
            // Big / out-of-`usize` value just falls back to 0 (the Vec grows
            // on demand). This is the one site where `unwrap_or(0)` is sound
            // because the value never reaches output — not a silent wrong
            // value, a sizing hint.
            let cap = literal_usize(&args[0])
                .unwrap_or_else(|| format!("({cap}).to_usize().unwrap_or(0)"));
            Some(format!("aver_rt::Buffer::with_capacity({cap})"))
        }
        BuiltinIntrinsic::BufAppend => {
            let buf = emit_mir_expr(&args[0], ctx)?;
            let buffer = generated_ident("b");
            let push = emit_buf_push(&buffer, &args[1], ctx)?;
            Some(format!("{{ let mut {buffer} = {buf}; {push} {buffer} }}"))
        }
        BuiltinIntrinsic::BufAppendSepUnlessFirst => {
            let buf = emit_mir_expr(&args[0], ctx)?;
            let sep = emit_mir_expr(&args[1], ctx)?;
            let buffer = generated_ident("b");
            Some(format!(
                "{{ let mut {buffer} = {buf}; if !{buffer}.is_empty() {{ {buffer}.push_str(&{sep}); }} {buffer} }}"
            ))
        }
        BuiltinIntrinsic::BufFinalize => {
            if let Some(code) = emit_interpolation_onto_leading_string(&args[0], ctx) {
                return code;
            }
            let buf = emit_mir_expr(&args[0], ctx)?;
            Some(format!("aver_rt::AverStr::from({})", buf))
        }
        BuiltinIntrinsic::ToStr => {
            let arg = emit_mir_expr(&args[0], ctx)?;
            Some(format!(
                "aver_rt::AverStr::from(aver_rt::aver_display(&({})))",
                arg
            ))
        }
        // Const-divisor Euclidean div/mod (0.24 "Divide"). The HIR
        // resolver's literal-divisor discharge and the MIR const-fold pass
        // only emit these for a literal NON-ZERO divisor, so
        // `AverInt::div_euclid` / `rem_euclid` (which are `None` only on a
        // zero divisor) are always `Some` here — the `.unwrap()` is total.
        // Same routines `Int.div` / `Int.mod` use in `src/types/int.rs`.
        BuiltinIntrinsic::IntDivEuclid => {
            let a = emit_mir_expr(&args[0], ctx)?;
            let b = emit_mir_expr(&args[1], ctx)?;
            Some(format!("({}).div_euclid(&({})).unwrap()", a, b))
        }
        BuiltinIntrinsic::IntModEuclid => {
            let a = emit_mir_expr(&args[0], ctx)?;
            let b = emit_mir_expr(&args[1], ctx)?;
            Some(format!("({}).rem_euclid(&({})).unwrap()", a, b))
        }
        // Const-count bit-level view. The literal-count discharge only emits
        // these for a syntactic bounded non-negative integer literal, so
        // neither `ShiftCountError` arm is reachable and `.unwrap()` is total.
        BuiltinIntrinsic::BitsShiftLeft
        | BuiltinIntrinsic::BitsShiftRight
        | BuiltinIntrinsic::BitsLow
        | BuiltinIntrinsic::BitsPopCount => {
            let method = match intrinsic {
                BuiltinIntrinsic::BitsShiftLeft => "shift_left",
                BuiltinIntrinsic::BitsShiftRight => "shift_right",
                BuiltinIntrinsic::BitsPopCount => "pop_count",
                _ => "low_bits",
            };
            let x = emit_mir_expr(&args[0], ctx)?;
            let n = emit_mir_expr(&args[1], ctx)?;
            Some(format!("({}).{}(&({})).unwrap()", x, method, n))
        }
        BuiltinIntrinsic::VectorNew => {
            let size = emit_mir_expr(&args[0], ctx)?;
            // The fill is a user value the vector takes owned, as the
            // unfused `Vector.new` takes it: a local read again later is
            // cloned, one at its last read moves. A raw emit would move it
            // whatever comes after — into the `Vector.get` closure around
            // it, say — and the later read would be of a moved value.
            let fill = mir_clone_arg(emit_mir_expr(&args[1], ctx)?, &args[1].node, ctx);
            Some(format!(
                "aver_rt::AverVector::new(aver_rt::checked_vector_size(&({})).expect(\"invalid discharged Vector.new size\"), {})",
                size, fill
            ))
        }
        BuiltinIntrinsic::BranchPathChild => {
            let path = mir_borrow_arg(emit_mir_expr(&args[0], ctx)?, &args[0].node, ctx);
            let index = emit_mir_expr(&args[1], ctx)?;
            Some(format!(
                "aver_rt::BranchPath::child_literal({}, &({}))",
                path, index
            ))
        }
        BuiltinIntrinsic::BranchPathParse => {
            let raw = mir_str_arg_or_deref(&args[0], ctx)?;
            Some(format!("aver_rt::BranchPath::parse_literal({})", raw))
        }
        BuiltinIntrinsic::ResultProven => {
            let result = emit_mir_expr(&args[0], ctx)?;
            let error = generated_ident("error");
            Some(format!(
                "({result}).unwrap_or_else(|{error}| panic!(\"provider contract violated: discharged Result returned Err({{}})\", {error}))"
            ))
        }
        // Codepoint cursor (chars fusion). Each one is a call into
        // `aver_rt::strcursor` — the VM executes the same routines, so
        // a fused loop cannot answer differently on the two backends.
        // The offset arrives as a raw `i64`: it is a compiler-owned
        // carrier (`bare_i64::carrier_param_interval`), the representation
        // rewrite unboxes it at every one of these arguments, and its range
        // is a byte offset, so `as usize` is exact.
        BuiltinIntrinsic::StrCursorEnd
        | BuiltinIntrinsic::StrCursorHead
        | BuiltinIntrinsic::StrCursorNext
        | BuiltinIntrinsic::StrCursorCode => {
            let s = emit_mir_expr(&args[0], ctx)?;
            let i = emit_bare_i64(&args[1], ctx).or_else(|| emit_mir_expr(&args[1], ctx))?;
            let call = |f: &str| format!("aver_rt::{f}(&{s}, ({i}) as usize)");
            Some(match intrinsic {
                BuiltinIntrinsic::StrCursorEnd => call("str_cursor_end"),
                BuiltinIntrinsic::StrCursorHead => {
                    format!("aver_rt::AverStr::from({})", call("str_cursor_head"))
                }
                BuiltinIntrinsic::StrCursorNext if raw_result => {
                    format!("({} as i64)", call("str_cursor_next"))
                }
                BuiltinIntrinsic::StrCursorNext => format!(
                    "aver_rt::AverInt::from_i64({} as i64)",
                    call("str_cursor_next")
                ),
                _ if raw_result => call("str_cursor_code"),
                _ => format!("aver_rt::AverInt::from_i64({})", call("str_cursor_code")),
            })
        }
        // Codepoint-level case fold. A code outside i64 is outside the
        // scalar range, and the fold answers -1 for every non-scalar —
        // the same wildcard arm the string route would take.
        BuiltinIntrinsic::StrFoldLower | BuiltinIntrinsic::StrFoldUpper => {
            let f = match intrinsic {
                BuiltinIntrinsic::StrFoldLower => "str_fold_lower",
                _ => "str_fold_upper",
            };
            let c = emit_mir_expr(&args[0], ctx)?;
            let call = format!("aver_rt::{f}({c})");
            Some(if raw_result {
                call
            } else {
                format!("aver_rt::AverInt::from_i64({call})")
            })
        }
        BuiltinIntrinsic::StrCode1
        | BuiltinIntrinsic::StrCode1Lower
        | BuiltinIntrinsic::StrCode1Upper => {
            let f = match intrinsic {
                BuiltinIntrinsic::StrCode1 => "str_code1",
                BuiltinIntrinsic::StrCode1Lower => "str_code1_lower",
                _ => "str_code1_upper",
            };
            let s = emit_mir_expr(&args[0], ctx)?;
            Some(format!("aver_rt::AverInt::from_i64(aver_rt::{f}(&{s}))"))
        }
        BuiltinIntrinsic::StrIndexBuild => {
            let s = emit_mir_expr(&args[0], ctx)?;
            Some(format!("aver_rt::string_index_build(&{s})"))
        }
        // A boxed position handed to a param only read at as a position.
        BuiltinIntrinsic::StrIndexPosition => {
            let position = emit_mir_expr(&args[0], ctx)?;
            let call = format!("aver_rt::string_position(&{position})");
            Some(match raw_result {
                true => call,
                false => format!("aver_rt::AverInt::from_i64({call})"),
            })
        }
        // A raw position moved by a literal, saturated at the ends of `i64`.
        BuiltinIntrinsic::PositionOffset => {
            let call = position_offset(args, ctx)?;
            Some(match raw_result {
                true => call,
                false => format!("aver_rt::AverInt::from_i64({call})"),
            })
        }
        // A position the representation analysis proved to fit `i64` (a
        // string-walk position, `bare_i64::string_positions`) arrives
        // raw; any other position saturates, which keeps every answer.
        BuiltinIntrinsic::StrIndexCharAt => {
            let s = emit_mir_expr(&args[0], ctx)?;
            let index = emit_mir_expr(&args[1], ctx)?;
            let position = emit_string_position(&args[2], ctx)?;
            Some(format!(
                "aver_rt::string_index_char_at_i64(&{s}, &{index}, {position})"
            ))
        }
        BuiltinIntrinsic::StrIndexCodeAt => {
            let s = emit_mir_expr(&args[0], ctx)?;
            let index = emit_mir_expr(&args[1], ctx)?;
            let position = emit_string_position(&args[2], ctx)?;
            let call = format!("aver_rt::string_index_code_at_i64(&{s}, &{index}, {position})");
            Some(if raw_result {
                call
            } else {
                format!("aver_rt::AverInt::from_i64({call})")
            })
        }
        // A packed byte read (`ir::mir::optimize::packed_index`): the carrier
        // is a field the backend holds as `AverPackedU8`, read in place, and
        // the position arrives raw where the analysis proved it fits `i64`
        // and saturated anywhere else, which keeps every answer.
        BuiltinIntrinsic::PackedByteAt => {
            let MirExpr::Project(project) = &args[0].node else {
                return None;
            };
            let Some(Type::Named { id, name }) = project.node.base.ty() else {
                return None;
            };
            // The pass rewrites reads of octet carriers only.
            if packed_u8_carrier(*id, name, ctx) != Some(true)
                || !ctx.codegen.zip(*id).is_some_and(|(codegen, id)| {
                    super::uses_packed_u8(codegen, &ctx.symbol_table.type_entry(id).key.name)
                })
            {
                return None;
            }
            let base = emit_mir_expr(&project.node.base, ctx)?;
            let field = aver_name_to_rust(&project.node.field);
            let position = emit_string_position(&args[1], ctx)?;
            let call = format!("({base}).{field}.byte_at_i64({position})");
            Some(if raw_result {
                call
            } else {
                format!("aver_rt::AverInt::from_i64({call})")
            })
        }
        // The index counted the characters when it was built; the String
        // itself is not read.
        BuiltinIntrinsic::StrIndexLen => {
            let index = emit_mir_expr(&args[1], ctx)?;
            Some(format!(
                "aver_rt::AverInt::from_i64(aver_rt::string_index_len(&{index}))"
            ))
        }
        BuiltinIntrinsic::StrIndexSlice => {
            let s = emit_mir_expr(&args[0], ctx)?;
            let index = emit_mir_expr(&args[1], ctx)?;
            let from = emit_string_position(&args[2], ctx)?;
            let to = emit_string_position(&args[3], ctx)?;
            Some(format!(
                "aver_rt::string_index_slice_i64(&{s}, &{index}, {from}, {to})"
            ))
        }
        // List builder (list-build fusion). The builder IS the
        // `AverList<T>` the accumulator always was, so the synthesized
        // variant keeps the signature it was built from and nothing here
        // has a type to invent. The capacity is a hint; a value too big
        // for `usize` just means "no hint", the same reading `__buf_new`
        // gives it.
        BuiltinIntrinsic::LstNew => {
            let capacity = emit_mir_expr(&args[0], ctx)?;
            let builder = if type_is_int_list(result_ty) {
                "int_list_builder_new"
            } else {
                "list_builder_new"
            };
            let capacity = literal_usize(&args[0])
                .unwrap_or_else(|| format!("({capacity}).to_usize().unwrap_or(0)"));
            Some(format!("aver_rt::{builder}({capacity})"))
        }
        BuiltinIntrinsic::LstPush => {
            let builder = emit_mir_expr(&args[0], ctx)?;
            // The builder takes its item owned. An item read through a
            // borrow (a lent list head, a borrowed param, or a field of one)
            // is cloned into it; an owned one moves in at its last read and
            // is cloned where it is read again (a loop-carried param pushed
            // on every step, say). A value the loop made is a temporary and
            // moves in.
            let item = materialize_owned(emit_mir_expr(&args[1], ctx)?, &args[1].node, ctx);
            let push = if type_is_int_list(result_ty) {
                "int_list_builder_push"
            } else {
                "list_builder_push"
            };
            Some(format!("aver_rt::{push}({}, {})", builder, item))
        }
        BuiltinIntrinsic::LstFinalize => {
            let builder = emit_mir_expr(&args[0], ctx)?;
            let finalize = if type_is_int_list(result_ty) {
                "int_list_builder_finalize"
            } else {
                "list_builder_finalize"
            };
            Some(format!("aver_rt::{finalize}({})", builder))
        }
        // Byte builder (byte-sink retarget). Same aver-rt routines the
        // VM's opcodes mirror, so the two backends cannot answer
        // differently — the finalizer IS `Bytes.fromList` over the
        // pushed elements, error message included, and the synthesized
        // AST around the call wraps its `Ok` into the `Bytes` record.
        BuiltinIntrinsic::BytNew => {
            let capacity = emit_mir_expr(&args[0], ctx)?;
            let capacity = literal_usize(&args[0])
                .unwrap_or_else(|| format!("({capacity}).to_usize().unwrap_or(0)"));
            Some(format!("aver_rt::byte_builder_new({capacity})"))
        }
        BuiltinIntrinsic::BytPush => {
            let builder = emit_mir_expr(&args[0], ctx)?;
            // Owned by the builder, as a list builder's item.
            let item = materialize_owned(emit_mir_expr(&args[1], ctx)?, &args[1].node, ctx);
            Some(format!("aver_rt::byte_builder_push({}, {})", builder, item))
        }
        BuiltinIntrinsic::BytFinalize => {
            let builder = emit_mir_expr(&args[0], ctx)?;
            Some(format!("aver_rt::byte_builder_finalize({})", builder))
        }
        // wasm-gc only: the structural equality functions that hold these
        // exist only in that backend's program, and so does the octet
        // rewrite (`ir::mir::optimize::octets`), Rust's lists of octets
        // being byte stacks already.
        BuiltinIntrinsic::OctPush
        | BuiltinIntrinsic::OctBytes
        | BuiltinIntrinsic::OctLast
        | BuiltinIntrinsic::EqSameRef
        | BuiltinIntrinsic::EqScope
        | BuiltinIntrinsic::EqCount
        | BuiltinIntrinsic::EqPast
        | BuiltinIntrinsic::EqMemo => None,
    }
}

/// One shape for the three `Bits` operations that take a count. Both refusal
/// messages stay catchable and come from `aver-rt`, so generated Rust cannot
/// drift from the VM when the shared materialization boundary changes.
fn emit_bits_counted(
    method: &str,
    x: String,
    n: String,
    negative_message: &str,
    too_large_message_fn: &str,
) -> String {
    format!(
        "match ({x}).{method}(&({n})) {{ Ok(__v) => Ok(__v), Err(aver_rt::ShiftCountError::Negative) => Err(\"{negative_message}\".into()), Err(aver_rt::ShiftCountError::TooLarge) => Err(aver_rt::{too_large_message_fn}()) }}"
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::SymbolTable;
    use crate::ir::mir::{LocalId, MirBinOp, MirCall, MirExpr, MirLocal};
    use std::sync::OnceLock;

    fn span<T>(node: T) -> Spanned<T> {
        Spanned {
            node,
            line: 0,
            ty: OnceLock::new(),
            lazy: crate::ast::Lazy::Not,
        }
    }

    fn span_ty<T>(node: T, ty: Type) -> Spanned<T> {
        let stamp = OnceLock::new();
        let _ = stamp.set(crate::ast::Shared::new(ty));
        Spanned {
            node,
            line: 0,
            ty: stamp,
            lazy: crate::ast::Lazy::Not,
        }
    }

    /// Empty `MirEmitCtx` with statically-borrowed empty symbol
    /// table + empty module-prefix set. `OnceLock`s give us a
    /// `'static` lifetime so tests can pass `&empty_ctx()`
    /// inline without juggling local owners.
    fn empty_ctx() -> MirEmitCtx<'static> {
        use std::sync::OnceLock;
        static SYMBOLS: OnceLock<SymbolTable> = OnceLock::new();
        static PREFIXES: OnceLock<HashSet<String>> = OnceLock::new();
        MirEmitCtx::for_test(
            SYMBOLS.get_or_init(SymbolTable::default),
            PREFIXES.get_or_init(HashSet::new),
        )
    }

    #[test]
    fn emits_int_literal_as_i64_suffix() {
        let lit = span(MirExpr::Literal(span(crate::ast::Literal::Int(42))));
        assert_eq!(
            emit_mir_expr(&lit, &empty_ctx()).as_deref(),
            Some("aver_rt::AverInt::from_i64(42)")
        );
    }

    #[test]
    fn emits_local_via_aver_name_to_rust() {
        let local = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "x".to_string(),
        };
        let expr = span(MirExpr::Local(span(local)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("local should emit");
        assert!(
            emit.contains("x"),
            "local emit should reference `x`: {emit}"
        );
    }

    #[test]
    fn returns_none_for_synthetic_local() {
        let local = MirLocal {
            slot: LocalId(7),
            last_use: false,
            name: String::new(),
        };
        let expr = span(MirExpr::Local(span(local)));
        assert!(emit_mir_expr(&expr, &empty_ctx()).is_none());
    }

    #[test]
    fn empty_fn_policy_has_no_anchor() {
        // The shared no-anchor policy: no params/locals, nothing
        // borrowed-by-default — the MIR mirror of `EmitCtx::empty()`.
        let policy = MirFnEmitPolicy::empty();
        assert!(policy.local_types.is_empty());
        assert!(policy.rc_wrapped.is_empty());
        assert!(policy.borrowed_params.is_empty());
        assert!(policy.current_module_scope.is_none());
    }

    #[test]
    fn program_level_ctx_renders_free_expr() {
        // A program-level ctx (empty policy + a real symbol table /
        // codegen) renders a free-standing literal — the verify-case
        // shape (no fn anchor). We can't build a full `CodegenContext`
        // cheaply here, so assert the policy/ctx wiring via the
        // walker on a literal that needs no `codegen`.
        let policy = MirFnEmitPolicy::empty();
        use std::sync::OnceLock;
        static SYMBOLS: OnceLock<SymbolTable> = OnceLock::new();
        static PREFIXES: OnceLock<HashSet<String>> = OnceLock::new();
        static BUILTINS: OnceLock<Vec<String>> = OnceLock::new();
        // `program_level` needs a `&CodegenContext`; the literal arm
        // never reads it, so exercise the borrow-field plumbing via
        // `for_test` + the empty policy's slices instead (same shapes).
        let ctx = MirEmitCtx {
            symbol_table: SYMBOLS.get_or_init(SymbolTable::default),
            module_prefixes: PREFIXES.get_or_init(HashSet::new),
            codegen: None,
            local_types: &policy.local_types,
            rc_wrapped: &policy.rc_wrapped,
            rc_wrapped_are_borrowed_refs: false,
            borrowed_params: &policy.borrowed_params,
            lent_options: &policy.lent_options,
            ret_bindings: &policy.ret_bindings,
            loop_carried_params: empty_string_set(),
            owned_params: &policy.owned_params,
            current_module_scope: policy.current_module_scope.as_deref(),
            mir_builtins: BUILTINS.get_or_init(Vec::new),
            bare: &policy.bare,
            try_err_to_string: false,
            movable_projections: &policy.movable_projections,
            taken_fields: &policy.taken_fields,
            moved_roots: &policy.moved_roots,
            moved_paths: &policy.moved_paths,
            list_slot: None,
            record_alias: None,
            taken_vector: None,
            early_moves: &policy.early_moves,
            early_move: None,
            lent_elements: &[],
            self_loop: None,
            lent_rebinds: &[],
            reuse_tokens: &[],
        };
        let lit = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        assert_eq!(
            emit_mir_expr(&lit, &ctx).as_deref(),
            Some("aver_rt::AverInt::from_i64(7)")
        );
    }

    #[test]
    fn main_body_policy_borrows_by_default_like_hir() {
        // `emit_mir_main_body` builds its policy from the resolved-main
        // via `from_resolved(.., borrow_by_default = true)` — the same
        // non-TCO borrow rules the HIR main body uses (`build_fn_ectx`).
        // A `List<Int>` param borrows; an `Int` param does not. (Main
        // usually has no params, but the policy must honour the same
        // rule so a `main(args: List<String>)`-style entry borrows
        // identically to every other fn.)
        let resolved = crate::ir::hir::ResolvedFnDef {
            fn_id: crate::ir::FnId(0),
            name: "main".to_string(),
            line: 1,
            params: vec![
                ("xs".to_string(), Type::List(Box::new(Type::Int))),
                ("n".to_string(), Type::Int),
            ],
            return_type: Type::Unit,
            effects: vec![],
            desc: None,
            body: std::sync::Arc::new(crate::ir::hir::ResolvedFnBody::Block(vec![])),
            resolution: None,
        };
        let policy = MirFnEmitPolicy::from_resolved(&resolved, None, true);
        assert!(policy.borrowed_params.contains("xs"));
        assert!(!policy.borrowed_params.contains("n"));
        assert!(policy.current_module_scope.is_none());
    }

    #[test]
    fn emits_int_binop_add_as_averint_method() {
        let x = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "x".to_string(),
        };
        let bop = MirBinOp {
            op: BinOp::Add,
            lhs: Box::new(span_ty(MirExpr::Local(span(x.clone())), Type::Int)),
            rhs: Box::new(span_ty(MirExpr::Local(span(x)), Type::Int)),
        };
        let expr = span(MirExpr::BinOp(span(bop)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("binop should emit");
        // Int arithmetic lowers to the non-wrapping `AverInt::add(&rhs)`.
        assert_eq!(emit, "x.add(&x)");
    }

    #[test]
    fn emits_str_binop_add_as_concat() {
        // When both operands are stamped `Str`,
        // the BinOp::Add path emits `(l + &r)` to match HIR's
        // `AverStr` concat shape.
        let s = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "s".to_string(),
        };
        let bop = MirBinOp {
            op: BinOp::Add,
            lhs: Box::new(span_ty(MirExpr::Local(span(s.clone())), Type::Str)),
            rhs: Box::new(span_ty(MirExpr::Local(span(s)), Type::Str)),
        };
        let expr = span(MirExpr::BinOp(span(bop)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("binop should emit");
        assert!(
            emit.contains(" + &"),
            "Str+Str should emit `+ &` for AverStr concat: {emit}"
        );
    }

    #[test]
    fn emits_neg_as_paren_minus_inner() {
        // A negation of a literal is a raw `i64`; as a free value it is
        // boxed where it meets a general `Int`.
        let inner = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let expr = crate::ir::mir::optimize::bare_i64_rewrite::rewrite_free_value(
            span(MirExpr::Neg(Box::new(inner))),
            &crate::ir::mir::BareI64Facts::default(),
            &HashSet::new(),
        );
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("neg should emit");
        assert_eq!(emit, "aver_rt::AverInt::from_i64((-7i64))");
    }

    #[test]
    fn returns_none_for_builtin_call_without_table() {
        // On the coverage / test path the `mir_builtins` table is
        // empty, so a `BuiltinId` resolves to nothing → HIR fallback.
        let call = MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![span(MirExpr::Literal(span(crate::ast::Literal::Str(
                "hello".to_string(),
            ))))],
        };
        let expr = span(MirExpr::Call(span(call)));
        assert!(emit_mir_expr(&expr, &empty_ctx()).is_none());
    }

    /// `MirEmitCtx` carrying a one-entry builtin table so `Call(Builtin)`
    /// resolves `BuiltinId(0)` → `name`. Leaks the backing `Vec` to give
    /// it a `'static` lifetime (test-only).
    fn ctx_with_builtin(name: &str) -> MirEmitCtx<'static> {
        use std::sync::OnceLock;
        static SYMBOLS: OnceLock<SymbolTable> = OnceLock::new();
        static PREFIXES: OnceLock<HashSet<String>> = OnceLock::new();
        let builtins: &'static [String] = Box::leak(vec![name.to_string()].into_boxed_slice());
        let mut ctx = MirEmitCtx::for_test(
            SYMBOLS.get_or_init(SymbolTable::default),
            PREFIXES.get_or_init(HashSet::new),
        );
        ctx.mir_builtins = builtins;
        ctx
    }

    fn int_lit(n: i64) -> Spanned<MirExpr> {
        span_ty(
            MirExpr::Literal(span(crate::ast::Literal::Int(n))),
            Type::Int,
        )
    }

    #[test]
    fn emits_pure_builtin_int_mod_with_into_aver() {
        // `Int.mod` is a covered PURE builtin; it carries the
        // `.into_aver()` post-step (`builtin_needs_str_conversion`).
        let call = MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![int_lit(7), int_lit(3)],
        };
        let expr = span(MirExpr::Call(span(call)));
        let emit = emit_mir_expr(&expr, &ctx_with_builtin("Int.mod")).expect("Int.mod emits");
        assert_eq!(
            emit,
            "(match (aver_rt::AverInt::from_i64(7)).rem_euclid(&(aver_rt::AverInt::from_i64(3))) { Some(__r) => Ok(__r), None => Err(\"division by zero\".to_string()) }).into_aver()"
        );
    }

    #[test]
    fn fused_int_mod_with_default_preserves_live_divisor() {
        let divisor = span_ty(
            MirExpr::Local(span(MirLocal {
                slot: LocalId(0),
                last_use: false,
                name: "divisor".to_string(),
            })),
            Type::Int,
        );
        let inner = span(MirExpr::Call(span(MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(1)),
            args: vec![int_lit(7), divisor],
        })));
        let outer = span(MirExpr::Call(span(MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![inner, int_lit(0)],
        })));
        let mut ctx = ctx_with_builtin("Result.withDefault");
        ctx.mir_builtins = Box::leak(
            vec!["Result.withDefault".to_string(), "Int.mod".to_string()].into_boxed_slice(),
        );

        let emit = emit_mir_expr(&outer, &ctx).expect("fused Int.mod should emit");
        assert!(
            emit.contains("let __b = divisor.clone()"),
            "a live divisor must survive the owning fusion temporary: {emit}"
        );
    }

    #[test]
    fn emits_pure_builtin_bool_or() {
        let call = MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![
                span_ty(
                    MirExpr::Literal(span(crate::ast::Literal::Bool(true))),
                    Type::Bool,
                ),
                span_ty(
                    MirExpr::Literal(span(crate::ast::Literal::Bool(false))),
                    Type::Bool,
                ),
            ],
        };
        let expr = span(MirExpr::Call(span(call)));
        let emit = emit_mir_expr(&expr, &ctx_with_builtin("Bool.or")).expect("Bool.or emits");
        // A literal second operand costs less than the branch `||` would
        // take around it.
        assert_eq!(emit, "(true | false)");
    }

    #[test]
    fn capability_operation_returns_none_without_codegen_ctx() {
        // Capability operations need their source contract from the
        // production CodegenContext and cannot fall through to a legacy
        // host-builtin emitter.
        let call = MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![span(MirExpr::Literal(span(crate::ast::Literal::Str(
                "hi".to_string(),
            ))))],
        };
        let expr = span(MirExpr::Call(span(call)));
        assert!(
            emit_mir_expr(&expr, &ctx_with_builtin("Console.print")).is_none(),
            "capability-backed Console.print needs a CodegenContext"
        );
    }

    #[test]
    fn emits_buf_finalize_intrinsic() {
        // `__buf_finalize(buf)` → `aver_rt::AverStr::from(buf)`.
        let buf = MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "b".to_string(),
        };
        let call = MirCall {
            callee: MirCallee::Intrinsic(BuiltinIntrinsic::BufFinalize),
            args: vec![span(MirExpr::Local(span(buf)))],
        };
        let expr = span(MirExpr::Call(span(call)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("__buf_finalize emits");
        assert_eq!(emit, "aver_rt::AverStr::from(b)");
    }

    /// `Vector.new(1, n)` with a literal size (the `VectorNew` discharge).
    fn vector_new_of_local(last_use: bool) -> String {
        let fill = MirLocal {
            slot: LocalId(0),
            last_use,
            name: "n".to_string(),
        };
        let call = MirCall {
            callee: MirCallee::Intrinsic(BuiltinIntrinsic::VectorNew),
            args: vec![
                span(MirExpr::Literal(span(crate::ast::Literal::Int(1)))),
                span(MirExpr::Local(span(fill))),
            ],
        };
        let expr = span(MirExpr::Call(span(call)));
        emit_mir_expr(&expr, &empty_ctx()).expect("__vector_new emits")
    }

    #[test]
    fn discharged_vector_new_clones_a_fill_read_again_later() {
        // The fill goes in owned; a local read again after the call (the
        // arm of a `match Vector.get(Vector.new(1, n), 0)` reading `n`)
        // is cloned, not moved into the vector.
        let emit = vector_new_of_local(false);
        assert!(
            emit.ends_with(", n.clone())"),
            "a fill read again later is cloned: {emit}"
        );
    }

    #[test]
    fn discharged_vector_new_moves_a_fill_at_its_last_read() {
        let emit = vector_new_of_local(true);
        assert!(
            emit.ends_with(", n)"),
            "a fill at its last read moves in: {emit}"
        );
    }

    /// `__lst_push(acc, s)` with `s` read again after the push (a
    /// loop-carried value pushed on every step).
    #[test]
    fn list_builder_push_clones_an_item_read_again_later() {
        let local = |name: &str, slot: u32, last_use: bool| {
            span(MirExpr::Local(span(MirLocal {
                slot: LocalId(slot),
                last_use,
                name: name.to_string(),
            })))
        };
        let push = |last_use: bool| {
            let call = MirCall {
                callee: MirCallee::Intrinsic(BuiltinIntrinsic::LstPush),
                args: vec![local("acc", 0, true), local("s", 1, last_use)],
            };
            emit_mir_expr(&span(MirExpr::Call(span(call))), &empty_ctx()).expect("__lst_push emits")
        };
        assert_eq!(push(false), "aver_rt::list_builder_push(acc, s.clone())");
        assert_eq!(push(true), "aver_rt::list_builder_push(acc, s)");
    }

    #[test]
    fn emits_return_keyword() {
        let inner = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let expr = span(MirExpr::Return(Box::new(inner)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("return should emit");
        assert_eq!(emit, "return aver_rt::AverInt::from_i64(7)");
    }

    fn symbols_with_one_type(name: &str, scope: Option<&str>) -> SymbolTable {
        use crate::ir::ModuleId;
        use crate::ir::identity::TypeKey;
        use crate::ir::symbol_table::{ModuleEntry, TypeEntry};
        let mut st = SymbolTable::default();
        st.modules.push(ModuleEntry { prefix: None });
        let key = scope.map_or_else(
            || TypeKey::entry(name),
            |module| TypeKey::in_module(module, name),
        );
        st.types.push(TypeEntry {
            key,
            module: ModuleId(0),
            index_in_module: 0,
            variants: vec![],
            is_product: true,
            is_capability_resource: false,
        });
        st
    }

    #[test]
    fn emits_record_create_unscoped() {
        // `Point { x: 1, y: 2 }`. HIR-parity: the walker emits the
        // verbatim source-level `type_name` (`MirRecordCreate.type_name`),
        // the same string the HIR walker reads — not a symbol-table
        // lookup. The resolver leaves the user-typed name bare.
        let field_x = crate::ir::mir::MirRecordField {
            name: "x".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(1)))),
        };
        let field_y = crate::ir::mir::MirRecordField {
            name: "y".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(2)))),
        };
        let rec = crate::ir::mir::MirRecordCreate {
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Point".to_string(),
            fields: vec![field_x, field_y],
        };
        let expr = span(MirExpr::RecordCreate(span(rec)));
        let st = symbols_with_one_type("Point", None);
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("record create should emit");
        assert_eq!(
            emit,
            "Point { x: aver_rt::AverInt::from_i64(1), y: aver_rt::AverInt::from_i64(2) }"
        );
    }

    #[test]
    fn emits_tcp_connection_record_with_rename() {
        // `Tcp.Connection` is the lone hardcoded special-case: HIR
        // renames it to the re-exported `Tcp_Connection` struct
        // inline. The MIR walker mirrors that exactly (no bounce) so
        // the output is byte-identical to HIR.
        let rec = crate::ir::mir::MirRecordCreate {
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Tcp.Connection".to_string(),
            fields: vec![],
        };
        let expr = span(MirExpr::RecordCreate(span(rec)));
        let st = symbols_with_one_type("Connection", Some("Tcp"));
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("tcp connection record should emit");
        assert_eq!(emit, "Tcp_Connection {  }");
    }

    #[test]
    fn emits_terminal_size_record_through_capability_module() {
        let field_w = crate::ir::mir::MirRecordField {
            name: "width".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(80)))),
        };
        let field_h = crate::ir::mir::MirRecordField {
            name: "height".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(24)))),
        };
        let rec = crate::ir::mir::MirRecordCreate {
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Terminal.Size".to_string(),
            fields: vec![field_w, field_h],
        };
        let expr = span(MirExpr::RecordCreate(span(rec)));
        let st = symbols_with_one_type("Size", Some("Terminal"));
        let prefixes = HashSet::from(["Terminal".to_string()]);
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("terminal size record should emit");
        assert_eq!(
            emit,
            "crate::aver_generated::terminal::Size { width: aver_rt::AverInt::from_i64(80), height: aver_rt::AverInt::from_i64(24) }"
        );
    }

    #[test]
    fn emits_record_create_dep_module_as_bare_name() {
        // A dep-module record emits the bare type name the user
        // typed (`Expr { … }`) — the resolver doesn't dot-prefix
        // `RecordCreate.type_name`, and the consumer module's import
        // makes `Expr` resolve. HIR-parity via the verbatim
        // `type_name` string.
        let field = crate::ir::mir::MirRecordField {
            name: "tag".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(1)))),
        };
        let rec = crate::ir::mir::MirRecordCreate {
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Expr".to_string(),
            fields: vec![field],
        };
        let expr = span(MirExpr::RecordCreate(span(rec)));
        use crate::ir::ModuleId;
        use crate::ir::identity::TypeKey;
        use crate::ir::symbol_table::{ModuleEntry, TypeEntry};
        let mut st = SymbolTable::default();
        st.modules.push(ModuleEntry { prefix: None });
        st.types.push(TypeEntry {
            key: TypeKey::in_module("ast", "Expr"),
            module: ModuleId(0),
            index_in_module: 0,
            variants: vec![],
            is_product: true,
            is_capability_resource: false,
        });
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("dep-module record should emit");
        assert_eq!(emit, "Expr { tag: aver_rt::AverInt::from_i64(1) }");
    }

    #[test]
    fn emits_record_create_dep_module_qualified_when_prefix_registered() {
        // Residual-2 fix: when the owning module's prefix IS registered
        // in `module_prefixes` (the verify-test codegen path, where the
        // `#[cfg(test)]` module has no glob `use` bringing the dep type
        // into scope), a cross-module `RecordCreate` must emit the
        // module-mangled Rust path — not the bare name. This is the
        // sibling of the `Construct(User)` ctor mangling.
        let field = crate::ir::mir::MirRecordField {
            name: "id".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(1)))),
        };
        let rec = crate::ir::mir::MirRecordCreate {
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Note".to_string(),
            fields: vec![field],
        };
        let expr = span(MirExpr::RecordCreate(span(rec)));
        use crate::ir::ModuleId;
        use crate::ir::identity::TypeKey;
        use crate::ir::symbol_table::{ModuleEntry, TypeEntry};
        let mut st = SymbolTable::default();
        st.modules.push(ModuleEntry { prefix: None });
        st.types.push(TypeEntry {
            key: TypeKey::in_module("Apps.Notepad.Store", "Note"),
            module: ModuleId(0),
            index_in_module: 0,
            variants: vec![],
            is_product: true,
            is_capability_resource: false,
        });
        let mut prefixes = HashSet::new();
        prefixes.insert("Apps.Notepad.Store".to_string());
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("qualified dep-module record should emit");
        assert_eq!(
            emit,
            "crate::aver_generated::apps::notepad::store::Note { id: aver_rt::AverInt::from_i64(1) }"
        );
    }

    #[test]
    fn emits_record_update_unscoped() {
        // `T { field: v, ..base }`. Verbatim `type_name`; `base`
        // routed through `clone_arg` (here the empty borrow policy
        // means a non-last-use local clones).
        let base = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "base".to_string(),
        };
        let update = crate::ir::mir::MirRecordField {
            name: "x".to_string(),
            value: span(MirExpr::Literal(span(crate::ast::Literal::Int(9)))),
        };
        let upd = crate::ir::mir::MirRecordUpdate {
            base: Box::new(span(MirExpr::Local(span(base)))),
            type_id: Some(crate::ir::TypeId(0)),
            type_name: "Point".to_string(),
            updates: vec![update],
        };
        let expr = span(MirExpr::RecordUpdate(span(upd)));
        let st = symbols_with_one_type("Point", None);
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("record update should emit");
        // `base` is a non-last-use, non-Copy local → `clone_arg`
        // clones it, exactly as HIR's `maybe_clone` does for a
        // `Resolved { last_use: false }` non-Copy local. (A
        // `MirLocal` is always a local read — the resolver's
        // global-Ident passthrough doesn't apply.)
        assert_eq!(
            emit,
            "Point { x: aver_rt::AverInt::from_i64(9), ..base.clone() }"
        );
    }

    fn symbols_with_one_fn(name: &str) -> SymbolTable {
        use crate::ir::ModuleId;
        use crate::ir::identity::FnKey;
        use crate::ir::symbol_table::{FnEntry, ModuleEntry};
        let mut st = SymbolTable::default();
        st.modules.push(ModuleEntry { prefix: None });
        st.fns.push(FnEntry {
            key: FnKey::entry(name),
            module: ModuleId(0),
            index_in_module: 0,
        });
        st
    }

    #[test]
    fn emits_tail_call_as_regular_call() {
        // Outside-loop `TailCall` mirrors HIR's
        // regular-call emit shape — `name(args)`.
        let arg = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let tc = span(MirExpr::TailCall(span(crate::ir::mir::MirTailCall {
            target: crate::ir::FnId(0),
            args: vec![arg],
        })));
        let st = symbols_with_one_fn("loop_step");
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&tc, &ctx).expect("tail call should emit");
        assert_eq!(emit, "loop_step(aver_rt::AverInt::from_i64(7))");
    }

    #[test]
    fn returns_none_for_unsupported_variant() {
        // Pick a variant the walker doesn't cover — `InterpolatedStr`.
        // (The pipeline contract guarantees `ir::interp_lower` rewrites it
        // away before Rust codegen, so the walker deliberately leaves it in
        // the `_ => None` catch-all; reaching it raw signals fall back to
        // HIR.)
        let interp = span(MirExpr::InterpolatedStr(vec![
            crate::ir::mir::MirStrPart::Literal("x".to_string()),
        ]));
        assert!(emit_mir_expr(&interp, &empty_ctx()).is_none());
    }

    #[test]
    fn emits_empty_map_as_hashmap_new() {
        // Empty map literal.
        let expr = span(MirExpr::MapLiteral(vec![]));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("map should emit");
        assert_eq!(emit, "HashMap::new()");
    }

    #[test]
    fn emits_nonempty_map_as_vec_into_iter_collect() {
        // Non-empty map literal.
        let k1 = span(MirExpr::Literal(span(crate::ast::Literal::Int(1))));
        let v1 = span(MirExpr::Literal(span(crate::ast::Literal::Int(10))));
        let k2 = span(MirExpr::Literal(span(crate::ast::Literal::Int(2))));
        let v2 = span(MirExpr::Literal(span(crate::ast::Literal::Int(20))));
        let expr = span(MirExpr::MapLiteral(vec![(k1, v1), (k2, v2)]));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("map should emit");
        assert_eq!(
            emit,
            "vec![(aver_rt::AverInt::from_i64(1), aver_rt::AverInt::from_i64(10)), (aver_rt::AverInt::from_i64(2), aver_rt::AverInt::from_i64(20))].into_iter().collect::<HashMap<_, _>>()"
        );
    }

    #[test]
    fn emits_try_as_question_mark() {
        // `Try(inner)` → `inner?`.
        let inner = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let expr = span(MirExpr::Try(Box::new(inner)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("try should emit");
        assert_eq!(emit, "aver_rt::AverInt::from_i64(7)?");
    }

    #[test]
    fn emits_try_with_map_err_in_verify_ctx() {
        // Verify-case ctx: the `#[test]` fn returns `Result<(), String>`
        // while generated fns error with generated types (`AverStr`, user
        // error structs/enums), so `Try` must Debug-format the error into
        // a `String` at the `?` boundary — for every error shape, not
        // just `AverStr`.
        let inner = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let expr = span(MirExpr::Try(Box::new(inner)));
        let mut ctx = empty_ctx();
        ctx.try_err_to_string = true;
        let emit = emit_mir_expr(&expr, &ctx).expect("try should emit");
        assert_eq!(
            emit,
            "aver_rt::AverInt::from_i64(7).map_err(|err| format!(\"{:?}\", err))?"
        );
    }

    #[test]
    fn emits_tuple_literal_as_paren_list() {
        // `(7, 9)` tuple.
        let a = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let b = span(MirExpr::Literal(span(crate::ast::Literal::Int(9))));
        let expr = span(MirExpr::Tuple(vec![a, b]));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("tuple should emit");
        assert_eq!(
            emit,
            "(aver_rt::AverInt::from_i64(7), aver_rt::AverInt::from_i64(9))"
        );
    }

    #[test]
    fn emits_bare_independent_product_as_parallel_tuple() {
        // `(7, 9)!` — bare product (no unwrap). No replay (empty ctx),
        // so the parallel `thread::scope` body folds straight into a
        // tuple via `emit_tuple_from_vars`. Byte-identical to HIR's
        // `ResolvedExpr::IndependentProduct` `!` arm.
        let a = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let b = span(MirExpr::Literal(span(crate::ast::Literal::Int(9))));
        let expr = span(MirExpr::IndependentProduct(span(
            crate::ir::mir::MirIndependentProduct {
                items: vec![a, b],
                unwrap_results: false,
            },
        )));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("bare product should emit");
        assert_eq!(
            emit,
            "aver_rt::work::scope(|__s| { let __h0 = (move || aver_rt::AverInt::from_i64(7)); \
             let __h1 = crate::spawn_branch(__s, move || aver_rt::AverInt::from_i64(9)); let __r0 = crate::run_first_branch(__h0).unwrap(); \
             let __r1 = __h1.join().unwrap(); (__r0, __r1) }) "
        );
    }

    #[test]
    fn a_product_reading_locals_freezes_them_the_first_time_its_place_runs() {
        // Both elements read `height`: the product freezes it, once per
        // place, before its threads start (see `aver_rt::freeze`).
        let local = || {
            span(MirExpr::Local(span(MirLocal {
                slot: LocalId(0),
                name: "height".to_string(),
                last_use: false,
            })))
        };
        let expr = span(MirExpr::IndependentProduct(span(
            crate::ir::mir::MirIndependentProduct {
                items: vec![local(), local()],
                unwrap_results: false,
            },
        )));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("product should emit");
        assert!(
            emit.starts_with(
                "{ { static __FROZEN_SITE: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false); \
                 aver_rt::freeze::at_first_fork(&__FROZEN_SITE, |__f| {"
            ),
            "got: {emit}"
        );
        assert_eq!(
            emit.matches("aver_rt::freeze::Probe(&height)").count(),
            1,
            "one walk per capture, however many elements read it: {emit}"
        );
        assert!(emit.contains("aver_rt::work::scope("), "got: {emit}");
    }

    #[test]
    fn emits_unwrap_independent_product_with_cancel_flag() {
        // `(7, 9)?!` — unwrap product. No replay (empty ctx), so the
        // `?!` path emits the shared `__cancel_flag`, one
        // `run_cancelable_branch` spawn per element, joins, then the
        // `emit_parallel_result_tuple_unwrap` fold + trailing `?`.
        // Byte-identical to HIR's `ResolvedExpr::IndependentProduct`
        // `?!` arm.
        let a = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let b = span(MirExpr::Literal(span(crate::ast::Literal::Int(9))));
        let expr = span(MirExpr::IndependentProduct(span(
            crate::ir::mir::MirIndependentProduct {
                items: vec![a, b],
                unwrap_results: true,
            },
        )));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("unwrap product should emit");
        assert!(
            emit.starts_with(
                "{ let __cancel_flag = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false)); \
                 aver_rt::work::scope(|__s| { "
            ),
            "got: {emit}"
        );
        assert!(
            emit.contains("crate::run_cancelable_branch(__cancel_flag0"),
            "got: {emit}"
        );
        assert!(
            emit.contains("crate::run_cancelable_branch(__cancel_flag1"),
            "got: {emit}"
        );
        assert!(
            emit.contains("crate::ParallelBranch::Completed"),
            "got: {emit}"
        );
        assert!(emit.trim_end().ends_with("})? }"), "got: {emit}");
    }

    fn product_reading(reads: &[(&str, bool)]) -> String {
        let items = reads
            .iter()
            .map(|(name, last_use)| {
                span(MirExpr::Local(span(MirLocal {
                    slot: LocalId(if *name == "height" { 0 } else { 1 }),
                    last_use: *last_use,
                    name: name.to_string(),
                })))
            })
            .collect();
        let expr = span(MirExpr::IndependentProduct(span(
            crate::ir::mir::MirIndependentProduct {
                items,
                unwrap_results: false,
            },
        )));
        emit_mir_expr(&expr, &empty_ctx()).expect("product should emit")
    }

    #[test]
    fn independent_product_moves_only_the_final_read_of_a_shared_capture() {
        // Both branches read `height`; only the second holds its final read.
        let emit = product_reading(&[("height", false), ("height", true)]);
        assert!(
            emit.contains("let __h0 = { let height = height.clone(); (move ||"),
            "branch 0 clones before branch 1 takes the original: {emit}"
        );
        assert!(
            emit.contains("let __h1 = { let height = height; crate::spawn_branch(__s, move ||"),
            "branch 1 holds the final read and moves the original: {emit}"
        );
    }

    #[test]
    fn independent_product_moves_a_capture_at_its_last_use() {
        // `(f(table), g(height))!` with `table` read for the last time.
        let emit = product_reading(&[("table", true), ("height", false)]);
        assert!(
            emit.contains("let __h0 = { let table = table; (move ||"),
            "a branch argument at its last use moves into the branch: {emit}"
        );
        assert!(
            emit.contains(
                "let __h1 = { let height = height.clone(); crate::spawn_branch(__s, move ||"
            ),
            "a local read after the product is still cloned: {emit}"
        );
    }

    #[test]
    fn scoped_thread_capture_uses_the_actual_tco_carrier() {
        let local = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "network".to_string(),
        };
        let local_types = HashMap::from([("network".to_string(), Type::named("Network"))]);
        let borrowed = HashSet::from(["network".to_string()]);
        let wrapped = HashSet::from(["network".to_string()]);

        let mut ctx = empty_ctx();
        ctx.local_types = &local_types;
        assert_eq!(
            materialize_scoped_thread_capture("network".to_string(), &local, &ctx),
            "network.clone()",
            "an owned value needs one clone per branch"
        );

        ctx.borrowed_params = &borrowed;
        assert_eq!(
            materialize_scoped_thread_capture("network".to_string(), &local, &ctx),
            "network",
            "an ordinary &T parameter is copied into the branch"
        );

        ctx.borrowed_params = empty_string_set();
        ctx.rc_wrapped = &wrapped;
        assert_eq!(
            materialize_scoped_thread_capture("network".to_string(), &local, &ctx),
            "network.clone()",
            "a self-TCO Shared<T> carrier is cloned"
        );

        ctx.rc_wrapped_are_borrowed_refs = true;
        assert_eq!(
            materialize_scoped_thread_capture("network".to_string(), &local, &ctx),
            "network",
            "a mutual-TCO &T invariant is copied, not cloned into an owned T"
        );
    }

    #[test]
    fn emits_empty_list_as_averlist_empty() {
        let expr = span(MirExpr::List(vec![]));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("list should emit");
        assert_eq!(emit, "aver_rt::AverList::empty()");
    }

    #[test]
    fn emits_nonempty_list_as_one_block() {
        let a = span(MirExpr::Literal(span(crate::ast::Literal::Int(1))));
        let b = span(MirExpr::Literal(span(crate::ast::Literal::Int(2))));
        let expr = span(MirExpr::List(vec![a, b]));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("list should emit");
        assert_eq!(
            emit,
            "aver_rt::AverList::from_array([aver_rt::AverInt::from_i64(1), aver_rt::AverInt::from_i64(2)])"
        );
    }

    #[test]
    fn emits_project_as_dotted_field() {
        // `base.field` projection.
        let local = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "user".to_string(),
        };
        let base = span(MirExpr::Local(span(local)));
        let proj = crate::ir::mir::MirProject {
            base: Box::new(base),
            field: "name".to_string(),
        };
        let expr = span(MirExpr::Project(span(proj)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("project should emit");
        assert!(
            emit.ends_with(".name"),
            "project should end with `.name`, got: {emit}"
        );
    }

    #[test]
    fn emits_result_ok_as_ok_call() {
        // BuiltinCtor::ResultOk → `Ok(arg)`.
        let arg = span(MirExpr::Literal(span(crate::ast::Literal::Int(42))));
        let con = crate::ir::mir::MirConstruct {
            ctor: MirCtor::Builtin(BuiltinCtor::ResultOk),
            args: vec![arg],
        };
        let expr = span(MirExpr::Construct(span(con)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("construct should emit");
        assert_eq!(emit, "Ok(aver_rt::AverInt::from_i64(42))");
    }

    #[test]
    fn emits_option_none_as_bare_none() {
        // BuiltinCtor::OptionNone has no args
        // and emits `None` without parens.
        let con = crate::ir::mir::MirConstruct {
            ctor: MirCtor::Builtin(BuiltinCtor::OptionNone),
            args: vec![],
        };
        let expr = span(MirExpr::Construct(span(con)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("construct should emit");
        assert_eq!(emit, "None");
    }

    #[test]
    fn emits_let_as_block_expr() {
        // `let x = 7; x` → `{ let x @ _ = aver_rt::AverInt::from_i64(7); x }`.
        let value = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let body_local = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "x".to_string(),
        };
        let body = span(MirExpr::Local(span(body_local)));
        let let_node = crate::ir::mir::MirLet {
            binding: LocalId(0),
            binding_name: "x".to_string(),
            value: Box::new(value),
            body: Box::new(body),
        };
        let expr = span(MirExpr::Let(span(let_node)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("let should emit");
        assert_eq!(emit, "{ let x @ _ = aver_rt::AverInt::from_i64(7); x }");
    }

    #[test]
    fn synthetic_let_emits_bare_statement_not_none() {
        // A synthetic Let (intermediate effectful `Stmt::Expr` at non-tail
        // position, or a `_ = effect()` discard) carries an empty
        // `binding_name`. Stage-3 closes the former None gap: the walker
        // now emits the value as a bare statement (`{ value; body }`,
        // result dropped) instead of bailing to HIR.
        let value = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let body = span(MirExpr::Literal(span(crate::ast::Literal::Int(0))));
        let let_node = crate::ir::mir::MirLet {
            binding: LocalId(7),
            binding_name: String::new(),
            value: Box::new(value),
            body: Box::new(body),
        };
        let expr = span(MirExpr::Let(span(let_node)));
        assert_eq!(
            emit_mir_expr(&expr, &empty_ctx()).as_deref(),
            Some("{ aver_rt::AverInt::from_i64(7); aver_rt::AverInt::from_i64(0) }")
        );
    }

    /// Build a symbol table holding one type + one variant ctor.
    /// `scope_prefix == Some("foo")` for module-scoped types.
    fn symbols_with_one_user_ctor(
        scope_prefix: Option<&str>,
        type_name: &str,
        variant_name: &str,
    ) -> SymbolTable {
        use crate::ir::ModuleId;
        use crate::ir::identity::TypeKey;
        use crate::ir::symbol_table::{CtorEntry, ModuleEntry, TypeEntry};
        let mut st = SymbolTable::default();
        st.modules.push(ModuleEntry { prefix: None });
        let key = match scope_prefix {
            Some(p) => TypeKey::in_module(p, type_name),
            None => TypeKey::entry(type_name),
        };
        st.types.push(TypeEntry {
            key,
            module: ModuleId(0),
            index_in_module: 0,
            variants: vec![crate::ir::CtorId(0)],
            is_product: false,
            is_capability_resource: false,
        });
        st.ctors.push(CtorEntry {
            owning_type: crate::ir::TypeId(0),
            name: variant_name.to_string(),
        });
        st
    }

    #[test]
    fn emits_user_ctor_unscoped() {
        // `Shape.Circle(r)` (bare type) →
        // `Shape::Circle(r)`.
        let arg = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let con = crate::ir::mir::MirConstruct {
            ctor: MirCtor::User(crate::ir::CtorId(0)),
            args: vec![arg],
        };
        let expr = span(MirExpr::Construct(span(con)));
        let st = symbols_with_one_user_ctor(None, "Shape", "Circle");
        let prefixes = HashSet::new();
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("user ctor should emit");
        assert_eq!(emit, "Shape::Circle(aver_rt::AverInt::from_i64(7))");
    }

    #[test]
    fn emits_user_ctor_scoped_via_module_prefix() {
        // Dep-module ctor resolved through
        // `module_prefixes` + `module_prefix_to_rust_path`.
        // `ast.Expr.App(x)` → `crate::aver_generated::ast::Expr::App(x)`.
        let arg = span(MirExpr::Literal(span(crate::ast::Literal::Int(1))));
        let con = crate::ir::mir::MirConstruct {
            ctor: MirCtor::User(crate::ir::CtorId(0)),
            args: vec![arg],
        };
        let expr = span(MirExpr::Construct(span(con)));
        let st = symbols_with_one_user_ctor(Some("ast"), "Expr", "App");
        let mut prefixes = HashSet::new();
        prefixes.insert("ast".to_string());
        let ctx = MirEmitCtx::for_test(&st, &prefixes);
        let emit = emit_mir_expr(&expr, &ctx).expect("scoped user ctor should emit");
        assert_eq!(
            emit,
            "crate::aver_generated::ast::Expr::App(aver_rt::AverInt::from_i64(1))"
        );
    }

    #[test]
    fn first_blocker_names_a_top_level_match() {
        // A bare `Match` is an uncovered variant — `first_blocker`
        // must name it "Match" so the coverage histogram reads as a
        // worklist.
        let m = span(MirExpr::Match(span(crate::ir::mir::MirMatch {
            subject: Box::new(span(MirExpr::Literal(span(crate::ast::Literal::Int(0))))),
            arms: vec![],
        })));
        assert!(emit_mir_expr(&m, &empty_ctx()).is_none());
        assert_eq!(first_blocker(&m, &empty_ctx()), Some("Match"));
    }

    #[test]
    fn first_blocker_recurses_to_deepest_builtin_call() {
        // `return (builtinCall(...))` — the outer Return emits cleanly
        // over a covered child, so the blocker the histogram reports
        // must be the *builtin call kind*, not the Return wrapper.
        let call = span(MirExpr::Call(span(MirCall {
            callee: MirCallee::Builtin(crate::ir::BuiltinId(0)),
            args: vec![span(MirExpr::Literal(span(crate::ast::Literal::Int(1))))],
        })));
        let ret = span(MirExpr::Return(Box::new(call)));
        assert!(emit_mir_expr(&ret, &empty_ctx()).is_none());
        assert_eq!(first_blocker(&ret, &empty_ctx()), Some("Call(Builtin)"));
    }

    #[test]
    fn first_blocker_is_none_for_fully_covered_body() {
        // A clean integer literal has no blocker.
        let lit = span(MirExpr::Literal(span(crate::ast::Literal::Int(42))));
        assert!(first_blocker(&lit, &empty_ctx()).is_none());
    }

    /// Minimal `MirFn` carrying just a body — every other field is a
    /// neutral default so the coverage walk (which only reads `body`)
    /// has something well-formed to traverse.
    fn fn_with_body(fn_id: crate::ir::FnId, body: Spanned<MirExpr>) -> crate::ir::mir::MirFn {
        crate::ir::mir::MirFn {
            fn_id,
            name: String::new(),
            params: vec![],
            return_type: String::new(),
            effects: vec![],
            body,
            local_count: 0,
            aliased_slots: std::sync::Arc::new(vec![]),
            repr: crate::ir::mir::MirFnRepr::default(),
        }
    }

    #[test]
    fn coverage_with_blockers_counts_and_buckets() {
        // Build a two-fn program: one emits (a literal), one blocks on
        // Match. The report must read 1 covered / 1 fallback with a
        // single "Match" bucket of count 1.
        let mut program = MirProgram::default();
        let covered_body = span(MirExpr::Literal(span(crate::ast::Literal::Int(7))));
        let blocked_body = span(MirExpr::Match(span(crate::ir::mir::MirMatch {
            subject: Box::new(span(MirExpr::Literal(span(crate::ast::Literal::Int(0))))),
            arms: vec![],
        })));
        program.fns.insert(
            crate::ir::FnId(0),
            fn_with_body(crate::ir::FnId(0), covered_body),
        );
        program.fns.insert(
            crate::ir::FnId(1),
            fn_with_body(crate::ir::FnId(1), blocked_body),
        );

        let (report, blockers) = coverage_report_with_blockers(&program, &empty_ctx());
        assert_eq!(report.total, 2);
        assert_eq!(report.mir_covered, 1);
        assert_eq!(report.hir_fallback, 1);
        assert_eq!(blockers.get("Match"), Some(&1));
    }

    // ── Wave 4 ──────────────────────────────────────────────────────

    /// Build `let a = <a_val>; let b = <b_val>; <body>` as a nested
    /// MIR `Let` chain.
    fn let_chain(
        a: (&str, Spanned<MirExpr>),
        b: (&str, Spanned<MirExpr>),
        body: Spanned<MirExpr>,
    ) -> Spanned<MirExpr> {
        let inner = MirExpr::Let(span(crate::ir::mir::MirLet {
            binding: LocalId(1),
            binding_name: b.0.to_string(),
            value: Box::new(b.1),
            body: Box::new(body),
        }));
        span(MirExpr::Let(span(crate::ir::mir::MirLet {
            binding: LocalId(0),
            binding_name: a.0.to_string(),
            value: Box::new(a.1),
            body: Box::new(span(inner)),
        })))
    }

    #[test]
    fn fn_body_emits_let_chain_as_flat_statement_lines() {
        // A top-level `Let` chain must render as flat `let …;`-lines —
        // the format HIR's `Block` body arm produces — NOT the nested
        // block-expr `{ let a = …; { let b = …; … } }` that an inline
        // `Let` renders. This is the Wave-4 multi-statement boundary.
        let a_local = MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "a".to_string(),
        };
        let body = let_chain(
            ("a", int_lit(1)),
            ("b", int_lit(2)),
            span(MirExpr::Local(span(a_local))),
        );
        let emit = emit_mir_fn_body(&body, &empty_ctx()).expect("let chain emits");
        assert_eq!(
            emit,
            "    crate::cancel_checkpoint();\n    let a @ _ = aver_rt::AverInt::from_i64(1);\n    let b @ _ = aver_rt::AverInt::from_i64(2);\n    a"
        );
    }

    #[test]
    fn fn_body_emits_discarded_intermediate_as_bare_statement() {
        // A discarded intermediate (`Stmt::Expr` at non-tail position, or
        // a `_ = effect()` discard) is modeled as a `Let` with an EMPTY
        // `binding_name`. It must render as a bare `value;` statement (the
        // value evaluated, result dropped) — the mirror of HIR's non-last
        // `ResolvedStmt::Expr` arm — NOT fall back to HIR. This is the
        // dominant Stage-3 None gap.
        //
        // Shape: `g = <1>; <2 discarded>; g`
        let g_local = MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "g".to_string(),
        };
        let body = let_chain(
            ("g", int_lit(1)),
            ("", int_lit(2)), // discarded intermediate — empty binding_name
            span(MirExpr::Local(span(g_local))),
        );
        let emit = emit_mir_fn_body(&body, &empty_ctx()).expect("discarded stmt emits");
        assert_eq!(
            emit,
            "    crate::cancel_checkpoint();\n    let g @ _ = aver_rt::AverInt::from_i64(1);\n    aver_rt::AverInt::from_i64(2);\n    g"
        );
    }

    #[test]
    fn fn_body_emits_leading_discarded_statement() {
        // A body whose FIRST statement is a discard (empty binding_name)
        // must still take the flat path (no first-binding guard) and emit
        // the leading bare statement.
        //
        // Shape: `<1 discarded>; g = <2>; g`
        let g_local = MirLocal {
            slot: LocalId(1),
            last_use: true,
            name: "g".to_string(),
        };
        let body = let_chain(
            ("", int_lit(1)), // leading discard
            ("g", int_lit(2)),
            span(MirExpr::Local(span(g_local))),
        );
        let emit = emit_mir_fn_body(&body, &empty_ctx()).expect("leading discard emits");
        assert_eq!(
            emit,
            "    crate::cancel_checkpoint();\n    aver_rt::AverInt::from_i64(1);\n    let g @ _ = aver_rt::AverInt::from_i64(2);\n    g"
        );
    }

    // ── Owning positions over a borrowed param ──────────────────────
    //
    // A borrowed param is `&T` in the signature, so every position that
    // has to hand back an owned value materialises one. The differential
    // suite proves the emitted project builds and agrees with the VM;
    // these are the same rules at walker resolution, cheap enough to run
    // on every `cargo test`.
    //
    // `ctx_over` deliberately lacks a full `CodegenContext`, so these unit
    // cases cannot prove Copy-field discovery or capability-resource
    // identity. The build-and-run differential tests cover those production
    // facts; here we pin the central borrowed→owned transition cheaply.

    /// A read of the named local (`last_use`, so nothing but the borrow
    /// policy can ask for a clone).
    fn read(name: &str, slot: u32) -> Spanned<MirExpr> {
        span(MirExpr::Local(span(MirLocal {
            slot: LocalId(slot),
            last_use: true,
            name: name.to_string(),
        })))
    }

    /// `base.field`.
    fn project(base: Spanned<MirExpr>, field: &str) -> Spanned<MirExpr> {
        span(MirExpr::Project(span(crate::ir::mir::MirProject {
            base: Box::new(base),
            field: field.to_string(),
        })))
    }

    /// A policy whose only borrowed param is `name`.
    fn borrowed_param_policy(name: &str) -> MirFnEmitPolicy {
        let mut policy = MirFnEmitPolicy::empty();
        policy.borrowed_params.insert(name.to_string());
        policy
    }

    /// A ctx over `policy` — the borrow-field plumbing of `empty_ctx`
    /// with a real `borrowed_params` set behind it. `codegen` stays
    /// `None` and `local_types` stays empty; see the section note above
    /// for what that costs.
    fn ctx_over(policy: &MirFnEmitPolicy) -> MirEmitCtx<'_> {
        use std::sync::OnceLock;
        static SYMBOLS: OnceLock<SymbolTable> = OnceLock::new();
        static PREFIXES: OnceLock<HashSet<String>> = OnceLock::new();
        static BUILTINS: OnceLock<Vec<String>> = OnceLock::new();
        MirEmitCtx {
            symbol_table: SYMBOLS.get_or_init(SymbolTable::default),
            module_prefixes: PREFIXES.get_or_init(HashSet::new),
            codegen: None,
            local_types: &policy.local_types,
            rc_wrapped: &policy.rc_wrapped,
            rc_wrapped_are_borrowed_refs: false,
            borrowed_params: &policy.borrowed_params,
            lent_options: &policy.lent_options,
            ret_bindings: &policy.ret_bindings,
            loop_carried_params: empty_string_set(),
            owned_params: &policy.owned_params,
            current_module_scope: policy.current_module_scope.as_deref(),
            mir_builtins: BUILTINS.get_or_init(Vec::new),
            bare: &policy.bare,
            try_err_to_string: false,
            movable_projections: &policy.movable_projections,
            taken_fields: &policy.taken_fields,
            moved_roots: &policy.moved_roots,
            moved_paths: &policy.moved_paths,
            list_slot: None,
            record_alias: None,
            taken_vector: None,
            early_moves: &policy.early_moves,
            early_move: None,
            lent_elements: &[],
            self_loop: None,
            lent_rebinds: &[],
            reuse_tokens: &[],
        }
    }

    fn list_literal_one() -> Spanned<MirExpr> {
        span_ty(
            MirExpr::List(vec![int_lit(1)]),
            Type::List(Box::new(Type::Int)),
        )
    }

    fn borrowed_list_read(name: &str, slot: u32) -> Spanned<MirExpr> {
        span_ty(
            MirExpr::Local(span(MirLocal {
                slot: LocalId(slot),
                last_use: false,
                name: name.to_string(),
            })),
            Type::List(Box::new(Type::Int)),
        )
    }

    #[test]
    fn equality_borrows_owned_lhs_when_rhs_is_a_borrowed_param() {
        let policy = borrowed_param_policy("other");
        let ctx = ctx_over(&policy);
        let expr = span(MirExpr::BinOp(span(MirBinOp {
            op: BinOp::Eq,
            lhs: Box::new(list_literal_one()),
            rhs: Box::new(borrowed_list_read("other", 0)),
        })));

        assert_eq!(
            emit_mir_expr(&expr, &ctx).expect("equality emits"),
            "(&(aver_rt::AverIntList::from_vec(vec![aver_rt::AverInt::from_i64(1)])) == other)"
        );
    }

    #[test]
    fn inequality_borrows_owned_rhs_when_lhs_is_a_borrowed_param() {
        let policy = borrowed_param_policy("other");
        let ctx = ctx_over(&policy);
        let expr = span(MirExpr::BinOp(span(MirBinOp {
            op: BinOp::Neq,
            lhs: Box::new(borrowed_list_read("other", 0)),
            rhs: Box::new(list_literal_one()),
        })));

        assert_eq!(
            emit_mir_expr(&expr, &ctx).expect("inequality emits"),
            "(other != &(aver_rt::AverIntList::from_vec(vec![aver_rt::AverInt::from_i64(1)])))"
        );
    }

    #[test]
    fn equality_between_two_borrowed_params_stays_direct() {
        let mut policy = borrowed_param_policy("left");
        policy.borrowed_params.insert("right".to_string());
        let ctx = ctx_over(&policy);
        let expr = span(MirExpr::BinOp(span(MirBinOp {
            op: BinOp::Eq,
            lhs: Box::new(borrowed_list_read("left", 0)),
            rhs: Box::new(borrowed_list_read("right", 1)),
        })));

        assert_eq!(
            emit_mir_expr(&expr, &ctx).expect("equality emits"),
            "(left == right)"
        );
    }

    #[test]
    fn tail_field_read_through_a_borrowed_param_clones_at_any_depth() {
        // `s.piece.kind` is behind the same shared reference `s.piece` is,
        // so a rule that only looks one level down leaves the nested read
        // raw and rustc rejects the move out of `&S`.
        let policy = borrowed_param_policy("s");
        let ctx = ctx_over(&policy);
        let one = project(read("s", 0), "piece");
        assert_eq!(
            emit_mir_fn_body(&one, &ctx).expect("depth-1 tail emits"),
            "    crate::cancel_checkpoint();\n    s.piece.clone()"
        );
        let two = project(project(read("s", 0), "piece"), "kind");
        assert_eq!(
            emit_mir_fn_body(&two, &ctx).expect("depth-2 tail emits"),
            "    crate::cancel_checkpoint();\n    s.piece.kind.clone()"
        );
    }

    #[test]
    fn let_binding_of_a_borrowed_param_read_owns_what_it_names() {
        // Naming the value does not change what the fn may do with it:
        // `kept = outcome` then `kept` has to return by value exactly as
        // `outcome` alone does, and `k = s.piece.kind` has to own the
        // field it named.
        let policy = borrowed_param_policy("s");
        let ctx = ctx_over(&policy);
        let body = let_chain(
            ("kept", read("s", 0)),
            ("k", project(project(read("s", 0), "piece"), "kind")),
            read("kept", 1),
        );
        assert_eq!(
            emit_mir_fn_body(&body, &ctx).expect("binding chain emits"),
            "    crate::cancel_checkpoint();\n    let kept @ _ = s.clone();\n    let k @ _ = s.piece.kind.clone();\n    kept"
        );
    }

    #[test]
    fn owning_positions_move_final_locals_and_clone_projections_conservatively() {
        // A final owned local moves directly. Non-Copy projections clone even
        // when their root is final-use; eliminating those clones needs a
        // separate proof that partially moving the aggregate is safe.
        let policy = borrowed_param_policy("other");
        let ctx = ctx_over(&policy);
        let body = let_chain(
            ("kept", read("s", 0)),
            ("k", project(project(read("s", 0), "piece"), "kind")),
            project(read("s", 0), "tag"),
        );
        assert_eq!(
            emit_mir_fn_body(&body, &ctx).expect("binding chain emits"),
            "    crate::cancel_checkpoint();\n    let kept @ _ = s;\n    let k @ _ = s.piece.kind.clone();\n    s.tag.clone()"
        );
    }

    #[test]
    fn inline_discarded_let_renders_as_bare_block_statement() {
        // An inline `Let` with an empty binding_name (discard not at the
        // body top-level) renders as `{ value; body }` — bare statement,
        // result dropped — not a `let _ = …`.
        let value = int_lit(7);
        let body_local = MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "x".to_string(),
        };
        let let_node = crate::ir::mir::MirLet {
            binding: LocalId(0),
            binding_name: String::new(),
            value: Box::new(value),
            body: Box::new(span(MirExpr::Local(span(body_local)))),
        };
        let expr = span(MirExpr::Let(span(let_node)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("inline discard emits");
        assert_eq!(emit, "{ aver_rt::AverInt::from_i64(7); x }");
    }

    #[test]
    fn inline_let_still_renders_as_block_expr() {
        // An inline `Let` (NOT at top-level body position) still renders
        // as a nested block-expr — only the fn-body path flattens.
        let value = int_lit(7);
        let body_local = MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "x".to_string(),
        };
        let let_node = crate::ir::mir::MirLet {
            binding: LocalId(0),
            binding_name: "x".to_string(),
            value: Box::new(value),
            body: Box::new(span(MirExpr::Local(span(body_local)))),
        };
        let expr = span(MirExpr::Let(span(let_node)));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("inline let emits");
        assert_eq!(emit, "{ let x @ _ = aver_rt::AverInt::from_i64(7); x }");
    }

    #[test]
    fn neg_folded_int_literal_emits_signed_from_i64() {
        // `const_fold` collapses `Neg(Int(5))` → `Literal(-5)`; the walker
        // emits the already-signed `AverInt::from_i64(-5)` directly — no
        // `(-…)` re-wrap, since `AverInt` has no std `Neg`.
        let expr = span(MirExpr::Literal(span(crate::ast::Literal::Int(-5))));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("neg int literal emits");
        assert_eq!(emit, "aver_rt::AverInt::from_i64(-5)");
    }

    #[test]
    fn neg_folded_float_literal_re_wraps_like_hir_neg() {
        // `Neg(Float(273.15))` folds to `Literal(-273.15)`; re-wrap to
        // `(-273.15f64)` to match HIR's `(-273.15f64)`.
        let expr = span(MirExpr::Literal(span(crate::ast::Literal::Float(-273.15))));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("neg float literal emits");
        assert_eq!(emit, "(-273.15f64)");
    }

    #[test]
    fn positive_literals_unchanged_by_neg_rewrap() {
        // Positive literals are never wrapped.
        let i = span(MirExpr::Literal(span(crate::ast::Literal::Int(5))));
        assert_eq!(
            emit_mir_expr(&i, &empty_ctx()).as_deref(),
            Some("aver_rt::AverInt::from_i64(5)")
        );
        let f = span(MirExpr::Literal(span(crate::ast::Literal::Float(1.5))));
        assert_eq!(emit_mir_expr(&f, &empty_ctx()).as_deref(), Some("1.5f64"));
    }

    /// Build an `IfThenElse` with a comparison `cond` of the given op
    /// over two named Int locals, and `Int` literal branches.
    fn if_compare(op: BinOp) -> Spanned<MirExpr> {
        let lhs = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "code".to_string(),
        };
        let cond = MirExpr::BinOp(span(crate::ir::mir::MirBinOp {
            op,
            lhs: Box::new(span_ty(MirExpr::Local(span(lhs)), Type::Int)),
            rhs: Box::new(int_lit(48)),
        }));
        span(MirExpr::IfThenElse(span(crate::ir::mir::MirIfThenElse {
            cond: Box::new(span(cond)),
            then_branch: Box::new(int_lit(1)),
            else_branch: Box::new(int_lit(0)),
        })))
    }

    #[test]
    fn if_then_else_keeps_lt_canonical_no_swap() {
        // `<` is canonical (invert=false): keep operator, branches in
        // source order.
        let emit = emit_mir_expr(&if_compare(BinOp::Lt), &empty_ctx()).expect("if emits");
        assert_eq!(
            emit,
            "if (code < aver_rt::AverInt::from_i64(48)) { aver_rt::AverInt::from_i64(1) } else { aver_rt::AverInt::from_i64(0) }"
        );
    }

    #[test]
    fn if_then_else_inverts_gte_to_lt_and_swaps_branches() {
        // `>=` → HIR canonicalizes to `<` + invert (swap branches):
        // `if (code < 48) { else_branch } else { then_branch }`.
        let emit = emit_mir_expr(&if_compare(BinOp::Gte), &empty_ctx()).expect("if emits");
        assert_eq!(
            emit,
            "if (code < aver_rt::AverInt::from_i64(48)) { aver_rt::AverInt::from_i64(0) } else { aver_rt::AverInt::from_i64(1) }"
        );
    }

    #[test]
    fn if_then_else_inverts_lte_to_gt_and_swaps_branches() {
        let emit = emit_mir_expr(&if_compare(BinOp::Lte), &empty_ctx()).expect("if emits");
        assert_eq!(
            emit,
            "if (code > aver_rt::AverInt::from_i64(48)) { aver_rt::AverInt::from_i64(0) } else { aver_rt::AverInt::from_i64(1) }"
        );
    }

    #[test]
    fn if_then_else_inverts_neq_to_eq_and_swaps_branches() {
        let emit = emit_mir_expr(&if_compare(BinOp::Neq), &empty_ctx()).expect("if emits");
        assert_eq!(
            emit,
            "if (code == aver_rt::AverInt::from_i64(48)) { aver_rt::AverInt::from_i64(0) } else { aver_rt::AverInt::from_i64(1) }"
        );
    }

    #[test]
    fn if_then_else_cond_aligns_string_literal_like_expression_equality() {
        // The `if` lowering of a boolean match goes through the same
        // equality emitter as a plain expression (#1037 / #1060), so a
        // string literal on one side derefs the other side exactly as
        // `name == "_"` does outside a match subject.
        let name = MirLocal {
            slot: LocalId(0),
            last_use: false,
            name: "name".to_string(),
        };
        let cond = MirExpr::BinOp(span(crate::ir::mir::MirBinOp {
            op: BinOp::Eq,
            lhs: Box::new(span_ty(MirExpr::Local(span(name)), Type::Str)),
            rhs: Box::new(span_ty(
                MirExpr::Literal(span(crate::ast::Literal::Str("_".to_string()))),
                Type::Str,
            )),
        }));
        let expr = span(MirExpr::IfThenElse(span(crate::ir::mir::MirIfThenElse {
            cond: Box::new(span(cond)),
            then_branch: Box::new(int_lit(1)),
            else_branch: Box::new(int_lit(0)),
        })));
        let emit = emit_mir_expr(&expr, &empty_ctx()).expect("if emits");
        assert_eq!(
            emit,
            "if (&*name == \"_\") { aver_rt::AverInt::from_i64(1) } else { aver_rt::AverInt::from_i64(0) }"
        );
    }
}
