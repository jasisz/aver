//! Top-level wasm module assembly.
//!
//! Walks post-pipeline IR, assembles a wasm-gc module:
//!
//! 1. **Type section**, two layers in order:
//!    - User-type slots (records, variant constructors) — assigned by
//!      `TypeRegistry::build` so emit sites already know their indices.
//!    - Function types — one per Aver fn, plus type-0 reserved for
//!      `_start: () -> ()`.
//! 2. **Function section** — one entry per Aver fn referencing the
//!    function-type idx assigned in step 1.
//! 3. **Export section** — `_start` (always at fn idx 0) plus every
//!    user fn by name.
//! 4. **Code section** — `_start` calls `main` and drops any return
//!    value; every user fn gets its body from the MIR body emitter
//!    (`body::emit_fn_body_via_mir`), the only body emitter (decision
//!    `MirEmitterIsTheOnlyEmitter`). A residual function gets an `unreachable`
//!    trap stub for the rare shape MIR does not cover (a first-class fn value
//!    with no funcref-table slot — a builtin/variant `FnValue` or a let-bound
//!    fn-value call).
//!
//! First-class `Fn` values lower to an `i32` dense index into a single
//! funcref table (table 0); `Fn`-param calls dispatch via
//! `call_indirect`. The Table section (after Function) sizes the table,
//! the Element section (after Export) initialises it, and the per-sig
//! `call_indirect` functypes are pre-registered in the Type section.
//!
//! Validation runs `wasmparser` with GC + tail-call features before
//! returning bytes.

use std::collections::HashMap;

use wasm_encoder::{
    CodeSection, ConstExpr, DataCountSection, DataSection, ElementSection, Elements, EntityType,
    ExportKind, ExportSection, Function, FunctionSection, HeapType, ImportSection, Instruction,
    Module, RefType, TableSection, TableType, TypeSection, ValType,
};

use super::WasmGcError;
use super::body::eq_helpers::{EqHelperRegistry, EqKind};
#[allow(dead_code)]
struct Wasip2Globals {
    /// Global idx of the bump-allocator cursor backing
    /// `cabi_realloc` — Phase 1.3.1. Always allocated when this
    /// struct is constructed (i.e., wasip2 imports active). Initial
    /// value `65536` (start of page 2): page 1 stays as the
    /// transient transport buffer for `__rt_string_to_lm` /
    /// `Console.*` writes; persistent `cabi_realloc` allocations
    /// grow upward from page 2.
    bump_alloc_ptr: u32,
    /// Global idx caching the `wasi:cli/stdout.get-stdout` resource
    /// handle, lazy-initialised on first use. `None` when the program
    /// does not register `Console.print` (the only effect that calls
    /// `get-stdout`). Phase 1.2b1.5 is the consumer.
    stdout_handle: Option<u32>,
    /// Same shape, for `wasi:cli/stderr.get-stderr`. Populated when
    /// `Console.error` or `Console.warn` is registered.
    stderr_handle: Option<u32>,
    /// Same shape, for `wasi:cli/stdin.get-stdin`. Populated when
    /// `Console.readLine` is registered. The resource is program-
    /// lifetime — wasmtime cleans up at component exit, so we never
    /// emit `[resource-drop]input-stream` for it.
    stdin_handle: Option<u32>,
    /// Phase 1.5.1 — caches the first `wasi:filesystem/preopens.
    /// get-directories` entry's descriptor handle. Populated when
    /// any `Disk.*` is registered. -1 sentinel = "not yet
    /// fetched" or "no preopens"; helpers retry fetch on -1.
    disk_preopen_handle: Option<u32>,
    /// The descriptor `Disk.readBytesAt` keeps open between calls (-1 when
    /// none) and the path it was opened for (null when none). Populated when
    /// `Disk.readBytesAt` is registered; see `ReadAtHandle`.
    read_at_fd: Option<u32>,
    read_at_path: Option<u32>,
    /// Phase 4 (0.20) — caches the `wasi:sockets/instance-network.
    /// instance-network` handle for the program's lifetime. -1
    /// sentinel = "not yet fetched". Populated when any Tcp.*
    /// effect that needs a network capability is registered
    /// (`Tcp.connect`, `Tcp.send`, `Tcp.ping`). Never dropped —
    /// wasmtime releases at component exit.
    network_handle: Option<u32>,
    /// Phase 4 (0.20) — connection-pool array reference. Initialised
    /// to `ref.null $tcp_pool` and lazy-allocated to
    /// `array.new_default $tcp_pool 256` on the first call into the
    /// connect/send pipeline. Holds `(ref null $tcp_slot)` entries
    /// indexed by integer parsed out of `Tcp.Connection.id`
    /// (`"tcp-N"`). Populated whenever the TCP pool slot type
    /// (`tcp_pool_type_idx`) is allocated by `TypeRegistry`.
    tcp_pool: Option<u32>,
    /// Phase 4 (0.20) — monotonic counter for the next pool slot
    /// allocation. Starts at `0`, bumps after each `Tcp.connect`
    /// success. Wraps modulo 256 (pool capacity); a `Tcp.connect`
    /// past 256 live connections will reuse a stale slot today —
    /// good enough for v1, exhaustion handling lands as a follow-up
    /// once the pipeline is real.
    tcp_next_id: Option<u32>,
}
use super::body::hash_helpers::{HashHelperRegistry, HashKind};
use super::body::{FnEntry, FnMap, emit_fn_body_via_mir};
use super::builtins::case_tables::{CaseBlob, CaseWiring};
use super::builtins::{BuiltinName, BuiltinRegistry};
use super::effects::{EffectName, EffectRegistry};
use super::maps::MapHelperRegistry;
use super::types::{
    TypeRegistry, fn_uses_bits, fn_uses_float_bits, fn_uses_pop_count, fn_uses_sample_hash,
    param_types_with_repr, record_struct_type, return_results_with_repr,
};
use super::wasip2_disk_bytes::{
    DiskReadBytesIndices, DiskSizeIndices, DiskWriteBytesIndices, emit_disk_read_bytes,
    emit_disk_size, emit_disk_write_bytes,
};
use super::wasip2_disk_read_at::{DiskReadBytesAtIndices, emit_disk_read_bytes_at};
use super::wasip2_helpers::{
    CabiReallocIndices, ConsoleReadLineIndices, DecodeListStringIndices, DiskExistsIndices,
    DiskListDirIndices, DiskReadTextIndices, DiskSimplePathOpIndices, DiskSyncIndices,
    DiskWriteTextIndices, EnvGetLookupIndices, FormatIso8601Indices, TimeSleepIndices,
    emit_cabi_realloc, emit_console_read_line, emit_decode_list_string, emit_disk_exists,
    emit_disk_list_dir, emit_disk_read_text, emit_disk_simple_path_op, emit_disk_sync,
    emit_disk_write_text, emit_env_get_lookup, emit_format_iso8601, emit_time_sleep,
};
use super::wat_helper;
use crate::types::Type as AverType;

use crate::ast::{FnDef, TopLevel, TypeDef};

/// Emit a trap-stub body into `func`: just `unreachable; end`.
///
/// A stub is SILENT — the module compiles clean and traps at runtime —
/// so a fn the MIR body emitter gives up on is a compile error naming the
/// fn and what it contains (see the refusal after the caller_fn
/// pre-pass). The one fn that still gets a stub is a proof helper reading
/// a `BranchPath`, which nothing compiled to wasm-gc can call;
/// `AVER_WASMGC_REQUIRE_MIR=1` refuses that one too. `unreachable` is a
/// polymorphic stack-type instruction, so it validates for ANY fn
/// signature with zero extra locals.
fn emit_trap_stub_body(func: &mut Function) {
    func.instruction(&Instruction::Unreachable);
    func.instruction(&Instruction::End);
}

/// Which functions of a build go without a twin (`super::twins`).
#[derive(Clone, Copy)]
enum Certify<'a> {
    /// A plain build: every function may have one.
    Off,
    /// A `--certify` build's first pass: none of the functions the
    /// certificate plan printer may print.
    MayPrint,
    /// A `--certify` build's second pass: none of the functions the first
    /// pass kept for the certificate.
    Kept(&'a std::collections::HashSet<String>),
}

type ModuleOutput = (Vec<u8>, usize, crate::codegen::cert::ModulePlans);

/// Emit the module. A `--certify` build keeps every function the certificate
/// plan printer prints in its ordinary form, without a twin; which functions
/// those are is known only once their bodies are emitted, after the twins are
/// planned. So it emits the module twice: first with no twin for any function
/// the printer may print, then with no twin only for the functions the first
/// pass kept. A function the certificate declines thus runs as it runs in a
/// plain build. The second pass keeps the same functions (their bodies call
/// no twin, so no other twin changes them); should it not, the first pass's
/// module is the answer.
#[allow(clippy::too_many_arguments)]
pub(super) fn emit_module_with(
    items: &[TopLevel],
    handler_name: Option<&str>,
    target: super::TargetMode,
    type_aliases: &HashMap<String, String>,
    capability_wit_plan: Option<&crate::codegen::wasip2::CapabilityWitPlan>,
    capability_wasm_gc_plan: Option<&super::CapabilityWasmGcPlan>,
    packed_sequences_enabled: bool,
    certify: bool,
    fn_exports: super::FnExports,
) -> Result<ModuleOutput, WasmGcError> {
    let pass = |certify| {
        emit_module_pass(
            items,
            handler_name,
            target,
            type_aliases,
            capability_wit_plan,
            capability_wasm_gc_plan,
            packed_sequences_enabled,
            certify,
            fn_exports,
        )
    };
    if !certify {
        return pass(Certify::Off).map(|(out, _)| out);
    }
    let (first, kept) = pass(Certify::MayPrint)?;
    let (second, kept_again) = pass(Certify::Kept(&kept))?;
    Ok(if kept_again == kept { second } else { first })
}

/// One emission of the module, with the names of the functions it keeps for
/// the certificate (empty unless `certify` asks).
#[allow(clippy::too_many_arguments)]
fn emit_module_pass(
    items: &[TopLevel],
    handler_name: Option<&str>,
    target: super::TargetMode,
    type_aliases: &HashMap<String, String>,
    capability_wit_plan: Option<&crate::codegen::wasip2::CapabilityWitPlan>,
    capability_wasm_gc_plan: Option<&super::CapabilityWasmGcPlan>,
    packed_sequences_enabled: bool,
    twins_for: Certify<'_>,
    fn_exports: super::FnExports,
) -> Result<(ModuleOutput, std::collections::HashSet<String>), WasmGcError> {
    let certify = !matches!(twins_for, Certify::Off);
    // Plain builds keep a list's length in its cells; a `--certify` build
    // keeps the two-field cell its certificate's wall proves, and so does
    // any build under `AVER_NO_COUNTED_LISTS=1`.
    let _counted_lists = super::lists::CountedLists::set(
        !certify && std::env::var_os("AVER_NO_COUNTED_LISTS").is_none(),
    );
    // Plain raw wasm-gc builds hold a packed refinement (`Bytes`) as a view
    // of an array, so `drop` and `take` share it. A `--certify` build keeps
    // the array its certificate's wall proves; so does a wasip2 component,
    // whose host bridges move `Bytes` as arrays; and so does any build under
    // `AVER_NO_BYTES_VIEWS=1`.
    let _packed_views = super::packed_sequences::PackedViews::set(
        !certify
            && matches!(target, super::TargetMode::AverBridge)
            && std::env::var_os("AVER_NO_BYTES_VIEWS").is_none(),
    );
    // A `String` param a self loop grows by appending is held as a buffer,
    // except in a `--certify` build (`body/from_mir/str_builder.rs`).
    super::body::set_string_builders(!certify);
    super::body::set_word_mul_fast(!certify && std::env::var_os("AVER_NO_WORD_MUL").is_none());
    // The fns the build keeps for the certificate: none in a plain build, the
    // printer's superset on a first pass, the kept ones on the second.
    let for_certificate = |fd: &FnDef| match twins_for {
        Certify::Off => false,
        Certify::MayPrint => crate::ir::cert_shape::printer_may_admit(fd),
        Certify::Kept(kept) => kept.contains(&fd.name),
    };
    // A module-level binding read from a fn body has no global to read on
    // wasm-gc; its value is substituted where it is read (`top_level.rs`).
    let inlined_items = super::top_level::inline_module_bindings(items)?;
    let items: &[TopLevel] = inlined_items.as_deref().unwrap_or(items);
    let fn_defs: Vec<&FnDef> = items
        .iter()
        .filter_map(|it| match it {
            TopLevel::FnDef(fd) => Some(fd),
            _ => None,
        })
        .collect();

    let view = super::view::WasmGcLinkedView::build(
        items,
        &fn_defs,
        capability_wit_plan,
        capability_wasm_gc_plan,
    )?;
    let mut symbol_table = view.symbol_table;
    let mut resolved_fn_defs = view.resolved_fn_defs;

    let capability_resources = capability_wasm_gc_plan
        .map(|plan| plan.resource_types().iter().cloned().collect())
        .unwrap_or_default();
    let force_bignum = capability_wasm_gc_plan.is_some_and(|plan| plan.force_bignum());
    let mut capability_boundary_types = capability_wasm_gc_plan
        .map(|plan| plan.boundary_type_strings())
        .unwrap_or_default();
    // Job bodies come from the program on both targets. Scheduling is a
    // separate host ABI on wasm-gc. The task and payload types can be spelled nowhere else
    // in the program, so the registry is told about them here.
    let job_kinds: &[crate::capability::work::JobKindPlan] =
        match (capability_wasm_gc_plan, capability_wit_plan) {
            (Some(plan), _) if matches!(target, super::TargetMode::AverBridge) => plan.job_kinds(),
            (_, Some(plan)) if matches!(target, super::TargetMode::Wasip2) => {
                capability_boundary_types.extend(plan.job_boundary_type_strings());
                plan.job_kinds()
            }
            _ => &[],
        };
    // jasisz/aver#1329 — the one wait of a turn carries its whole wait set
    // across the boundary, and a program can perform it without ever
    // annotating the map: `Wait.poll({}, 0)` is a complete call. Name the
    // types here so the registry always has a slot for them.
    if fn_defs.iter().any(|fd| {
        fd.effects
            .iter()
            .any(|effect| effect.node == crate::capability::work::WAIT_POLL)
    }) {
        // The key is whatever this program keys its waits by, and `Int` for a
        // program that never chose another. Everything downstream — the
        // import's parameter type, the factories the host answers through,
        // the ABI helpers an external host walks the set with — is named from
        // this one reading.
        let key = crate::capability::work::wait_key_type(items, &[])
            .unwrap_or(crate::ast::Type::Int)
            .display();
        // The wasip2 lowering of `Wait.poll` reads the wait set through the
        // `Map<Int, Wait.Item>` slots it names directly, so a key of another
        // type has no lowering there. Say so here, where the target and the
        // key are both known, rather than let the wiring fail later on a
        // missing helper index.
        if key != "Int" && matches!(target, super::TargetMode::Wasip2) {
            return Err(WasmGcError::Validation(format!(
                "Wait.poll keyed by '{key}' has no --target wasip2 lowering; wait by 'Int' for this target, or compile this program to --target wasm-gc"
            )));
        }
        capability_boundary_types.extend([
            format!("Map<{key},Wait.Item>"),
            "Wait.Item".to_string(),
            format!("List<{key}>"),
            format!("Result<List<{key}>,String>"),
        ]);
        // The decimal bridge an external host moves a full-ℤ `Int` through
        // answers this, and a key can carry an `Int` inside it. Only a program
        // an external host drives has that bridge, so a wasip2 component
        // interns exactly the wait types it interned before.
        if matches!(target, super::TargetMode::AverBridge) {
            capability_boundary_types.push("Result<Int,String>".to_string());
        }
    }
    let mut registry = TypeRegistry::build_with_handler_and_capabilities(
        items,
        &resolved_fn_defs,
        handler_name.is_some(),
        capability_resources,
        force_bignum,
        &capability_boundary_types,
        job_kinds,
        certify,
    );
    // Identity-preserving qualified spellings for sole-declarer dep types,
    // derived by `flatten_multimodule` from its collision info. Entry-side
    // qualified annotation stamps (`o: Dep.Octets`) survive into codegen,
    // so the name-keyed representation lookups resolve them through this
    // map. Empty for single-module programs.
    registry.set_type_name_aliases(type_aliases.clone());
    // The contract layouts, under the canonical names the provider ABI's
    // helpers are named after. The flattened program spells a dependency's
    // type bare; the contract, and therefore the host, spells it out.
    if let Some(plan) = capability_wasm_gc_plan {
        registry.set_capability_boundary_layouts(plan.boundary_layouts().clone());
    }
    registry.install_capability_resource_aliases();
    // A value whose type no signature, field or annotation spells — a
    // `List.zip` result used straight in `main` — gets its slot from the
    // checker's stamp, appended after everything discovered above.
    registry.register_body_value_types(&resolved_fn_defs);

    // Lower the post-link resolved fns to MIR and run the shared
    // `optimize` pipeline — the SAME six passes the VM consumes
    // (`ir::mir::optimize`). MIR is the only codegen path. Hoisted to
    // before the type section so the address-taken-fn scan + the
    // `call_indirect` functype pre-registration (first-class `Fn`
    // support) can run while `next_type_idx` is still being assembled;
    // the body-emit loop below reads it back.
    //
    // The body walk emits the optimized form for the variants it
    // covers; the shape it does NOT cover is a let-bound first-class fn
    // value or a builtin/variant `FnValue` (no funcref-table slot),
    // for which it returns `None`. Such fns get a `unreachable`
    // trap-stub body (`emit_trap_stub_body`).
    // ETAP-2 carrier-`i64`: derive the per-carrier-type proven bound ONCE,
    // up front. The wasm-gc input `items` is the already-FLATTENED program
    // (`flatten_multimodule` inlined every dep into entry scope, mirroring
    // this view's `SymbolTable::build(items, &[])`), so the carrier type +
    // its smart constructor both live in `entry_items` and `dep_modules` is
    // empty. The same table feeds (a) the MIR `bare_i64` rewrite (an
    // optional per-slot raw-i64 perf path, gated off in this slice) AND (b)
    // the type registry's `eligible_carriers` set, which is THE size lever:
    // every eligible carrier erases to a native `i64` in `aver_to_wasm`. An
    // empty table (no opaque-bounded carrier) keeps the pre-slice all-`Int`
    // lowering byte-for-byte.
    let carrier_intervals = {
        let empty_prefixes: std::collections::HashSet<String> = std::collections::HashSet::new();
        let empty_recursive: std::collections::HashSet<crate::ir::FnId> =
            std::collections::HashSet::new();
        let inputs = crate::codegen::proof_lower::ProofLowerInputs {
            entry_items: items,
            dep_modules: &[],
            module_prefixes: &empty_prefixes,
            recursive_fns: &empty_recursive,
            symbol_table: &symbol_table,
            program_shape: None,
            scope: None,
            plans_root: None,
            proof_command: false,
        };
        crate::codegen::proof_lower::carrier_interval_table(&inputs)
    };
    // The codegen size lever: a carrier whose proven bound is recognized AND
    // `fits_i64` erases to native `i64` everywhere it appears (slots, record
    // fields, Option/Result payloads, `Vector<Carrier>` elements). A bound
    // too wide for `i64` (or an unrecognized invariant, already omitted from
    // the table upstream) is excluded here, so the carrier stays `$AverInt`.
    //
    // `AVER_NO_CARRIER_I64=1` is the differential / size-measurement escape
    // hatch: it forces the all-`$AverInt` carrier representation (empty
    // eligible set), so a coords-heavy toy can be compiled both ways to
    // measure the struct-field size win, and any divergence the carrier path
    // introduces can be bisected against the boxed baseline.
    // Lower + optimize the resolved fns to MIR ONCE, up front — the typed MIR
    // is the RESOLVED-IR source of truth for Map-key types: every node carries
    // an `Option<Type>` stamp, so `discover_instantiations` surfaces every
    // `Map<K, V>` the program actually uses, including ones with NO textual
    // annotation (a local-binding `m: Map<…>` whose annotation Scan 2's string
    // walk never reaches, or a fully INFERRED `m = Map.set({}, c, 5)`). The
    // box/unbox boundary rewrite (`rewrite_for_wasm_gc`) is layered on top of
    // THIS same `optimized` value below — building it here avoids a second
    // lower+optimize pass while making the inferred Map types available to
    // the multi-field carrier scan.
    let optimized_mir: crate::ir::mir::MirProgram = {
        let mir_items: Vec<crate::ir::hir::ResolvedTopLevel> = resolved_fn_defs
            .iter()
            .cloned()
            .map(crate::ir::hir::ResolvedTopLevel::FnDef)
            .collect();
        crate::ir::mir::optimize::optimize_with_list_refinements(
            crate::ir::mir::lower_program(&mir_items),
            symbol_table.literal_refinements(),
        )
    };

    let eligible_carriers: std::collections::HashSet<String> =
        if std::env::var("AVER_NO_CARRIER_I64").is_ok() {
            std::collections::HashSet::new()
        } else {
            // Proven-bound candidates: the carrier's invariant is recognized
            // AND `fits_i64`. This is necessary but NOT sufficient — it does
            // not prove every value went through the gate, nor that the
            // carrier's codegen is only exercised in positions the i64
            // erasure supports.
            let proven: std::collections::HashSet<String> = carrier_intervals
                .iter()
                .filter(|(_, (iv, known))| *known && iv.fits_i64())
                // Certified sums keep their constructor structs. Only a
                // record can use the wall's machine-word carrier rule.
                .filter(|(name, _)| !certify || registry.record_fields.contains_key(*name))
                .map(|(name, _)| name.clone())
                .collect();
            // Fail-closed tightening (unless explicitly disabled for a
            // revert-test): subtract carriers that are constructed ungated
            // (bare ctor bypass), which keeps that carrier BOXED, matching
            // the VM and the pre-slice boxed wasm-gc path. A carrier used in
            // a `Map` key stays eligible: a map keyed by it boxes its `i64`
            // in the keys array (`TypeRegistry::set_eligible_carriers`), and
            // the key helpers of a record, sum, `Option`, `Result`, tuple or
            // list key take a carrier part as an `i64`.
            // `AVER_CARRIER_I64_SKIP_DEMOTION=1` restores the un-tightened set
            // so the regression revert-tests can show the hole returning.
            if std::env::var("AVER_CARRIER_I64_SKIP_DEMOTION").is_ok() {
                proven
            } else {
                let inputs = crate::codegen::proof_lower::ProofLowerInputs {
                    entry_items: items,
                    dep_modules: &[],
                    module_prefixes: &std::collections::HashSet::new(),
                    recursive_fns: &std::collections::HashSet::new(),
                    symbol_table: &symbol_table,
                    program_shape: None,
                    scope: None,
                    plans_root: None,
                    proof_command: false,
                };
                // The scan canonicalizes construct-site spellings through
                // the SAME flatten-derived alias map the registry lookups
                // consult: every spelling that can RESOLVE a carrier layout
                // must be VISIBLE to the demotion scan under the same key.
                let demoted = crate::codegen::proof_lower::carrier_ungated_construction_demotions(
                    &inputs,
                    &proven,
                    &carrier_intervals,
                    type_aliases,
                );
                proven.difference(&demoted).cloned().collect()
            }
        };
    // ETAP-2 carrier-`i64`: the per-slot raw-i64 carrier ARITHMETIC path (the
    // `bare_i64` analysis + rewrite) must key off the SAME carrier set the
    // registry's STORAGE erasure uses — `eligible_carriers`, i.e. the proven
    // bound MINUS the fail-closed demotions (bare-ctor) AND empty
    // under `AVER_NO_CARRIER_I64=1`. Otherwise the analysis would flag a
    // `.value` read raw (skip the project bridge) for a carrier the registry
    // kept as `$AverInt` storage — reading an i64 from an `$AverInt` slot,
    // a wasm validation error. So restrict the carrier table to the eligible
    // names before threading it into the rewrite.
    let mut bare_carrier_intervals: crate::ir::mir::bare_i64::CarrierIntervals = carrier_intervals
        .iter()
        .filter(|(name, _)| eligible_carriers.contains(name.as_str()))
        .map(|(name, iv)| (name.clone(), *iv))
        .collect();
    // Register the flatten-derived qualified aliases as extra keys so the
    // MIR bare-i64 facts agree with the registry's alias-aware storage
    // decision when an entry-side annotation stamp spells the carrier
    // qualified. Aliases only mirror canonical entries that SURVIVED the
    // demotion tightening above, so the fail-closed set is unchanged.
    for (alias, canonical) in type_aliases {
        if let Some(iv) = bare_carrier_intervals.get(canonical).copied() {
            bare_carrier_intervals.entry(alias.clone()).or_insert(iv);
        }
    }
    let mut eligible_carriers = eligible_carriers;
    if let Some(plan) = capability_wasm_gc_plan {
        eligible_carriers.retain(|name| !plan.named_boundary_types().contains(name));
    }
    registry.set_eligible_carriers(eligible_carriers);

    // ETAP-2 multi-field carrier-`i64`: the per-`(record, field)` eligible
    // table — a `Coord { x: Int, y: Int }` whose 2-arg smart ctor bounds each
    // field. Each eligible field erases to a native `i64` struct field (the
    // size lever, identical to the single-field-leaf composition). Computed
    // here so the storage erasure (`record_struct_type` reads the registry's
    // eligible-field set) AND the body-emit bridges (construct / direct-read)
    // key off ONE table. Empty under `AVER_NO_CARRIER_I64=1` (the differential
    // baseline) and on any program with no bounded multi-field record.
    let mut field_carrier_intervals: crate::ir::mir::bare_i64::FieldCarrierIntervals =
        if std::env::var("AVER_NO_CARRIER_I64").is_ok() {
            crate::ir::mir::bare_i64::FieldCarrierIntervals::new()
        } else {
            let inputs = crate::codegen::proof_lower::ProofLowerInputs {
                entry_items: items,
                dep_modules: &[],
                module_prefixes: &std::collections::HashSet::new(),
                recursive_fns: &std::collections::HashSet::new(),
                symbol_table: &symbol_table,
                program_shape: None,
                scope: None,
                plans_root: None,
                proof_command: false,
            };
            // The inference-complete instantiation registry (every `Map`,
            // `List`, `Vector`, `Tuple`, `Option`, `Result` the program uses)
            // drives the multi-field demotion: a bounded record used as a Map
            // KEY, a Map VALUE, or any container element keeps all its fields
            // boxed (its container-element/value codegen stores the boxed
            // `$AverInt` record, so an i64-erased field fails wasm validation).
            let instantiations = crate::ir::mir::discover_instantiations(&optimized_mir);
            crate::codegen::proof_lower::field_carrier_eligible_intervals(
                &inputs,
                &instantiations,
                type_aliases,
            )
        };
    let mut eligible_carrier_fields: std::collections::HashSet<(String, String)> =
        field_carrier_intervals
            .iter()
            .filter(|(_, (iv, known))| *known && iv.fits_i64())
            .map(|((rec, field), _)| (rec.clone(), field.clone()))
            .collect();
    if let Some(plan) = capability_wasm_gc_plan {
        eligible_carrier_fields.retain(|(record, _)| !plan.named_boundary_types().contains(record));
    }
    registry.set_eligible_carrier_fields(eligible_carrier_fields);
    // Same alias mirroring as `bare_carrier_intervals` above, done AFTER
    // the registry's eligible set is derived so that set stays keyed by
    // canonical post-flatten names only.
    for (alias, canonical) in type_aliases {
        let mirrored: Vec<(String, (crate::ir::interval::Interval, bool))> =
            field_carrier_intervals
                .iter()
                .filter(|((rec, _), _)| rec == canonical)
                .map(|((_, field), fact)| (field.clone(), *fact))
                .collect();
        for (field, fact) in mirrored {
            field_carrier_intervals
                .entry((alias.clone(), field))
                .or_insert(fact);
        }
    }

    // Structural sibling of carrier-i64: derive a per-element interval for
    // canonical opaque `List<Int>` refinements and erase each eligible nominal
    // wrapper to the smallest lossless wasm array element. This deliberately
    // reuses the scalar pass's gate-bypass scan rather than trusting the type
    // name or merely spotting a one-field record. Unlike scalar i64 erasure,
    // packed refs are supported by Map's key/value storage and eq/hash paths,
    // so Map-key use does not require a representation demotion.
    let packed_sequence_layouts = if packed_sequences_enabled {
        let inputs = crate::codegen::proof_lower::ProofLowerInputs {
            entry_items: items,
            dep_modules: &[],
            module_prefixes: &std::collections::HashSet::new(),
            recursive_fns: &std::collections::HashSet::new(),
            symbol_table: &symbol_table,
            program_shape: None,
            scope: None,
            plans_root: None,
            proof_command: false,
        };
        let layouts = crate::codegen::proof_lower::packed_sequence_layout_table(&inputs);
        let candidates: std::collections::HashSet<String> = layouts.keys().cloned().collect();
        let intervals: std::collections::HashMap<_, _> = layouts
            .iter()
            .map(|(name, layout)| (name.clone(), (layout.element_interval, true)))
            .collect();
        // Alias-aware for the same reason as the scalar-carrier scan: a
        // qualified construct site (`Dep.Octets(values = ...)`) resolves
        // the packed layout through the alias map, so the demotion scan
        // must see it under the same canonical key.
        let demoted = crate::codegen::proof_lower::carrier_ungated_construction_demotions(
            &inputs,
            &candidates,
            &intervals,
            type_aliases,
        );
        let layouts: std::collections::HashMap<_, _> = layouts
            .into_iter()
            .filter(|(name, _)| !demoted.contains(name))
            .collect();
        // Unlike scalar/multi-field carrier erasure, proof-packed sequence
        // refinements keep a representation-independent custom-capability
        // ABI: the exported named-type make/field helpers alias the same
        // pack/unpack functions. A JavaScript host therefore observes the
        // declared List<Int> carrier API whether the guest stores the nominal
        // as a struct or an array. Keeping the packed layout here is both
        // contract-stable and essential for byte-heavy providers.
        layouts
    } else {
        std::collections::HashMap::new()
    };
    // The proof scan can see an otherwise-unused dependency even when MIR
    // instantiation discovery quite correctly omitted `List<Int>`. Packing
    // such a dead nominal would force bridge helpers to reference a type that
    // does not exist in this module. Keep the optimization fail-closed: a
    // live structural carrier necessarily registers its declared list type.
    let packed_sequence_layouts = if registry.list_type_idx("List<Int>").is_some() {
        packed_sequence_layouts
    } else {
        std::collections::HashMap::new()
    };
    registry.install_packed_sequences(packed_sequence_layouts);

    // Whether the octet rewrite pushed onto a byte buffer anywhere: its
    // helpers are registered with the builtins below.
    let mut octet_buffers_used = false;
    let mut mir_program: crate::ir::mir::MirProgram = {
        // Reuse the `optimized` MIR built above for carrier-eligibility
        // Map-key discovery — the box/unbox boundary rewrite is the only
        // step layered on top, and it does not change the type stamps the
        // instantiation scan consumed.
        let optimized = optimized_mir;
        // A match on a packed byte reader (`Bytes.get`) reads the octet in
        // place, as an `Int` in `-1..=255` (`packed_index`). Decided here, on
        // the MIR the representation rewrite below reads, so a loop over the
        // bytes keeps its position and octet as raw `i64`s. A `--certify`
        // build keeps the plain shape the certificate states.
        let optimized = if certify {
            optimized
        } else {
            let u8_carriers: std::collections::HashSet<String> = registry
                .packed_sequence_order
                .iter()
                .chain(registry.type_name_aliases.keys())
                .filter(|name| {
                    registry.packed_sequence(name).is_some_and(|packed| {
                        matches!(
                            packed.layout.element,
                            crate::codegen::proof_lower::PackedIntElement::U8
                        )
                    })
                })
                .cloned()
                .collect();
            crate::ir::mir::optimize::packed_index::index_packed_byte_reads(optimized, &u8_carriers)
                .0
        };
        // ETAP-2 SLICE 2b: make Int representation EXPLICIT for the wasm-gc
        // codegen. The rewrite tags each fn's bare slots / params / return on
        // `MirFn::repr` and inserts `Box`/`Unbox` boundary nodes; the body
        // emitter + signature path (gated by `ENABLE_BARE_SLOTS`) then flip a
        // proven-bounded Int slot to a native `i64`. Unlike the Rust backend,
        // wasm-gc lowers a mutual tail-call to a DIRECT `return_call` to the
        // callee's own functype, so every member of a >1-fn recurrence cycle
        // must agree on its bare signature — `mutual_recursion_box_set`
        // over-approximates by boxing every such member (fail-closed). The
        // analysis itself still bails to all-Boxed for multi-module /
        // external-caller fragments (`bare_i64::analyze`), so a dependency
        // fragment never goes bare.
        let boxed =
            crate::ir::mir::optimize::bare_i64_rewrite::mutual_recursion_box_set(&optimized);
        // The eligible-carrier bound (`bare_carrier_intervals`) seeds the MIR
        // rewrite's per-slot raw-i64 carrier path (`CARRIER_BARE_ELIGIBLE ==
        // true`): a bare carrier's `.value` reads native i64 and arithmetic
        // over it runs as `i64.add/sub/mul` where the interval fixpoint proves
        // the result fits i64. Restricted to the registry's eligible set above,
        // so the analysis never goes raw for a carrier the storage kept boxed.
        // The fns kept for the certificate stay on `Int`: a boxed signature,
        // and arithmetic their word trees compute with the overflow checked,
        // as the certificate proves. The others compute raw where the range
        // is proven.
        let kept: std::collections::HashSet<crate::ir::FnId> = fn_defs
            .iter()
            .zip(&resolved_fn_defs)
            .filter(|(fd, _)| for_certificate(fd))
            .map(|(_, rfd)| rfd.fn_id)
            .collect();
        // Lists of octets built in front and read only as `Bytes` are held
        // as byte buffers (`ir::mir::optimize::octets`, `octet_buffers`).
        // A `--certify` build keeps its lists as the certificate proves them.
        let mut optimized = optimized;
        let octets_on = !certify && super::octet_buffers::enabled(&registry);
        if octets_on || std::env::var_os("AVER_EXPLAIN_OCTETS").is_some() {
            let bare = crate::ir::mir::optimize::bare_i64::analyze_with_fields(
                &optimized,
                &bare_carrier_intervals,
                &field_carrier_intervals,
                false,
            );
            let fields = |record: &str| {
                items.iter().find_map(|item| match item {
                    TopLevel::TypeDef(TypeDef::Product { name, fields, .. }) if name == record => {
                        Some(
                            fields
                                .iter()
                                .map(|(f, t)| (f.clone(), crate::types::parse_type_str(t)))
                                .collect(),
                        )
                    }
                    _ => None,
                })
            };
            let facts = crate::ir::mir::optimize::octets::analyze(&optimized, &bare, &fields);
            if octets_on {
                octet_buffers_used =
                    crate::ir::mir::optimize::octets::rewrite(&mut optimized, &facts);
            }
        }
        let mut rewritten = crate::ir::mir::optimize::bare_i64_rewrite::rewrite_for_wasm_gc(
            optimized,
            &boxed,
            &bare_carrier_intervals,
            &field_carrier_intervals,
            &kept,
        );
        // A kept fn evaluates a computed `Int` match subject once, into a
        // slot its plan names (`ir::mir::match_subject`).
        for id in &kept {
            if let Some(f) = rewritten.fns.get_mut(id) {
                crate::ir::mir::match_subject::bind(f);
            }
        }
        rewritten
    };

    // Fabricated-intrinsic refusal — before any body is emitted, so a
    // fusion pass that leaked through the pipeline's exclusion flags is
    // a compile error naming the intrinsic, not a module whose
    // rewritten call sites trap at runtime.
    refuse_fabricated_intrinsics(&mir_program)?;
    // Which fns run their self tail calls as a loop: decided here, in MIR,
    // and read by `self_tail_loop.rs` and the certificate plan printer.
    crate::ir::mir::self_tail::mark(&mut mir_program);
    let mir_program = mir_program;

    // Lazy caller_fn name registry — populated during user-fn body
    // emit by `emit_caller_fn_idx` call sites. Threaded into every
    // `emit_fn_body` call via `EmitCtx::caller_fn_collector`. The
    // post-emit phase reads `collector.names` to materialise the
    // exported caller-fn name table (`__caller_fn_count` +
    // `__caller_fn_name`) and the matching passive data segments.
    let caller_fn_collector = std::cell::RefCell::new(super::body::CallerFnCollector::default());

    // Discover used pure-builtins. Walk every fn body looking for
    // `FnCall` whose callee is `Attr(_, "method")` and the dotted
    // form is a known builtin. Discovery happens before slot
    // allocation so the registry can reserve indices in declaration
    // order.
    let mut builtin_registry = BuiltinRegistry::new();
    let mut effect_registry = EffectRegistry::new();
    let mut eq_helpers_registry = EqHelperRegistry::new();
    let mut hash_helpers_registry = HashHelperRegistry::new();
    for fd in &resolved_fn_defs {
        discover_builtins_in_fn(
            fd,
            &mut builtin_registry,
            &mut effect_registry,
            &mut eq_helpers_registry,
            &registry,
            &symbol_table,
        );
    }
    if octet_buffers_used {
        builtin_registry.register(BuiltinName::OctPush);
        builtin_registry.register(BuiltinName::OctBytes);
        builtin_registry.register(BuiltinName::OctLast);
    }
    // A hidden Buffer type means the fabricating pass made the closed builder
    // contract reachable. Register the whole three-helper family together:
    // unlike surface calls, MIR optimization may move or remove individual
    // intrinsic sites after HIR discovery, while helper indices must already
    // be stable before body emission begins. `wasm-opt -Oz` removes any member
    // whose call site disappeared.
    if registry.string_buffer_type_idx.is_some() {
        builtin_registry.register(BuiltinName::BufAppend);
        builtin_registry.register(BuiltinName::BufAppendSepUnlessFirst);
        builtin_registry.register(BuiltinName::BufFinalize);
    }
    if registry.byte_builder_type_idx.is_some() {
        // Finalization reproduces the source library's error for the exact
        // first arbitrary-precision value and index.
        builtin_registry.register(BuiltinName::StringFromInt);
        builtin_registry.register(BuiltinName::BytPush);
        builtin_registry.register(BuiltinName::BytFinalize);
    }
    // bignum slice 1 — when the opt-in `$AverInt` representation is
    // active, register the full arithmetic prelude. Registration is
    // unconditional (not per-op-discovered) because the literal /
    // BinOp / Neg re-point sites all assume these fn indices exist;
    // `wasm-opt -Oz` strips any helper a given program never reaches.
    if registry.bignum {
        for b in [
            // Shared sub-routines FIRST, so the arithmetic helpers that `call`
            // them have a known fn index. `wasm-opt -Oz` DCEs any a given
            // program never reaches.
            BuiltinName::AintDecompose,
            BuiltinName::AintNormalize,
            BuiltinName::AintStrip,
            BuiltinName::AintUmagCmp,
            BuiltinName::AintFromI64,
            BuiltinName::AintAdd,
            BuiltinName::AintSub,
            BuiltinName::AintMul,
            BuiltinName::AintNeg,
            BuiltinName::AintAbs,
            BuiltinName::AintDivmod,
            BuiltinName::AintCmp,
            BuiltinName::AintEq,
            // slice 4 (eq+hash gap) — value hash agreeing with `__aint_eq`,
            // for Map/Set Int keys and record/sum Int fields (the inline
            // `i32.wrap_i64` over a raw value is invalid on an `$aint` ref,
            // and collision-collapses every Big to one bucket).
            BuiltinName::AintHash,
            // slice 3 — decimal parse / Float bridges / index extraction.
            // Registered alongside the arithmetic prelude so the conversion
            // + index re-point sites can assume the fn indices exist; -Oz
            // strips the unused ones.
            BuiltinName::AintToF64,
            BuiltinName::AintFromF64,
            BuiltinName::AintToIndex,
            // Saturating Int→i64 lowering for an Int ARGUMENT into an
            // i64-typed builtin slot (`List.take`/`drop` counts,
            // `String.charAt`/`slice` indices, `String.fromCodePoint`).
            BuiltinName::AintToI64Sat,
            // CHECKED Int→i64 lowering for machine-shaped boundaries such as
            // network ports, HTTP status, and proven carrier fields. Effects
            // with catchable range errors (`Random.int`, `Time.sleep`,
            // `Terminal.moveTo`) keep boxed Int arguments instead.
            BuiltinName::AintToI64Checked,
            // `Int = ℤ` size lever: the LEAN i64 decimal formatter, registered
            // as a SECOND `String.fromInt` helper alongside the `$AverInt`
            // bignum formatter. A raw-i64 (bare/carrier) stringify routes here
            // directly (no box, no bignum formatter); the bignum `StringFromInt`
            // is then referenced ONLY by genuine `$AverInt` stringifies, so an
            // all-raw program never calls it and `wasm-opt -Oz` DCEs it. This
            // itoa body is far smaller than the ~536 B long-division formatter,
            // and -Oz strips it too when no raw stringify reaches it.
            BuiltinName::StringFromIntI64,
        ] {
            builtin_registry.register(b);
        }
    }
    // A custom capability boundary carrying `Int` exposes the full ℤ value,
    // not an i64 approximation. Give external hosts decimal bridges built
    // from the same parser/formatter ordinary Aver code uses.
    //
    // A wait set an external host decodes is such a boundary too. Its keys are
    // the program's own type, that host reads them through the same ABI
    // helpers, and a key with an `Int` anywhere inside it needs these bridges.
    // This is why admitting the keyed wait moves the certificate wall for a
    // program that waits on this target: two more helpers are registered, and
    // every fn index after them shifts. A wasip2 component reaches its wait
    // through canonical ABI imports instead, so it registers neither bridge
    // and keeps the helpers it had.
    if capability_wasm_gc_plan.is_some_and(|plan| plan.force_bignum())
        || (matches!(target, super::TargetMode::AverBridge)
            && registry.wait_set_type_names().is_some())
    {
        builtin_registry.register(BuiltinName::IntFromString);
        builtin_registry.register(BuiltinName::StringFromInt);
    }
    // The `Bits` namespace's two primitives, registered ONLY when a `Bits`
    // call can reach them — unlike the arithmetic prelude above, whose fn
    // indices the literal / BinOp / Neg re-point sites assume unconditionally.
    //
    // Conditional AND last, both deliberately. Registration order is fn-index
    // order, and a certificate's `hostRoleTable` pins those indices: adding
    // these to the unconditional list moved `toIndex` from 18 to 20 and
    // changed the artifact hash of every certified program, including ones
    // that never twiddle a bit. `wasm-opt -Oz` would strip the dead helpers
    // but not un-shift the indices, so the cost is paid at certification
    // time, not at size time.
    if registry.bignum && resolved_fn_defs.iter().any(fn_uses_bits) {
        builtin_registry.register(BuiltinName::AintBitwise);
        builtin_registry.register(BuiltinName::AintPow2);
    }
    // The same rule for `Bits.popCount`'s limb walk, on its own gate so a
    // program that only shifts and masks keeps the indices it had.
    if registry.bignum && resolved_fn_defs.iter().any(fn_uses_pop_count) {
        builtin_registry.register(BuiltinName::AintPopCount);
    }
    // `Float.toBits` / `Float.fromBits` carry their pattern through these
    // two, registered only when a program calls one of them.
    if registry.bignum && resolved_fn_defs.iter().any(fn_uses_float_bits) {
        builtin_registry.register(BuiltinName::AintFromU64);
        builtin_registry.register(BuiltinName::AintLowU64);
    }
    // `Int.sampleHash`'s digit walk, registered only when a program calls it.
    if registry.bignum && resolved_fn_defs.iter().any(fn_uses_sample_hash) {
        builtin_registry.register(BuiltinName::AintSampleHash);
    }
    if registry.bignum
        && effect_registry
            .iter()
            .any(|effect| effect == EffectName::TcpSendBytes)
    {
        builtin_registry.register(BuiltinName::StringFromInt);
    }
    // Sweep nominal element types of every registered List / Vector
    // and key types of every registered Map. The list/vec helper
    // bodies dispatch nominal element eq/hash via `Call(__eq_<X>)`
    // (since 0.16.3); without auto-registering those types here, a
    // program that holds `List<Item>` without ever writing
    // `list == list` directly would still get a list helper body
    // that calls into an unregistered `__eq_Item`. Keys of `Map<K,_>`
    // need the same: maps.rs `emit_eq_for(K)` reaches into
    // `__eq_<X>` helpers when K is a record/sum field-of-field.
    //
    // A list or vector helper dispatches its element's eq only when it has
    // an eq slot at all, which `list_eq_kind` decides once for both. The
    // registry also lists element types nothing compares — every tuple
    // gets an eager `List<Tuple<..>>` in case `List.zip` builds one — and
    // seeding such an element would demand an `__eq_` helper for a carrier
    // whose inner type has no equality (an answer module's state holding a
    // provider's resource), which then fails to emit. An element no helper compares is no
    // demand; a real comparison of it still registers its own helper at the
    // comparison and fails there.
    let mut nominal_seed: Vec<String> = Vec::new();
    for canonical in &registry.list_order {
        if let Some(elem) = super::types::TypeRegistry::list_element_type(canonical)
            && super::lists::element_dispatches_eq(elem, &registry)
        {
            nominal_seed.push(elem.trim().to_string());
        }
    }
    for canonical in &registry.vector_order {
        if let Some(elem) = super::types::TypeRegistry::vector_element_type(canonical)
            && super::lists::element_dispatches_eq(elem, &registry)
        {
            nominal_seed.push(elem.trim().to_string());
        }
    }
    for canonical in &registry.map_order {
        if let Some((k, v)) = super::types::parse_map_kv(canonical) {
            nominal_seed.push(k.trim().to_string());
            // Map's own helper registry treats non-primitive values as
            // pseudo-keys for structural eq/hash. Seed the shared nominal
            // registries too so representation-specialized values (notably a
            // proof-packed sequence) can override that record-shaped fallback.
            nominal_seed.push(v.trim().to_string());
        }
    }
    for name in &nominal_seed {
        // ETAP-2 carrier-`i64`: an eligible carrier is `i64`-erased — it has
        // no struct, so a per-type `__eq_/__hash_<Carrier>` helper would emit
        // a body that `struct.get`s an `i64` (invalid wasm). Its eq/hash is
        // the raw `i64.eq` / `i32.wrap_i64` inlined at every use site, so skip
        // the helper registration entirely (mirrors `register_field_type`).
        if registry.is_eligible_carrier(name) {
            continue;
        }
        if registry.record_fields.contains_key(name) {
            eq_helpers_registry.register_transitive(name, EqKind::Record, &registry);
            hash_helpers_registry.register_transitive(name, HashKind::Record, &registry);
        } else if registry
            .variants
            .values()
            .flat_map(|v| v.iter())
            .any(|v| &v.parent == name)
        {
            eq_helpers_registry.register_transitive(name, EqKind::Sum, &registry);
            hash_helpers_registry.register_transitive(name, HashKind::Sum, &registry);
        } else if name.starts_with("Option<") && name.ends_with('>') {
            // Carrier element of List<Option<X>> / Vector<Option<X>>
            // / Map<Option<X>, _> — list/vec eq+hash bodies dispatch
            // each element via `Call(__eq_Option<X>)` which means
            // eq_helpers must hold the slot. Same logic for the hash
            // side. Inner type registration happens transitively.
            eq_helpers_registry.register_transitive(name, EqKind::OptionEq, &registry);
            hash_helpers_registry.register_transitive(name, HashKind::OptionHash, &registry);
        } else if name.starts_with("Result<") && name.ends_with('>') {
            eq_helpers_registry.register_transitive(name, EqKind::ResultEq, &registry);
            hash_helpers_registry.register_transitive(name, HashKind::ResultHash, &registry);
        } else if name.starts_with("Tuple<") && name.ends_with('>') {
            eq_helpers_registry.register_transitive(name, EqKind::TupleEq, &registry);
            hash_helpers_registry.register_transitive(name, HashKind::TupleHash, &registry);
        }
    }
    // Mirror eq registry's transitive shape — every type registered
    // for eq dispatch also needs a hash helper, since list/vec/map
    // helpers and per-record/sum hash bodies dispatch through
    // `Call(__hash_<X>)` for non-primitive fields. Walk the eq
    // registry post-seed and register matching hash slots.
    let eq_snapshot: Vec<(String, EqKind)> = eq_helpers_registry
        .iter()
        .map(|(n, k)| (n.to_string(), k))
        .collect();
    for (name, kind) in &eq_snapshot {
        let hk = match kind {
            EqKind::Record => HashKind::Record,
            EqKind::Sum => HashKind::Sum,
            EqKind::PackedSequence => HashKind::PackedSequence,
            EqKind::OptionEq => HashKind::OptionHash,
            EqKind::ResultEq => HashKind::ResultHash,
            EqKind::TupleEq => HashKind::TupleHash,
        };
        hash_helpers_registry.register_transitive(name, hk, &registry);
    }
    // Eq helpers over records / sums with String fields need
    // `__wasmgc_string_eq` — force-register so the slot is allocated
    // before bodies emit.
    if eq_helpers_registry.needs_string_eq(&registry) {
        builtin_registry.register(BuiltinName::StringEq);
    }
    // Structural `==` on records, sums and their carriers as functions of
    // the program (`eq_fns`), one per type, appended after the declared
    // functions; every `==` / `!=` / `List.contains` on such a type calls
    // its function. The declared functions keep their positions.
    let user_fn_count = fn_defs.len();
    eq_helpers_registry.find_walks(&registry);
    let (contains_uses, list_uses) = super::eq_fns::uses_in(&mir_program);
    let eq_synth = super::eq_fns::synthesize(
        &eq_helpers_registry,
        &registry,
        &mut symbol_table,
        items.iter().find_map(|i| match i {
            TopLevel::Module(m) => Some(m.name.clone()),
            _ => None,
        }),
        &contains_uses,
        &list_uses,
    )
    .map_err(WasmGcError::Validation)?;
    let mut mir_program = mir_program;
    let fn_defs: Vec<&FnDef> = match &eq_synth {
        Some(synth) => {
            let lowered = crate::ir::mir::lower_program(
                &synth
                    .resolved
                    .iter()
                    .cloned()
                    .map(crate::ir::hir::ResolvedTopLevel::FnDef)
                    .collect::<Vec<_>>(),
            );
            if lowered.fns.len() != synth.resolved.len() {
                return Err(WasmGcError::Validation(format!(
                    "structural equality functions did not lower to MIR: {:?}",
                    lowered.stats
                )));
            }
            if std::env::var_os("AVER_EQ_FNS_DUMP").is_some() {
                let mut fns: Vec<_> = lowered.fns.values().collect();
                fns.sort_by_key(|f| f.fn_id);
                for f in fns {
                    eprintln!("{f}");
                }
            }
            mir_program.fns.extend(lowered.fns);
            for rfd in &synth.resolved {
                discover_builtins_in_fn(
                    rfd,
                    &mut builtin_registry,
                    &mut effect_registry,
                    &mut eq_helpers_registry,
                    &registry,
                    &symbol_table,
                );
            }
            resolved_fn_defs.extend(synth.resolved.iter().cloned());
            super::eq_fns::rewrite_program(&mut mir_program, &synth.fns, &symbol_table);
            crate::ir::mir::self_tail::mark(&mut mir_program);
            let positions: HashMap<crate::ir::FnId, u32> = resolved_fn_defs
                .iter()
                .enumerate()
                .map(|(i, rfd)| (rfd.fn_id, i as u32))
                .collect();
            eq_helpers_registry.use_functions(&synth.fns, |id| positions[&id]);
            fn_defs.iter().copied().chain(&synth.fn_defs).collect()
        }
        None => fn_defs,
    };
    let mir_program = mir_program;
    let resolved_fn_defs = resolved_fn_defs;
    let symbol_table = symbol_table;
    // `--handler X` on `--target wasm-gc` (AverBridge) — the
    // synthesised `aver_http_handle` wrapper reads `Request.*` and
    // dispatches `Response.text` / `Response.setHeader` via the JS
    // host's `aver/*` import surface, so register them up front. The
    // user handler may also touch `Http.*` / `Env.*`, which discovery
    // already picks up through `discover_builtins_in_fn`.
    //
    // `--target wasip2 --world wasi:http/proxy` uses the same
    // `handler_name` argument but takes a different codegen path:
    // the proxy wrapper decodes request fields from the host-
    // supplied `incoming-request` resource and writes the response
    // through `response-outparam.set`. No `aver/*` Request/Response
    // bridge there — pure canonical-ABI wasi:http imports.
    let proxy_mode = handler_name.is_some() && matches!(target, super::TargetMode::Wasip2);
    if handler_name.is_some() && matches!(target, super::TargetMode::AverBridge) {
        for eff in [
            EffectName::RequestMethod,
            EffectName::RequestUrl,
            EffectName::RequestQuery,
            EffectName::RequestBody,
            EffectName::RequestHeadersLoad,
            EffectName::ResponseText,
            EffectName::ResponseSetHeader,
        ] {
            effect_registry.register(eff);
        }
    }

    // List<String>/List<Char> show up as soon as the program reaches
    // for `String.split` or any List<String> literal. Their per-T
    // `contains` helper compares heads via `__wasmgc_string_eq`, so
    // force-register that builtin if any such list type is in the
    // registry — keeps slot allocation deterministic regardless of
    // whether `match` discovery already picked it up.
    if registry.list_order.iter().any(|c| c == "List<String>") {
        builtin_registry.register(BuiltinName::StringEq);
    }
    // Same trigger for `List<Record>` when the record has any
    // String field — `List.contains` over such a list does inline
    // field-by-field eq and reaches `__wasmgc_string_eq`.
    for canonical in &registry.list_order {
        if let Some(elem) = super::types::TypeRegistry::list_element_type(canonical)
            && let Some(fields) = registry.record_fields.get(elem.trim())
            && fields.iter().any(|(_, t)| t.trim() == "String")
        {
            builtin_registry.register(BuiltinName::StringEq);
            break;
        }
    }

    if fn_defs.is_empty() {
        return Err(WasmGcError::Validation(
            "module has no fn definitions".into(),
        ));
    }
    // `_start` calls `__entry__` if present (synthesised by the
    // playground / `--expr` path to wrap a user fn call with literal
    // args), otherwise `main`. Both are optional — modules that act
    // as a Worker handler (e.g. `tools/edge/handler.av`) export
    // `handler` instead and never run `_start`; when neither is
    // present, `_start` is emitted as a no-op so the module shape
    // stays valid.
    let main_idx: Option<usize> = fn_defs
        .iter()
        .position(|fd| fd.name == "__entry__")
        .or_else(|| fn_defs.iter().position(|fd| fd.name == "main"));

    let mut module = Module::new();

    // ── Type section ───────────────────────────────────────────────
    let mut types = TypeSection::new();

    // 1) User types in `TypeRegistry` order. Indices match what the
    //    registry recorded so emit sites can reference them directly.
    emit_user_types(&mut types, items, &registry)?;

    // 2) Effect import types. Imports take fn idx 0..K so their
    //    type slots come right after user types.
    //
    //    Phase 1.2b1.2 — branch on `target`. AverBridge keeps the
    //    existing `aver/*` import shape (one wasm import per
    //    registered `EffectName`). Wasip2 substitutes a parallel
    //    `Wasip2ImportRegistry` whose slots speak Component-Model
    //    canonical-ABI names (`wasi:cli/stdout.get-stdout` etc.).
    //    For Phase 1.2b1.2 the wasip2 registry is empty unless the
    //    upstream effect-check let a Console.* effect through —
    //    which only happens once Phase 1.2b1.5 graduates the trio
    //    from `pending` to `wired`.
    let mut next_type_idx = registry.user_type_count;
    let mut wasip2_imports = super::wasip2_imports::Wasip2ImportRegistry::new();
    let mut capability_imports =
        super::wasip2_capability_imports::CapabilityImportRegistry::from_plan(
            if matches!(target, super::TargetMode::Wasip2) {
                capability_wit_plan
            } else {
                None
            },
        );
    let mut wasm_gc_capability_imports =
        super::capability_imports::CapabilityImportRegistry::from_plan(
            if matches!(target, super::TargetMode::AverBridge) {
                capability_wasm_gc_plan
            } else {
                None
            },
        );
    match target {
        super::TargetMode::AverBridge => {
            effect_registry.assign_slots(&mut next_type_idx);
            for name in effect_registry.iter() {
                let p = name.params(&registry)?;
                let r = name.results(&registry)?;
                types.ty().function(p, r);
            }
            wasm_gc_capability_imports.assign_slots(
                effect_registry.import_count(),
                &mut next_type_idx,
                &mut types,
                &registry,
            )?;
        }
        super::TargetMode::Wasip2 => {
            // Populate the wasip2 registry from each effect that lowers on
            // this target. One Aver effect may need several canonical-ABI
            // imports (`Console.print` caches an output-stream handle and
            // then writes through it), and several effects share one import,
            // so the slot list per effect lives beside the effect and the
            // registry deduplicates while preserving first-use order.
            for name in effect_registry.iter() {
                if !name.lowers_on_wasip2() {
                    continue;
                }
                for slot in name.wasip2_slots() {
                    wasip2_imports.register(*slot);
                }
            }
            // Phase 3 — `--world wasi:http/proxy` server slots. The
            // import set is independent of any effect a user fn
            // touches: the handler wrapper itself drives every
            // wasi:http/incoming-handler / response-outparam call.
            // Reuses six slots from the client path (fields entries,
            // body stream + finish + drops, input-stream / fields /
            // outgoing-body drops, blocking-read, blocking-write-and-
            // flush, output-stream drop) and the fields/outgoing-body
            // writer chain — so `Http.get` inside the user's handler
            // doesn't double-register them.
            if proxy_mode {
                use super::wasip2_imports::Wasip2ImportSlot;
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingRequestMethod);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingRequestPathWithQuery);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingRequestHeaders);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingRequestConsume);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResourceDropIncomingRequest);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesFieldsEntries);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResourceDropFields);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingBodyStream);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesIncomingBodyFinish);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResourceDropIncomingBody);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResourceDropFutureTrailers);
                wasip2_imports.register(Wasip2ImportSlot::InputStreamBlockingRead);
                wasip2_imports.register(Wasip2ImportSlot::IoStreamsResourceDropInputStream);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesFieldsNew);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesFieldsAppend);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesOutgoingResponseNew);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesOutgoingResponseSetStatusCode);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesOutgoingResponseBody);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesOutgoingBodyWrite);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesOutgoingBodyFinish);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResourceDropOutgoingBody);
                wasip2_imports.register(Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush);
                wasip2_imports.register(Wasip2ImportSlot::IoStreamsResourceDropOutputStream);
                wasip2_imports.register(Wasip2ImportSlot::HttpTypesResponseOutparamSet);
            }
            // A command whose `main` returns `Int` ends with the status it
            // names, which only `exit-with-code` can report.
            if !proxy_mode
                && main_idx.is_some_and(|idx| {
                    fn_defs[idx].name == "main" && fn_defs[idx].return_type.trim() == "Int"
                })
            {
                wasip2_imports.register(super::wasip2_imports::Wasip2ImportSlot::CliExitWithCode);
            }
            wasip2_imports.assign_slots(&mut next_type_idx);
            for slot in wasip2_imports.iter() {
                let p = slot.params();
                let r = slot.results();
                types.ty().function(p, r);
            }
            capability_imports.assign_import_slots(
                wasip2_imports.import_count(),
                &mut next_type_idx,
                &mut types,
            );
        }
    }

    let work_imports = super::work_abi::WorkImports::allocate(
        !job_kinds.is_empty() && matches!(target, super::TargetMode::AverBridge),
        effect_registry.import_count() + wasm_gc_capability_imports.import_count(),
        &mut next_type_idx,
        &mut types,
    );
    let wasip2_import_count = wasip2_imports.import_count() + capability_imports.import_count();
    let wasm_gc_import_count = effect_registry.import_count()
        + wasm_gc_capability_imports.import_count()
        + work_imports.count();

    // 3) Entry-point type. Three shapes drive different exports:
    //    - AverBridge: `_start: () -> ()` — the JS host calls
    //      `_start` for its side effects and discards any value
    //      `main` returns.
    //    - Wasip2 / CliCommand: `() -> i32` — canonical-ABI
    //      lowering of `wasi:cli/run.run`'s `result<_, _>` return
    //      (`0 == Ok`, `1 == Err`).
    //    - Wasip2 / HttpProxy (proxy_mode): `(req: i32, outparam:
    //      i32) -> ()` — `wasi:http/incoming-handler.handle`'s
    //      canonical-ABI signature. The body emit later in the
    //      code section walks the per-request choreography.
    let start_returns_i32 = matches!(target, super::TargetMode::Wasip2) && !proxy_mode;
    if proxy_mode {
        types.ty().function([ValType::I32, ValType::I32], []);
    } else if start_returns_i32 {
        types.ty().function([], [ValType::I32]);
    } else {
        types.ty().function([], []);
    }
    let start_type_idx = next_type_idx;
    next_type_idx += 1;

    // 4) One fn type per user fn. `fn_type_indices[i]` is the wasm
    //    type idx for the i-th user fn (in declaration order).
    // ETAP-2 SLICE 2a: source the per-fn Int repr from the MIR fn so the
    // functype here, the `SlotTable` params-prefix, and the
    // `call_indirect` `fn_sig_key` all read the SAME repr (the invariant
    // they must agree on byte-for-byte). On the un-rewritten wasm-gc MIR
    // every repr is default-empty, so `*_with_repr` emits the boxed
    // signature `param_types` / `return_results` already produced — and
    // the gate (`ENABLE_BARE_SLOTS`) is off besides. `fn_defs[i]` is
    // position-aligned with `resolved_fn_defs[i]`.
    let default_repr = crate::ir::mir::MirFnRepr::default();
    let mut fn_type_indices: Vec<u32> = Vec::with_capacity(fn_defs.len());
    // The twins (`super::twins`): which fns hand their result back unpacked,
    // and the params each one keeps.
    let twin_plans = super::twins::plan(
        &fn_defs,
        &resolved_fn_defs,
        &mir_program,
        &registry,
        &for_certificate,
    )?;
    let mut twin_params: Vec<Vec<ValType>> = vec![Vec::new(); fn_defs.len()];
    let mut twin_results: Vec<Vec<ValType>> = vec![Vec::new(); fn_defs.len()];
    for (i, fd) in fn_defs.iter().enumerate() {
        let repr = mir_program
            .fn_by_id(resolved_fn_defs[i].fn_id)
            .map(|mf| &mf.repr)
            .unwrap_or(&default_repr);
        let params = param_types_with_repr(&fd.params, Some(&registry), &repr.bare_params)?;
        let results = return_results_with_repr(&fd.return_type, Some(&registry), repr.bare_return)?;
        if let Some(plan) = &twin_plans[i] {
            // An unpacked `Int` param is an `i64`; a `Unit` one has no value.
            let mut wasm = params.iter();
            twin_params[i] = fd
                .params
                .iter()
                .enumerate()
                .filter(|(_, (_, ty))| ty.trim() != "Unit")
                .filter_map(|(k, _)| {
                    let v = *wasm.next()?;
                    if plan.records[k].is_some() {
                        None
                    } else {
                        Some(if plan.unpacked[k] { ValType::I64 } else { v })
                    }
                })
                .collect();
            // Then the ref of each unpacked `Int`.
            let aint = registry.aint_struct_idx.map(super::types::struct_ref);
            twin_params[i].extend(plan.unpacked.iter().filter(|u| **u).filter_map(|_| aint));
            twin_params[i].extend(
                plan.records
                    .iter()
                    .flatten()
                    .flat_map(|r| r.fields.iter().map(|(_, _, v)| *v)),
            );
            twin_results[i] = plan.kind.results(&registry, &results);
        }
        types.ty().function(params, results);
        fn_type_indices.push(next_type_idx);
        next_type_idx += 1;
    }

    // 4b) `call_indirect` functypes for first-class `Fn`-param calls.
    //     One unique functype per distinct `Fn(..)` param signature
    //     reached by a `MirCallee::LocalSlot` call site. Emitted right
    //     after the user-fn types so `next_type_idx` stays monotonic;
    //     the body emitter looks each one up by the SAME `fn_sig_key`
    //     the registration computed (`call_indirect_types`). Each
    //     functype is byte-identical to the target fn's own functype
    //     (built from the same lowering), so a `Fn`-value index from
    //     the funcref table dispatches correctly through it.
    let fn_params_by_id: HashMap<crate::ir::FnId, &[(String, crate::types::Type)]> =
        resolved_fn_defs
            .iter()
            .map(|rfd| (rfd.fn_id, rfd.params.as_slice()))
            .collect();
    let mut call_indirect_types: HashMap<String, u32> = HashMap::new();
    for (key, (params, results)) in
        collect_call_indirect_sigs(&mir_program, &fn_params_by_id, &registry)?
    {
        types.ty().function(params, results);
        call_indirect_types.insert(key, next_type_idx);
        next_type_idx += 1;
    }

    // 5) One fn type per registered builtin.
    //
    //    `import_count` is the wasm-fn-idx offset every other
    //    function uses, so it must reflect whichever registry
    //    drove the import-type emission above (per `target`).
    let import_count: u32 = match target {
        super::TargetMode::AverBridge => wasm_gc_import_count,
        super::TargetMode::Wasip2 => wasip2_import_count,
    };
    // The i-th function of the program lives at `import_count + 1 + i`.
    eq_helpers_registry.set_functions_base(import_count + 1);

    // ── Funcref table for first-class `Fn` values ──────────────────
    //
    // Every address-taken fn (referenced via `MirExpr::FnValue`) that
    // resolves to a USER fn gets a dense table index `0..N`. A `Fn`
    // value lowers to that i32 index (`from_mir`'s `FnValue` arm); a
    // `Fn`-param call dispatches via `call_indirect` against this
    // table (table 0). Names that don't match a user fn (builtins /
    // variants) are excluded — those `FnValue` sites fall back to the
    // trap stub. The i-th user fn lives at wasm fn idx
    // `import_count + 1 + i` (`_start` is at `import_count`).
    let mut funcref_table: HashMap<String, u32> = HashMap::new();
    let mut funcref_wasm_idxs: Vec<u32> = Vec::new();
    for name in collect_address_taken(&mir_program) {
        if let Some(i) = fn_defs.iter().position(|fd| fd.name == name) {
            let table_idx = funcref_wasm_idxs.len() as u32;
            funcref_table.insert(name, table_idx);
            funcref_wasm_idxs.push(import_count + 1 + (i as u32));
        }
    }

    let mut next_builtin_fn_idx = import_count + 1 + (fn_defs.len() as u32);
    builtin_registry.assign_slots(&mut next_builtin_fn_idx, &mut next_type_idx);
    for name in builtin_registry.iter() {
        let p = name.params(&registry)?;
        let r = name.results(&registry)?;
        types.ty().function(p, r);
    }
    // bignum slice 4 (eq+hash gap) — record the `__aint_eq` / `__aint_hash`
    // fn indices on the registry now that `assign_slots` has run, so every
    // Int eq+hash emitter (Map keys/values, Set members, record/sum fields,
    // carrier payloads — all of which already receive `&registry`) can route
    // through them without threading two extra `Option<u32>` params through
    // a dozen helper functions across maps.rs / lists.rs / eq_helpers.rs /
    // hash_helpers.rs. `Some` iff `bignum`.
    if registry.byte_builder_type_idx.is_some() {
        registry.byte_string_from_int_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::StringFromInt);
    }
    if registry.bignum {
        registry.aint_eq_fn_idx = builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintEq);
        registry.aint_cmp_fn_idx = builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintCmp);
        registry.aint_hash_fn_idx = builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintHash);
        registry.aint_from_i64_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintFromI64);
        registry.aint_to_i64_checked_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintToI64Checked);
        // Shared sub-routine fn indices — the arithmetic helpers' WAT renders a
        // `call <idx>` to these instead of inlining the body. `Some` since they
        // are registered unconditionally above when `bignum`.
        registry.aint_decompose_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintDecompose);
        registry.aint_normalize_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintNormalize);
        registry.aint_strip_fn_idx = builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintStrip);
        registry.aint_umag_cmp_fn_idx =
            builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintUmagCmp);
    }

    capability_imports.assign_helper_slots(
        &registry,
        &mut next_builtin_fn_idx,
        &mut next_type_idx,
        &mut types,
    )?;

    // 6) Map helper fn types (per-K hash + eq, per-(K,V) empty/set/get/len).
    let mut map_helpers = MapHelperRegistry::default();
    map_helpers.word_keys = !certify && std::env::var_os("AVER_NO_WORD_KEYS").is_none();
    map_helpers.assign_slots(
        &registry.map_order,
        &registry,
        &mut next_builtin_fn_idx,
        &mut next_type_idx,
    )?;
    map_helpers.emit_helper_types(&mut types, &registry)?;

    // 7) List / Vector.fromList / String.split-join helpers — per-T
    //    instantiation list ops, plus singleton split/join when the
    //    surface code uses them.
    let needs_split_join = fn_defs_use_string_split_join(&resolved_fn_defs);
    let mut list_helpers = super::lists::ListHelperRegistry::default();
    list_helpers.assign_slots(
        &registry.list_order,
        &registry.vector_order,
        &registry.tuple_order,
        needs_split_join,
        &registry,
        &mut next_builtin_fn_idx,
        &mut next_type_idx,
    )?;
    list_helpers.emit_helper_types(&mut types, &registry)?;

    // Structural refinement list↔packed-array bridges. Their slots follow the
    // list helpers because their signatures name `List<Int>` directly.
    let mut packed_sequence_helpers =
        super::packed_sequences::PackedSequenceHelperRegistry::default();
    // The O(1) indexed read through a packed carrier (`Bytes.get`). A
    // `--certify` build keeps the plain unpack-and-walk shape the wall reads,
    // and its helper indices, unchanged.
    let packed_get = !certify
        && resolved_fn_defs
            .iter()
            .any(super::types::fn_uses_dropped_carrier_match);
    // The byte read a loop over a packed carrier was given in MIR
    // (`packed_index`); never in a `--certify` build, which does not run it.
    let packed_byte_at = mir_reads_packed_bytes(&mir_program);
    packed_sequence_helpers.assign_slots(
        &registry,
        packed_get,
        packed_byte_at,
        &mut next_builtin_fn_idx,
        &mut next_type_idx,
    );
    packed_sequence_helpers.emit_helper_types(&mut types, &registry)?;
    for (name, ops) in packed_sequence_helpers.iter() {
        if let Some(views) = ops.views {
            registry.packed_view_ops.insert(name.to_string(), views);
        }
    }

    // Per-(record/sum) `__eq_<TypeName>` helpers — slot allocation +
    // type emit. Bodies emitted after list helpers (they may call
    // `__wasmgc_string_eq` registered above).
    eq_helpers_registry.find_walks(&registry);
    eq_helpers_registry.assign_slots(&mut next_builtin_fn_idx, &mut next_type_idx);
    eq_helpers_registry.emit_helper_types(&mut types);
    let map_keys: Vec<String> = registry
        .map_order
        .iter()
        .filter_map(|canonical| super::types::parse_map_kv(canonical))
        .map(|(key, _)| key.trim().to_string())
        .collect();
    hash_helpers_registry.find_walks(&registry, &map_keys);
    hash_helpers_registry.assign_slots(&mut next_builtin_fn_idx, &mut next_type_idx);
    hash_helpers_registry.emit_helper_types(&mut types);

    // 8a) `aver_http_handle` wrapper — `--handler X` synthesises a
    //     no-arg fn that reads request fields via the `Request.*`
    //     effects, builds an `HttpRequest`, calls the user's
    //     `handler`, then walks the response Map and dispatches per
    //     header before finalising via `Response.text`. Slot the type
    //     and fn idx now; the body lands at the end of the code
    //     section (after every helper) so the wrapper's fn idx is
    //     the highest in the module.
    let handler_wrapper: Option<HandlerWrapper> = if let Some(name) = handler_name
        && matches!(target, super::TargetMode::AverBridge)
    {
        let user_idx = fn_defs
            .iter()
            .position(|fd| fd.name == name)
            .ok_or_else(|| {
                WasmGcError::Validation(format!(
                    "--handler `{name}` doesn't match any fn in this module"
                ))
            })?;
        // wrapper is `() -> ()`; status/body land via Response.text.
        types.ty().function([], []);
        let wrapper_type = next_type_idx;
        next_type_idx += 1;
        // list_cons : (head: ref string, tail: ref list_String) -> ref list_String
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "handler wrapper requires String slot".into(),
            ))?;
        let list_idx = registry
            .list_type_idx("List<String>")
            .ok_or(WasmGcError::Validation(
                "handler wrapper requires List<String> slot".into(),
            ))?;
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(s_idx),
        });
        let l_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(list_idx),
        });
        types.ty().function([s_ref, l_ref], [l_ref]);
        let list_cons_type = next_type_idx;
        next_type_idx += 1;

        let wrapper_fn = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        let list_cons_fn = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(HandlerWrapper {
            user_handler_idx: user_idx,
            wrapper_type,
            wrapper_fn,
            list_cons_type,
            list_cons_fn,
        })
    } else {
        None
    };

    // 8) Host-bridge helpers + LM transport buffer — see
    //    `BridgeIndices` for the why. Emit only when the registry
    //    actually allocated a String slot.
    let bridge: Option<BridgeIndices> = if registry.string_array_type_idx.is_some() {
        let idx = emit_bridge_types(&mut types, &registry, &mut next_type_idx)?;
        let mut next_fn = || {
            let v = next_builtin_fn_idx;
            next_builtin_fn_idx += 1;
            v
        };
        Some(BridgeIndices {
            from_lm_type: idx.from_lm_type,
            to_lm_type: idx.to_lm_type,
            pages_type: idx.pages_type,
            grow_type: idx.grow_type,
            from_lm_fn: next_fn(),
            to_lm_fn: next_fn(),
            // `println_to_lm` reuses `to_lm_type` — same `(s: ref
            // string) -> i32` shape. The body writes `'\n'` at
            // LM[len] before returning `len + 1`.
            println_to_lm_fn: next_fn(),
            pages_fn: next_fn(),
            grow_fn: next_fn(),
        })
    } else {
        None
    };

    // 8a) `Bytes` transport for raw wasm-gc hosts. JavaScript cannot inspect
    //     GC arrays or structs directly, so expose one LM bridge call instead
    //     of forcing one exported helper call per octet. This also covers the
    //     boxed representation retained at custom-provider boundaries.
    let bytes_bridge = if matches!(target, super::TargetMode::AverBridge) {
        super::bytes_bridge::BytesBridge::allocate(
            &mut types,
            &mut next_type_idx,
            &mut next_builtin_fn_idx,
            &registry,
        )?
    } else {
        None
    };

    // 8b) `cabi_realloc` — Phase 1.3.1. The Component Model
    //     canonical ABI requires a guest export named exactly
    //     `cabi_realloc(old_ptr i32, old_size i32, align i32,
    //     new_size i32) -> i32` whenever ANY imported function
    //     returns a list, string, or other host-allocated value.
    //     Phase 1.3.1 emits it scaffolding-style on every wasip2
    //     build that has imports active; the first real consumers
    //     (Args.get / Env.get / Console.readLine / Disk.readText)
    //     come in 1.3.2+. wit-component is happy to carry an
    //     unused export — host just never calls it.
    let cabi_realloc: Option<CabiReallocIndices> =
        if matches!(target, super::TargetMode::Wasip2) && wasip2_import_count > 0 {
            types.ty().function(
                [ValType::I32, ValType::I32, ValType::I32, ValType::I32],
                [ValType::I32],
            );
            let realloc_type = next_type_idx;
            next_type_idx += 1;
            let realloc_fn = next_builtin_fn_idx;
            next_builtin_fn_idx += 1;
            Some(CabiReallocIndices {
                fn_type: realloc_type,
                fn_idx: realloc_fn,
            })
        } else {
            None
        };

    // 8c) `__rt_canonical_decode_list_string` — Phase 1.3.2.
    //     Shared helper that walks a canonical-ABI lowered
    //     `list<string>` retptr (`(list_ptr i32, list_len i32)`)
    //     into an Aver `List<String>` (cons cells of GC `(array
    //     i8)` strings). Emitted once per module when any list-
    //     returning effect that lowers via this shape is registered;
    //     today that's `Args.get` (more land in 1.3.3 / 1.5).
    //
    //     The fn signature uses the user module's `String` and
    //     `List<String>` engine-GC type indices, so allocation is
    //     gated on both being present in the registry. If the
    //     registry didn't carry them yet, the discovery walker
    //     would have failed earlier — defensive `Option` here just
    //     keeps the helper out of programs that never reach
    //     Args.get.
    let decode_list_string: Option<DecodeListStringIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::CliEnvironmentGetArguments)
            .is_some()
        && let (Some(string_idx), Some(list_string_idx)) = (
            registry.string_array_type_idx,
            registry.list_type_idx("List<String>"),
        ) {
        let list_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(list_string_idx),
        });
        types.ty().function([ValType::I32], [list_ref]);
        let decoder_type = next_type_idx;
        next_type_idx += 1;
        let decoder_fn = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DecodeListStringIndices {
            fn_type: decoder_type,
            fn_idx: decoder_fn,
            string_type_idx: string_idx,
            list_string_type_idx: list_string_idx,
        })
    } else {
        None
    };

    // 8d) `__rt_canonical_env_lookup` — Phase 1.3.3.
    //     Linear-search lookup over the canonical-ABI lowered
    //     `list<tuple<string, string>>` retptr that
    //     `wasi:cli/environment.get-environment` writes to.
    //     Signature: `(retptr i32, key_ptr i32, key_len i32) ->
    //     ref null $option_string`. Returns the matching value in
    //     Option.Some, or Option.None when no key matches.
    // Phase 1.4b — `__rt_format_iso8601(secs i64, nanos i32) ->
    // Phase 1.3.4 — `__rt_console_read_line() ->
    // Result<String, String>` body. Caches `wasi:cli/stdin.get-stdin`
    // in a wasm global (lazy-init via `-1` sentinel) and loops
    // 1-byte `wasi:io/streams.[method]input-stream.blocking-read`
    // calls until `\n` or EOF, accumulating into a `cabi_realloc`-
    // owned buffer that doubles on overflow. Returns
    // `Result.Ok(line)` on success (including partial-line-then-EOF
    // — Unix convention) and `Result.Err("EOF")` only when the
    // first read produces zero bytes.
    let console_read_line: Option<ConsoleReadLineIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::CliStdinGetStdin)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<String,String>")
    {
        let res_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        types.ty().function([], [res_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(ConsoleReadLineIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_string_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 1.4c — `__rt_time_sleep(ms i64)` helper. Subscribes
    // for a `ms * 1_000_000` nanosecond duration on the monotonic
    // clock, polls the resulting pollable to completion, drops the
    // pollable. Pollable is per-call (single-use), so the
    // `[resource-drop]` here is mandatory — without it every call
    // would leak a host-side handle. Allocation order matches the
    // funcs/codes append order below; getting these out of sync
    // mis-routes call-site `Call(idx)` to the wrong helper body.
    let time_sleep: Option<TimeSleepIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::ClocksMonotonicSubscribeDuration,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollPoll)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable)
            .is_some()
    {
        types.ty().function([ValType::I64], []);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(TimeSleepIndices { fn_type, fn_idx })
    } else {
        None
    };

    // Phase 1.5.1 — `__rt_disk_exists(path: ref string) -> i32`
    // helper. Lazy-fetches the first preopen descriptor (cached
    // in `disk_preopen_handle` global), marshals the path bytes
    // through `__rt_string_to_lm`, calls
    // `wasi:filesystem/types.[method]descriptor.stat-at` and
    // returns `1` for an `Ok` result, `0` for `Err` (and `0`
    // when no preopens are configured at all). The
    // `descriptor-stat` payload itself is left untouched.
    let disk_exists: Option<DiskExistsIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesStatAt)
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
    {
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref], [ValType::I32]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskExistsIndices { fn_type, fn_idx })
    } else {
        None
    };

    let disk_size: Option<DiskSizeIndices> = if effect_registry
        .iter()
        .any(|effect| effect == EffectName::DiskSize)
        && cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesStatAt)
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(aint_idx) = registry.aint_struct_idx
        && let Some(result_idx) = registry.result_type_idx("Result<Int,String>")
    {
        let string_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        let result_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        types.ty().function([string_ref], [result_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskSizeIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            aint_struct_type_idx: aint_idx,
            result_int_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 1.5.2 — `__rt_disk_read_text(path: ref string) ->
    // ref null $result_string_string`. Lazy-fetches the preopen,
    // calls `open-at` to obtain a per-call file descriptor,
    // calls `read-via-stream` to obtain a per-call input-stream,
    // loops `blocking-read` (chunk size 65536) until EOF, copies
    // the accumulated bytes into a fresh GC `(array i8)` for the
    // `Result.Ok` payload, then drops both the input-stream and
    // file descriptor. Any failure short-circuits to a generic
    // `Result.Err("…")` (open failure / stream failure / read
    // failure are all categorised by the operation that produced
    // the error code, ignoring the specific `error-code` enum).
    let disk_read_text: Option<DiskReadTextIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadViaStream,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<String,String>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref], [r_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskReadTextIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_string_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 1.5.3 — `__rt_disk_write_text(path: ref string,
    // content: ref string) -> ref null $result_unit_string`.
    // Mirrors `__rt_disk_read_text`'s skeleton (preopens cache +
    // open-at + via-stream + blocking-* + drops) flipped to the
    // write side: `open-flags = create | truncate` (`5`),
    // `descriptor-flags = WRITE` (`2`), `write-via-stream` for
    // the output-stream, `blocking-write-and-flush` for the
    // bytes themselves. Failure at any step short-circuits to
    // `Result.Err("...")`.
    let disk_write_text: Option<DiskWriteTextIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesWriteViaStream,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<Unit,String>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref, s_ref], [r_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskWriteTextIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_unit_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 1.5.5 — `__rt_disk_append_text(path, content) ->
    // Result<Unit, String>`. Reuses the same body emitter as
    // `__rt_disk_write_text` flipped to append mode (open-flags
    // = CREATE only, append-via-stream instead of
    // write-via-stream).
    let disk_append_text: Option<DiskWriteTextIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesAppendViaStream,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<Unit,String>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref, s_ref], [r_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskWriteTextIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_unit_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Whole-file binary Disk operations reuse the filesystem helpers above as
    // raw-octet engines and adapt only the guest carrier. The positional read
    // allocated below has its own bounded stream loop so it can pass an offset
    // to WASI and stop at the requested upper bound.
    let disk_read_bytes: Option<DiskReadBytesIndices> = if effect_registry
        .iter()
        .any(|effect| effect == EffectName::DiskReadBytes)
        && disk_read_text.is_some()
        && registry.aint_struct_idx.is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_string_idx) = registry.result_type_idx("Result<String,String>")
        && let Some(result_bytes_idx) = registry.result_type_idx("Result<Bytes,String>")
        && let Some(list_int_idx) = registry.list_type_idx("List<Int>")
    {
        let string_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        let result_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_bytes_idx),
        });
        types.ty().function([string_ref], [result_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskReadBytesIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_string_string_type_idx: result_string_idx,
            list_int_type_idx: list_int_idx,
            packed_bytes: packed_bytes_for_reads(&registry, result_bytes_idx),
        })
    } else {
        None
    };

    let disk_read_bytes_at: Option<DiskReadBytesAtIndices> = if effect_registry
        .iter()
        .any(|effect| effect == EffectName::DiskReadBytesAt)
        && cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadViaStream,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(aint_idx) = registry.aint_struct_idx
        && let Some(list_int_idx) = registry.list_type_idx("List<Int>")
        && let Some(result_idx) = registry.result_type_idx("Result<Bytes,String>")
    {
        let string_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        let int_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(aint_idx),
        });
        let result_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        types
            .ty()
            .function([string_ref, int_ref, int_ref], [result_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskReadBytesAtIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            aint_struct_type_idx: aint_idx,
            list_int_type_idx: list_int_idx,
            packed_bytes: packed_bytes_for_reads(&registry, result_idx),
        })
    } else {
        None
    };

    let allocate_disk_write_bytes = |types: &mut wasm_encoder::TypeSection,
                                     next_type_idx: &mut u32,
                                     next_builtin_fn_idx: &mut u32,
                                     effect: EffectName,
                                     text_helper_present: bool|
     -> Option<DiskWriteBytesIndices> {
        if !effect_registry.iter().any(|used| used == effect) || !text_helper_present {
            return None;
        }
        let string_idx = registry.string_array_type_idx?;
        let bytes_idx = registry
            .packed_sequence("Bytes")
            .map(|packed| packed.type_idx)
            .or_else(|| registry.record_type_idx("Bytes"))?;
        let list_int_idx = registry.list_type_idx("List<Int>")?;
        let aint_idx = registry.aint_struct_idx?;
        let result_idx = registry.result_type_idx("Result<Unit,String>")?;
        let string_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        let bytes_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(bytes_idx),
        });
        let result_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        types.ty().function([string_ref, bytes_ref], [result_ref]);
        let fn_type = *next_type_idx;
        *next_type_idx += 1;
        let fn_idx = *next_builtin_fn_idx;
        *next_builtin_fn_idx += 1;
        Some(DiskWriteBytesIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            bytes_type_idx: bytes_idx,
            list_int_type_idx: list_int_idx,
            aint_struct_type_idx: aint_idx,
            result_unit_string_type_idx: result_idx,
        })
    };
    let disk_write_bytes = allocate_disk_write_bytes(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        EffectName::DiskWriteBytes,
        disk_write_text.is_some(),
    );
    let disk_append_bytes = allocate_disk_write_bytes(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        EffectName::DiskAppendBytes,
        disk_append_text.is_some(),
    );

    // Phase 1.5.4 — `Disk.delete`, `Disk.deleteDir`, `Disk.makeDir`
    // share a generic helper: lazy-init preopen, marshal path,
    // call the matching `<op>-at`, return `Result.Ok(Unit)` on Ok-tag
    // / `Result.Err(<msg>)` on Err. Each Aver effect gets its own
    // wasm fn (different op fn idx + different err message), so
    // separate Indices structs per effect — but the body emitter is
    // a single helper parametrised by the wasi op + message.
    let alloc_path_op = |types: &mut wasm_encoder::TypeSection,
                         next_type_idx: &mut u32,
                         next_builtin_fn_idx: &mut u32,
                         op_slot: super::wasip2_imports::Wasip2ImportSlot|
     -> Option<DiskSimplePathOpIndices> {
        if cabi_realloc.is_none()
            || wasip2_imports
                .lookup_wasm_fn_idx(
                    super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
                )
                .is_none()
            || wasip2_imports.lookup_wasm_fn_idx(op_slot).is_none()
        {
            return None;
        }
        let string_idx = registry.string_array_type_idx?;
        let result_idx = registry.result_type_idx("Result<Unit,String>")?;
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref], [r_ref]);
        let fn_type = *next_type_idx;
        *next_type_idx += 1;
        let fn_idx = *next_builtin_fn_idx;
        *next_builtin_fn_idx += 1;
        Some(DiskSimplePathOpIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_unit_string_type_idx: result_idx,
        })
    };
    let disk_delete = alloc_path_op(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesUnlinkFileAt,
    );
    let disk_delete_dir = alloc_path_op(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesRemoveDirectoryAt,
    );
    let disk_make_dir = alloc_path_op(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesCreateDirectoryAt,
    );

    // `__rt_disk_sync(path: ref string) -> ref null
    // $result_unit_string`. Opens the path read-only (file OR
    // directory), calls `descriptor.sync`, drops the descriptor.
    let disk_sync: Option<DiskSyncIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesSync)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<Unit,String>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref], [r_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskSyncIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_unit_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 1.5.6 — `__rt_disk_list_dir(path: ref string) ->
    // ref null $result_list_string_string`. Opens path as a
    // directory, drives `read-directory-entry` until None,
    // accumulates each entry's name into a cons-built
    // `List<String>`. Order is filesystem-dependent (matches
    // POSIX `readdir` which doesn't promise any order either);
    // call sites that need a sorted list call `List.sort` after.
    let disk_list_dir: Option<DiskListDirIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadDirectory)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesDirectoryEntryStreamReadDirectoryEntry)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDirectoryEntryStream)
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(list_string_idx) = registry.list_type_idx("List<String>")
        && let Some(result_idx) = registry.result_type_idx("Result<List<String>,String>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        types.ty().function([s_ref], [r_ref]);
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(DiskListDirIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            list_string_type_idx: list_string_idx,
            result_list_string_string_type_idx: result_idx,
        })
    } else {
        None
    };

    // Phase 2.0 — `__rt_http_get(url: ref string) -> ref Result<
    // Http.Response, String>`. Owns the entire wasi:http pipeline
    // (URL parse + fields/request constructors + setters + handle
    // + poll + future.get + status + consume + body.stream + drain
    // + per-call drops + Http.Response build). All 16 new wasi:http
    // slots and 4 reused (poll/drop-pollable/blocking-read/drop-
    // input-stream) must be present, plus String / Result / Http
    // Response / Map<String, List<String>> type slots.
    let http_get: Option<super::wasip2_http::HttpGetIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsNew)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestNew)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetScheme)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetAuthority)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetPathWithQuery)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpOutgoingHandlerHandle)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesFutureIncomingResponseSubscribe)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollPoll)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesFutureIncomingResponseGet)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseStatus)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseConsume)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingBodyStream)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingBodyFinish)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropOutgoingRequest)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFutureIncomingResponse)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropIncomingResponse)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFutureTrailers)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropIncomingBody)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseHeaders)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsEntries)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFields)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetMethod)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestBody)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingBodyWrite)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingBodyFinish)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsAppend)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropOutgoingBody)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush)
            .is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream)
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(result_idx) = registry.result_type_idx("Result<Http.Response,String>")
        && let Some(resp_idx) = registry.record_type_idx("Http.Response")
        && let Some(map_slots) = registry.map_slots("Map<String,List<String>>")
        && let Some(list_string_idx) = registry.list_type_idx("List<String>")
        && let Some(opt_list_string_idx) = registry.option_type_idx("Option<List<String>>")
    {
        let r_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(result_idx),
        });
        let s_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        // Step J + K: 5 params total — method tag, url, content-
        // type, body, user headers map. The trailing three are
        // ignored for body-less methods (GET/HEAD/DELETE); the
        // dispatcher pushes empty values in those cases.
        let map_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(map_slots.map),
        });
        types.ty().function(
            [ValType::I32, s_ref, s_ref, s_ref, map_ref],
            [r_ref],
        );
        let fn_type = next_type_idx;
        next_type_idx += 1;
        let fn_idx = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(super::wasip2_http::HttpGetIndices {
            fn_type,
            fn_idx,
            string_type_idx: string_idx,
            result_http_response_string_type_idx: result_idx,
            http_response_type_idx: resp_idx,
            headers_keys_array_type_idx: map_slots.keys_array,
            headers_values_array_type_idx: map_slots.values_array,
            headers_hashes_array_type_idx: map_slots.hashes_array,
            headers_map_type_idx: map_slots.map,
            headers_map_diff_type_idx: map_slots.diff,
            headers_map_reroot_fn: map_helpers
                .kv_helpers("Map<String,List<String>>")
                .ok_or_else(|| {
                    WasmGcError::Validation(
                        "Http headers need the Map<String,List<String>> helpers".into(),
                    )
                })?
                .reroot,
            list_string_type_idx: list_string_idx,
            option_list_string_type_idx: opt_list_string_idx,
            aint_from_i64_fn_idx: registry.aint_from_i64_fn_idx,
        })
    } else {
        None
    };

    // Phase 4.x (0.20) — allocate the Tcp.* helper family in one
    // sweep. wireup::allocate threads the gating checks +
    // type/fn-idx bumps in a fixed order; register_funcs/emit
    // sites below pattern-match on the resulting bundle.
    let tcp = super::wasip2_tcp::wireup::allocate(
        &effect_registry,
        &registry,
        &wasip2_imports,
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
    );

    let env_get_lookup: Option<EnvGetLookupIndices> = if cabi_realloc.is_some()
        && wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::CliEnvironmentGetEnvironment,
            )
            .is_some()
        && let Some(string_idx) = registry.string_array_type_idx
        && let Some(option_string_idx) = registry.option_type_idx("Option<String>")
    {
        let opt_ref = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(option_string_idx),
        });
        types
            .ty()
            .function([ValType::I32, ValType::I32, ValType::I32], [opt_ref]);
        let lookup_type = next_type_idx;
        next_type_idx += 1;
        let lookup_fn = next_builtin_fn_idx;
        next_builtin_fn_idx += 1;
        Some(EnvGetLookupIndices {
            fn_type: lookup_type,
            fn_idx: lookup_fn,
            string_type_idx: string_idx,
            option_string_type_idx: option_string_idx,
        })
    } else {
        None
    };

    // Phase 1.4b — `__rt_format_iso8601(secs i64, nanos i32) ->
    // ref null $string`. Pure-compute helper that turns the
    // datetime returned by `wasi:clocks/wall-clock.now` into the
    // RFC3339-like string Aver's `Time.now() -> String` exposes.
    // Materialises a fresh 24-byte `(array i8)` and writes
    // `YYYY-MM-DDTHH:MM:SS.mmmZ` into it. The civil_from_days
    // arithmetic mirrors `aver-rt::format_utc_rfc3339_like`.
    // Allocated whenever wasip2 + the clocks slot are wired —
    // `wasm-opt -Oz` strips this when only `Time.unixMs` reaches
    // the import (i.e. no source-level `Time.now`). Allocation
    // position is the LAST helper before factory exports because
    // the funcs/codes append phase below emits its entry last.
    let format_iso8601: Option<FormatIso8601Indices> =
        if matches!(target, super::TargetMode::Wasip2)
            && wasip2_imports
                .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::ClocksWallClockNow)
                .is_some()
            && let Some(string_idx) = registry.string_array_type_idx
        {
            let s_ref = ValType::Ref(wasm_encoder::RefType {
                nullable: true,
                heap_type: wasm_encoder::HeapType::Concrete(string_idx),
            });
            types.ty().function([ValType::I64, ValType::I32], [s_ref]);
            let fn_type = next_type_idx;
            next_type_idx += 1;
            let fn_idx = next_builtin_fn_idx;
            next_builtin_fn_idx += 1;
            Some(FormatIso8601Indices {
                fn_type,
                fn_idx,
                string_type_idx: string_idx,
            })
        } else {
            None
        };

    // 9) Wasm-owned value factories. JS host can't construct wasm-gc
    //    structs/variants directly, so any effect import that returns
    //    a structured ref needs per-type constructor helpers exported
    //    from the binary. Same per-instantiation pattern as
    //    `__rt_string_from_lm` / per-Map probes — host calls the
    //    factory, factory does `struct.new`, returns the ref. Emitted
    //    only when the corresponding effect is registered (DCE'd
    //    otherwise by `wasm-opt -Oz`).
    let factory_exports = allocate_factory_exports(
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
        &registry,
        &effect_registry,
        packed_sequence_helpers.ops_for("Bytes").map(|ops| ops.pack),
        matches!(target, super::TargetMode::AverBridge),
    )?;
    // The wait set an external host decodes carries the program's own key
    // type, and a key with an `Int` anywhere inside it needs the same
    // full-ℤ bridges a capability boundary needs. A program that waits has
    // that boundary whether or not it declares a capability of its own.
    //
    // Only a program an external host drives has it. A wasip2 component
    // reaches its wait through the canonical ABI imports the wasip2 lowering
    // emits, so it gets neither these bridges nor the wait ABI helpers, and
    // its function indices stay where they were.
    let wait_abi = matches!(target, super::TargetMode::AverBridge)
        .then(|| registry.wait_set_type_names())
        .flatten();
    let capability_int_needed =
        capability_wasm_gc_plan.is_some_and(|plan| plan.force_bignum()) || wait_abi.is_some();
    let capability_int_abi = capability_int_needed
        .then(|| {
            Ok(super::capability_abi::IntAbiHelpers {
                from_i64: registry.aint_from_i64_fn_idx.ok_or_else(|| {
                    WasmGcError::Validation("capability Int ABI lacks from-i64 bridge".into())
                })?,
                to_i64_checked: registry.aint_to_i64_checked_fn_idx.ok_or_else(|| {
                    WasmGcError::Validation("capability Int ABI lacks checked to-i64 bridge".into())
                })?,
                from_decimal: builtin_registry
                    .lookup_wasm_fn_idx(BuiltinName::IntFromString)
                    .ok_or_else(|| {
                        WasmGcError::Validation(
                            "capability Int ABI lacks decimal parser bridge".into(),
                        )
                    })?,
                to_decimal: builtin_registry
                    .lookup_wasm_fn_idx(BuiltinName::StringFromInt)
                    .ok_or_else(|| {
                        WasmGcError::Validation(
                            "capability Int ABI lacks decimal formatter bridge".into(),
                        )
                    })?,
            })
        })
        .transpose()?;
    let capability_abi = super::capability_abi::CapabilityAbi::allocate(
        capability_wasm_gc_plan,
        wait_abi.as_ref(),
        &registry,
        capability_int_abi,
        &super::capability_abi::CollectionAbiHelpers {
            maps: &|canonical| map_helpers.kv_helpers(canonical),
            vector_current: &|canonical| {
                let element = super::types::TypeRegistry::vector_element_type(canonical)?;
                list_helpers
                    .vfl_ops_for(&format!("List<{}>", element.trim()))
                    .and_then(|ops| ops.current)
            },
            packed_sequences: &|name| packed_sequence_helpers.ops_for(name),
        },
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
    )?;

    let work_abi = super::work_abi::WorkAbi::allocate(
        if work_imports.count() > 0 {
            job_kinds.len()
        } else {
            0
        },
        &registry,
        &mut types,
        &mut next_type_idx,
        &mut next_builtin_fn_idx,
    )?;

    // 10) Caller-fn name table exports. `__caller_fn_count() -> i32`
    //     and `__caller_fn_name(i32) -> ref null $string`. Host walks
    //     `0..count` once at instantiation, decodes each ref via the
    //     LM bridge, caches in a `Vec<String>`. Per effect call: `i32`
    //     idx flows through `params.last()` → vector index lookup,
    //     no LM round-trip on the hot path.
    //
    //     Allocated only when the program has the String slot (i.e.
    //     any fn def, since `needs_string` forces the slot whenever
    //     `has_fn_defs`). Programs without fns never emit caller_fn
    //     anywhere so the exports would be unused.
    let caller_fn_table_types: Option<(u32, u32)> =
        if let Some(string_type_idx) = registry.string_array_type_idx {
            // count: () -> i32
            types.ty().function([], [ValType::I32]);
            let count_type_idx = next_type_idx;
            next_type_idx += 1;
            // name: (i32) -> (ref null $string)
            let string_ref_ty = ValType::Ref(wasm_encoder::RefType {
                nullable: true,
                heap_type: wasm_encoder::HeapType::Concrete(string_type_idx),
            });
            types.ty().function([ValType::I32], [string_ref_ty]);
            let name_type_idx = next_type_idx;
            next_type_idx += 1;
            Some((count_type_idx, name_type_idx))
        } else {
            None
        };
    // The twins' types come last, so no other index moves.
    let mut twin_type_idx: Vec<Option<u32>> = vec![None; fn_defs.len()];
    for (i, plan) in twin_plans.iter().enumerate() {
        if plan.is_some() {
            types.ty().function(
                twin_params[i].iter().copied(),
                twin_results[i].iter().copied(),
            );
            twin_type_idx[i] = Some(next_type_idx);
            next_type_idx += 1;
        }
    }
    // The builtins placed last, after the twins: no other index moves.
    let mut last_builtin_types: Vec<(BuiltinName, u32)> = Vec::new();
    for name in builtin_registry.last() {
        types
            .ty()
            .function(name.params(&registry)?, name.results(&registry)?);
        last_builtin_types.push((name, next_type_idx));
        next_type_idx += 1;
    }
    let _ = next_type_idx;

    module.section(&types);

    // ── Import section ─────────────────────────────────────────────
    //
    // Same per-target branch as the import-type emission above.
    // AverBridge writes `(import "aver" "<name>" ...)` per
    // registered effect; Wasip2 writes the canonical-ABI form
    // (`(import "wasi:cli/stdout@0.2.4" "get-stdout" ...)` etc.).
    match target {
        super::TargetMode::AverBridge => {
            if wasm_gc_import_count > 0 {
                let mut imports = ImportSection::new();
                for name in effect_registry.iter() {
                    let (module_, field) = name.import_pair();
                    let type_idx = effect_registry
                        .lookup_wasm_type_idx(name)
                        .expect("just-assigned effect type idx");
                    imports.import(module_, field, EntityType::Function(type_idx));
                }
                wasm_gc_capability_imports.emit_imports(&mut imports);
                work_imports.emit_imports(&mut imports);
                module.section(&imports);
            }
        }
        super::TargetMode::Wasip2 => {
            if wasip2_import_count > 0 {
                let mut imports = ImportSection::new();
                for slot in wasip2_imports.iter() {
                    let (module_, field) = slot.module_field_pair();
                    let type_idx = wasip2_imports
                        .lookup_wasm_type_idx(slot)
                        .expect("just-assigned wasip2 import type idx");
                    imports.import(module_, field, EntityType::Function(type_idx));
                }
                capability_imports.emit_imports(&mut imports);
                module.section(&imports);
            }
        }
    }

    // ── Function section ───────────────────────────────────────────
    let mut funcs = FunctionSection::new();
    funcs.function(start_type_idx); // _start at wasm fn idx K
    for type_idx in &fn_type_indices {
        funcs.function(*type_idx);
    }
    for name in builtin_registry.iter() {
        let type_idx = builtin_registry
            .lookup_wasm_type_idx(name)
            .expect("just-assigned builtin type idx");
        funcs.function(type_idx);
    }
    capability_imports.emit_function_section(&mut funcs);
    map_helpers.emit_function_section(&mut funcs);
    list_helpers.emit_function_section(&mut funcs);
    packed_sequence_helpers.emit_function_section(&mut funcs);
    // Eq helpers — one fn entry per registered `__eq_<TypeName>` slot,
    // then the walks of recursive types and their remembered pairs.
    for t_idx in eq_helpers_registry.function_types() {
        funcs.function(t_idx);
    }
    // Hash helpers — same shape (one entry per registered slot), then the
    // walks of recursive map keys and their remembered hashes.
    for t_idx in hash_helpers_registry.function_types() {
        funcs.function(t_idx);
    }
    if let Some(hw) = &handler_wrapper {
        funcs.function(hw.wrapper_type);
        funcs.function(hw.list_cons_type);
    }
    if let Some(b) = &bridge {
        funcs.function(b.from_lm_type);
        funcs.function(b.to_lm_type);
        // println_to_lm reuses the to_lm wasm type (same
        // `(s: ref string) -> i32` signature).
        funcs.function(b.to_lm_type);
        funcs.function(b.pages_type);
        funcs.function(b.grow_type);
    }
    if let Some(b) = &bytes_bridge {
        b.emit_function_entries(&mut funcs);
    }
    if let Some(c) = &cabi_realloc {
        funcs.function(c.fn_type);
    }
    if let Some(d) = &decode_list_string {
        funcs.function(d.fn_type);
    }
    if let Some(c) = &console_read_line {
        funcs.function(c.fn_type);
    }
    if let Some(t) = &time_sleep {
        funcs.function(t.fn_type);
    }
    if let Some(d) = &disk_exists {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_size {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_read_text {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_write_text {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_append_text {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_read_bytes {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_read_bytes_at {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_write_bytes {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_append_bytes {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_delete {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_delete_dir {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_make_dir {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_sync {
        funcs.function(d.fn_type);
    }
    if let Some(d) = &disk_list_dir {
        funcs.function(d.fn_type);
    }
    if let Some(h) = &http_get {
        funcs.function(h.fn_type);
    }
    // Tcp.* helper fns. Order is connect → format_id → parse_id →
    // write_line → read_line → close → send → ping; wireup pins it
    // so emit_*'s `Call(idx)` resolution stays stable.
    super::wasip2_tcp::wireup::register_funcs(&mut funcs, &tcp);
    if let Some(e) = &env_get_lookup {
        funcs.function(e.fn_type);
    }
    if let Some(fmt) = &format_iso8601 {
        funcs.function(fmt.fn_type);
    }
    factory_exports.emit_function_entries(&mut funcs);
    capability_abi.emit_function_entries(&mut funcs);
    work_abi.emit_function_entries(&mut funcs);
    // Caller-fn name table fns — fixed-shape entries (count + name),
    // their bodies land at the very end of the code section once
    // `caller_fn_collector` has all names. Idxs are recorded so
    // `module.section(&exports)` can wire them up without re-deriving
    // the position.
    let caller_fn_table_fns: Option<(u32, u32)> = caller_fn_table_types.map(|(c_ty, n_ty)| {
        let count_fn_idx = import_count + funcs.len();
        funcs.function(c_ty);
        let name_fn_idx = import_count + funcs.len();
        funcs.function(n_ty);
        (count_fn_idx, name_fn_idx)
    });
    // The twins, after every other fn, so no other index moves.
    let mut twins_by_id: HashMap<crate::ir::FnId, super::twins::TwinEntry> = HashMap::new();
    for (i, plan) in twin_plans.iter().enumerate() {
        if let (Some(plan), Some(ty)) = (plan, twin_type_idx[i]) {
            twins_by_id.insert(
                resolved_fn_defs[i].fn_id,
                super::twins::TwinEntry {
                    wasm_idx: import_count + funcs.len(),
                    kind: plan.kind.clone(),
                    unpacked: plan.unpacked.clone(),
                    records: plan.records.clone(),
                },
            );
            funcs.function(ty);
        }
    }
    for (name, ty) in last_builtin_types {
        builtin_registry.place_last(name, import_count + funcs.len(), ty);
        funcs.function(ty);
    }
    module.section(&funcs);

    // ── Table section (funcref table for first-class `Fn` values) ──
    //
    // One funcref table (table 0) sized to the number of address-taken
    // user fns. Each `Fn` value is a dense index into it; `Fn`-param
    // calls dispatch via `call_indirect 0`. Emitted only when at least
    // one fn is address-taken — empty programs skip the section. Binary
    // section order: Table (id 4) follows Function (id 3) and precedes
    // Memory (id 5).
    if !funcref_wasm_idxs.is_empty() {
        let n = funcref_wasm_idxs.len() as u64;
        let mut tables = TableSection::new();
        tables.table(TableType {
            element_type: RefType::FUNCREF,
            table64: false,
            minimum: n,
            maximum: Some(n),
            shared: false,
        });
        module.section(&tables);
    }

    // ── Memory section ─────────────────────────────────────────────
    //
    // 1 page initial and no declared maximum: what the transport may
    // hold is the host's to limit (a Worker has its own per-request
    // limit, V8 stops a 32-bit memory at 4 GiB), not the module's — a
    // 317 MB `Disk.readBytesAt` has to pass. The bridge helpers grow
    // on demand: `__rt_string_to_lm` checks if it can fit the
    // outgoing array and calls `memory.grow` if not.
    //
    // Two reasons to emit memory:
    // - AverBridge with a JS-host bridge: `__rt_string_to_lm` /
    //   `__rt_string_from_lm` need transport space for the
    //   `(array i8)` ↔ `(ptr, len)` boundary the JS host reads.
    // - Wasip2 with any registered canonical-ABI import: same LM
    //   transport, same helpers internally — `wasi:io/streams.
    //   [method]output-stream.blocking-write-and-flush` takes a
    //   `(ptr, len)` lowered from a `list<u8>`, plus a 12-byte
    //   retptr scratch area for the host-written
    //   `result<_, stream-error>`. The helpers are NOT exported
    //   on wasip2 (no JS host calls them); they exist purely for
    //   internal wasm-side glue at effect call sites.
    let need_memory_for_wasip2 =
        matches!(target, super::TargetMode::Wasip2) && wasip2_import_count > 0;
    if bridge.is_some() || bytes_bridge.is_some() || need_memory_for_wasip2 {
        let mut memories = wasm_encoder::MemorySection::new();
        memories.memory(wasm_encoder::MemoryType {
            minimum: 1,
            maximum: None,
            memory64: false,
            shared: false,
            page_size_log2: None,
        });
        module.section(&memories);
    }

    // ── Unicode case tables ────────────────────────────────────────
    //
    // `String.toLower` / `String.toUpper` map the whole Unicode range,
    // expansions and the final-sigma rule included, out of tables the
    // helper reads from one passive data segment. Built only when a
    // program actually calls one of the two, so every other module's
    // bytes are exactly what they were.
    let need_lower = builtin_registry.iter().any(|b| {
        matches!(
            b,
            BuiltinName::StringToLower | BuiltinName::StrCode1Lower | BuiltinName::StrFoldLower
        )
    });
    let need_upper = builtin_registry.iter().any(|b| {
        matches!(
            b,
            BuiltinName::StringToUpper | BuiltinName::StrCode1Upper | BuiltinName::StrFoldUpper
        )
    });
    let case_blob: Option<CaseBlob> = (need_lower || need_upper)
        .then(|| super::builtins::case_tables::build_blob(need_lower, need_upper));

    // ── Globals section (wasip2 resource-handle caches) ────────────
    //
    // On `TargetMode::Wasip2`, when `Console.print` / `error` / `warn`
    // is registered, the call-site glue caches the host-supplied
    // `output-stream` resource handle in a wasm global. -1 is the
    // sentinel for "not yet initialised"; the first call evaluates
    // the matching `wasi:cli/{stdout,stderr}.get-stdout/stderr`
    // import and stores the result. Per-call branch is one
    // `i32.eq` + `if` — negligible against the syscall it guards.
    //
    // Globals are emitted only when at least one of stdout/stderr
    // is actually used (`OutputStreamBlockingWriteAndFlush` registered
    // implies at least one of `CliGetStdout` / `CliGetStderr` does
    // too). Empty Aver programs hit neither and skip the section
    // entirely — no semantic change vs. Phase 1.2b1.3.
    //
    // The section itself is written once, below, so the Unicode case
    // table's cache global can join it on the plain wasm-gc target too.
    let mut globals = wasm_encoder::GlobalSection::new();
    let mut next_global_idx: u32 = 0;
    let wasip2_globals: Option<Wasip2Globals> = if matches!(target, super::TargetMode::Wasip2)
        && wasip2_import_count > 0
    {
        // Global 0 — bump-alloc cursor for `cabi_realloc`. Initial
        // value `65536` (= page 2 base). Page 1 stays reserved for
        // the `__rt_string_to_lm` transient buffer that
        // `Console.*` writes use; persistent `cabi_realloc` heap
        // grows upward from page 2 with `memory.grow` on overflow.
        // Allocated unconditionally on the wasip2 path so the
        // cabi_realloc helper has a stable global idx to read /
        // write — Phase 1.3.1 onwards consumes it; earlier phases
        // tolerate the unused global (12 bytes of section overhead).
        globals.global(
            wasm_encoder::GlobalType {
                val_type: ValType::I32,
                mutable: true,
                shared: false,
            },
            &wasm_encoder::ConstExpr::i32_const(65536),
        );
        let bump_alloc_ptr = next_global_idx;
        next_global_idx += 1;
        let stdout_handle = if wasip2_imports
            .lookup_wasm_type_idx(super::wasip2_imports::Wasip2ImportSlot::CliGetStdout)
            .is_some()
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        let stderr_handle = if wasip2_imports
            .lookup_wasm_type_idx(super::wasip2_imports::Wasip2ImportSlot::CliGetStderr)
            .is_some()
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        // Phase 1.3.4 — stdin handle cache global. Same lazy-init
        // pattern as stdout/stderr: starts as -1 sentinel, every
        // `Console.readLine` call site checks the global and runs
        // `wasi:cli/stdin.get-stdin` once on first read. The
        // resource is program-lifetime (wasmtime cleans up at
        // component exit) so we never emit `[resource-drop]`.
        let stdin_handle = if wasip2_imports
            .lookup_wasm_type_idx(super::wasip2_imports::Wasip2ImportSlot::CliStdinGetStdin)
            .is_some()
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        // Phase 1.5.1 — disk preopen descriptor cache. -1 sentinel
        // for "not yet fetched". On first `Disk.*` call the helper
        // calls `wasi:filesystem/preopens.get-directories`, takes
        // the first entry's descriptor handle, and caches it here.
        // Program-lifetime — no `[resource-drop]descriptor` for
        // the preopen, wasmtime cleans up at component exit.
        let disk_preopen_handle = if wasip2_imports
            .lookup_wasm_type_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .is_some()
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        // Phase 4 (0.20) — wasi:sockets network handle cache,
        // tcp_pool array, and tcp_next_id counter. All gated on
        // the matching slot/type registrations so non-TCP programs
        // pay nothing.
        let network_handle = if wasip2_imports
            .lookup_wasm_type_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsInstanceNetworkInstanceNetwork,
            )
            .is_some()
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        let tcp_pool = if let Some(pool_type_idx) = registry.tcp_pool_type_idx {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::Ref(wasm_encoder::RefType {
                        nullable: true,
                        heap_type: wasm_encoder::HeapType::Concrete(pool_type_idx),
                    }),
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::ref_null(wasm_encoder::HeapType::Concrete(pool_type_idx)),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        let tcp_next_id = if registry.tcp_pool_type_idx.is_some() {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(0),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        } else {
            None
        };
        let (read_at_fd, read_at_path) = if effect_registry
            .iter()
            .any(|effect| effect == EffectName::DiskReadBytesAt)
            && let Some(string_idx) = registry.string_array_type_idx
        {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I32,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i32_const(-1),
            );
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::Ref(wasm_encoder::RefType {
                        nullable: true,
                        heap_type: wasm_encoder::HeapType::Concrete(string_idx),
                    }),
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::ref_null(wasm_encoder::HeapType::Concrete(string_idx)),
            );
            let fd = next_global_idx;
            next_global_idx += 2;
            (Some(fd), Some(fd + 1))
        } else {
            (None, None)
        };
        Some(Wasip2Globals {
            bump_alloc_ptr,
            stdout_handle,
            stderr_handle,
            stdin_handle,
            disk_preopen_handle,
            read_at_fd,
            read_at_path,
            network_handle,
            tcp_pool,
            tcp_next_id,
        })
    } else {
        None
    };

    // Cache for the decoded Unicode case tables — a `(ref null
    // $string)` the case helper fills on its first non-ASCII call.
    // Appended after every wasip2 global, so those keep their indices,
    // and a module that never calls the two builtins still emits no
    // globals section at all.
    let case_table_global: Option<u32> = match &case_blob {
        Some(_) => {
            let string_idx = registry.string_array_type_idx.ok_or_else(|| {
                WasmGcError::Validation(
                    "String case helpers require the String slot to be allocated".into(),
                )
            })?;
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::Ref(wasm_encoder::RefType {
                        nullable: true,
                        heap_type: wasm_encoder::HeapType::Concrete(string_idx),
                    }),
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::ref_null(wasm_encoder::HeapType::Concrete(string_idx)),
            );
            let idx = next_global_idx;
            next_global_idx += 1;
            Some(idx)
        }
        None => None,
    };
    // jasisz/aver#1329 — the one piece of module state a job needs: the
    // counter that mints handle ids. Everything else about a job lives in
    // the handle, because the job ran at `begin`. Appended last so every
    // other global keeps its index.
    let job_next_id_global: Option<u32> = if job_kinds.is_empty() {
        None
    } else {
        globals.global(
            wasm_encoder::GlobalType {
                val_type: ValType::I64,
                mutable: true,
                shared: false,
            },
            &wasm_encoder::ConstExpr::i64_const(0),
        );
        let idx = next_global_idx;
        next_global_idx += 1;
        Some(idx)
    };
    // The reason the first `Run.fail` of a run gave: module state on both
    // wasm targets, read back by the generated loop through `Run.failure`.
    // Appended after every other global so each keeps its index, and only
    // for a program that names either operation.
    let run_failure_global: Option<u32> = if effect_registry
        .iter()
        .any(|effect| matches!(effect, EffectName::RunFail | EffectName::RunFailure))
    {
        let string_idx = registry.string_array_type_idx.ok_or_else(|| {
            WasmGcError::Validation(
                "Run.fail and Run.failure need the String slot to be allocated".into(),
            )
        })?;
        globals.global(
            wasm_encoder::GlobalType {
                val_type: ValType::Ref(wasm_encoder::RefType {
                    nullable: true,
                    heap_type: wasm_encoder::HeapType::Concrete(string_idx),
                }),
                mutable: true,
                shared: false,
            },
            &wasm_encoder::ConstExpr::ref_null(wasm_encoder::HeapType::Concrete(string_idx)),
        );
        let idx = next_global_idx;
        next_global_idx += 1;
        Some(idx)
    } else {
        None
    };
    // How long the loop waited and worked: five i64 globals on both wasm
    // targets, written by the loop's two marks around its wait and read by
    // `Run.lastTurn`. Appended last, and only for a program that reads
    // `Run.lastTurn`, whose loop is the only one that marks its waits.
    let run_turn_globals = if effect_registry.iter().any(|effect| {
        matches!(
            effect,
            EffectName::RunWaitStarts | EffectName::RunWaitEnds | EffectName::RunLastTurn
        )
    }) {
        let mut next = || {
            let idx = next_global_idx;
            next_global_idx += 1;
            idx
        };
        let allocated = super::run_turn::RunTurnGlobals {
            started: next(),
            returned: next(),
            waited: next(),
            worked: next(),
            turn: next(),
        };
        for initial in super::run_turn::RunTurnGlobals::INITIAL {
            globals.global(
                wasm_encoder::GlobalType {
                    val_type: ValType::I64,
                    mutable: true,
                    shared: false,
                },
                &wasm_encoder::ConstExpr::i64_const(initial),
            );
        }
        Some(allocated)
    } else {
        None
    };
    // The state of a comparison of recursive values, after every other
    // global and only for a program that compares one.
    let eq_walk_globals = eq_helpers_registry.emit_walk_globals(&mut globals, &mut next_global_idx);
    // The same for a hash of a recursive map key.
    let hash_walk_globals =
        hash_helpers_registry.emit_walk_globals(&mut globals, &mut next_global_idx);
    // The global section is written after the body pre-pass below, which
    // finds the `Int` literals the shared boxes are made for.

    // Phase 1.2b1.5 — `Wasip2Lowering` collects every fn / global /
    // helper idx the call-site lowering for `Console.print` /
    // `Console.error` / `Console.warn` needs to emit canonical-ABI
    // calls instead of the AverBridge `aver/console_print` import.
    // Constructed for every wasip2 module, even when no WIT import was
    // registered.  Some target-native lowerings (notably explicit Level-B
    // `Result.Err` implementations) are pure guest code and need the target
    // marker without needing a host import.  Individual optional fields still
    // say which WIT helpers are actually available.
    let wasip2_lowering: Option<super::body::Wasip2Lowering> =
        if matches!(target, super::TargetMode::Wasip2) {
            use super::wasip2_imports::Wasip2ImportSlot;
            // Console.* needs both the bridge `__rt_string_to_lm`
            // helper and the resource-handle globals; clocks /
            // random don't. So those fields are populated only when
            // their owning effects are registered, not as a
            // precondition for `Some(...)` on the whole struct.
            Some(super::body::Wasip2Lowering {
                capability_calls: capability_imports.call_lowerings(),
                get_stdout_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::CliGetStdout),
                get_stderr_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::CliGetStderr),
                blocking_write_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush),
                stdout_handle_global: wasip2_globals.as_ref().and_then(|g| g.stdout_handle),
                stderr_handle_global: wasip2_globals.as_ref().and_then(|g| g.stderr_handle),
                str_to_lm_fn_idx: bridge.as_ref().map(|b| b.to_lm_fn),
                println_to_lm_fn_idx: bridge.as_ref().map(|b| b.println_to_lm_fn),
                clocks_now_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::ClocksWallClockNow),
                clocks_monotonic_now_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::ClocksMonotonicNow),
                random_u64_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::RandomGetRandomU64),
                get_arguments_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::CliEnvironmentGetArguments),
                cabi_realloc_fn_idx: cabi_realloc.as_ref().map(|c| c.fn_idx),
                decode_list_string_fn_idx: decode_list_string.as_ref().map(|d| d.fn_idx),
                get_environment_fn_idx: wasip2_imports
                    .lookup_wasm_fn_idx(Wasip2ImportSlot::CliEnvironmentGetEnvironment),
                env_get_lookup_fn_idx: env_get_lookup.as_ref().map(|e| e.fn_idx),
                fmt_iso8601_fn_idx: format_iso8601.as_ref().map(|f| f.fn_idx),
                console_read_line_fn_idx: console_read_line.as_ref().map(|c| c.fn_idx),
                time_sleep_fn_idx: time_sleep.as_ref().map(|t| t.fn_idx),
                disk_exists_fn_idx: disk_exists.as_ref().map(|d| d.fn_idx),
                disk_size_fn_idx: disk_size.as_ref().map(|d| d.fn_idx),
                disk_read_text_fn_idx: disk_read_text.as_ref().map(|d| d.fn_idx),
                disk_write_text_fn_idx: disk_write_text.as_ref().map(|d| d.fn_idx),
                disk_append_text_fn_idx: disk_append_text.as_ref().map(|d| d.fn_idx),
                disk_read_bytes_fn_idx: disk_read_bytes.as_ref().map(|d| d.fn_idx),
                disk_read_bytes_at_fn_idx: disk_read_bytes_at.as_ref().map(|d| d.fn_idx),
                disk_write_bytes_fn_idx: disk_write_bytes.as_ref().map(|d| d.fn_idx),
                disk_append_bytes_fn_idx: disk_append_bytes.as_ref().map(|d| d.fn_idx),
                disk_delete_fn_idx: disk_delete.as_ref().map(|d| d.fn_idx),
                disk_delete_dir_fn_idx: disk_delete_dir.as_ref().map(|d| d.fn_idx),
                disk_make_dir_fn_idx: disk_make_dir.as_ref().map(|d| d.fn_idx),
                disk_sync_fn_idx: disk_sync.as_ref().map(|d| d.fn_idx),
                disk_list_dir_fn_idx: disk_list_dir.as_ref().map(|d| d.fn_idx),
                http_get_fn_idx: http_get.as_ref().map(|h| h.fn_idx),
                tcp_connect_fn_idx: tcp.connect.as_ref().map(|t| t.fn_idx),
                tcp_close_fn_idx: tcp.close.as_ref().map(|t| t.fn_idx),
                tcp_write_line_fn_idx: tcp.write_line.as_ref().map(|t| t.fn_idx),
                tcp_write_bytes_fn_idx: tcp.write_bytes.as_ref().map(|t| t.fn_idx),
                tcp_write_now_fn_idx: tcp.write_now.as_ref().map(|t| t.fn_idx),
                tcp_read_line_fn_idx: tcp.read_line.as_ref().map(|t| t.fn_idx),
                tcp_read_bytes_fn_idx: tcp.read_bytes.as_ref().map(|t| t.fn_idx),
                tcp_read_some_fn_idx: tcp.read_some.as_ref().map(|t| t.fn_idx),
                tcp_read_now_fn_idx: tcp.read_now.as_ref().map(|t| t.fn_idx),
                tcp_poll_fn_idx: tcp.poll.as_ref().map(|t| t.fn_idx),
                wait_poll_fn_idx: tcp.wait.as_ref().map(|t| t.fn_idx),
                tcp_send_fn_idx: tcp.send.as_ref().map(|t| t.fn_idx),
                tcp_send_bytes_fn_idx: tcp.send_bytes.as_ref().map(|t| t.fn_idx),
                tcp_ping_fn_idx: tcp.ping.as_ref().map(|t| t.fn_idx),
                network_handle_global: wasip2_globals.as_ref().and_then(|g| g.network_handle),
                tcp_pool_global: wasip2_globals.as_ref().and_then(|g| g.tcp_pool),
                tcp_next_id_global: wasip2_globals.as_ref().and_then(|g| g.tcp_next_id),
                tcp_slot_type_idx: registry.tcp_slot_type_idx,
                tcp_pool_type_idx: registry.tcp_pool_type_idx,
            })
        } else {
            None
        };

    // (caller_fn delivery moved from per-fn globals to an exported
    // name table; segment append + `__caller_fn_*` exports are
    // wired in the post-emit phase further down. Globals + their
    // start-fn init are gone.)

    // Build the FnId → wasm-fn-idx map. With K imports:
    //   imports at idx 0..K
    //   _start at K
    //   user fn i at K+1+i
    //   builtin at K+1+N+m (assigned by builtin_registry already)
    //
    // `resolved_fn_defs` is position-aligned with `fn_defs`
    // (`WasmGcLinkedView::build` errors if the resolver drops any
    // fn), so `resolved_fn_defs[i].fn_id` is the FnId for
    // `fn_defs[i]`. PR 9.3c switched this map from name-keyed to
    // FnId-keyed — mirror of the FnKey/FnId dispatch shape in
    // `CodegenContext::resolve_fn_def` (PR 9.3a).
    let start_wasm_idx = import_count;
    let mut by_id: HashMap<crate::ir::FnId, FnEntry> = HashMap::new();
    for (i, fd) in fn_defs.iter().enumerate() {
        let rfd = &resolved_fn_defs[i];
        by_id.insert(
            rfd.fn_id,
            FnEntry {
                wasm_idx: import_count + 1 + (i as u32),
                return_type: fd.return_type.clone(),
            },
        );
    }
    let mut builtin_idx_lookup: HashMap<String, u32> = HashMap::new();
    for name in builtin_registry.iter().chain(builtin_registry.last()) {
        let idx = builtin_registry
            .lookup_wasm_fn_idx(name)
            .expect("registered builtin has wasm fn idx");
        builtin_idx_lookup.insert(name.canonical().to_string(), idx);
    }
    let mut effect_idx_lookup: HashMap<String, u32> = HashMap::new();
    if matches!(target, super::TargetMode::AverBridge) {
        for name in effect_registry.iter() {
            let idx = effect_registry
                .lookup_wasm_fn_idx(name)
                .expect("registered effect has wasm fn idx");
            effect_idx_lookup.insert(name.canonical().to_string(), idx);
        }
        effect_idx_lookup.extend(wasm_gc_capability_imports.function_indices());
        effect_idx_lookup.extend(work_imports.function_indices());
    }
    // On `TargetMode::Wasip2` the EffectRegistry is populated by
    // discovery but never `assign_slots`'d (the import section uses
    // the parallel `Wasip2ImportRegistry` instead), so its
    // `lookup_wasm_fn_idx` returns None for every effect. Leave
    // `effect_idx_lookup` empty: the wasip2 call-site lowering goes
    // through `ctx.wasip2_lowering`, not `ctx.fn_map.effects` /
    // `ctx.effect_idx_lookup`. Effects that the wasip2 path doesn't
    // yet lower (`?!` / `!` independent-product markers, etc.) are
    // out-of-scope for Phase 1.2b1; rejection lives upstream.
    let mut map_helpers_lookup: HashMap<String, super::maps::MapKVHelpers> = HashMap::new();
    let mut map_key_helpers_lookup: HashMap<String, super::maps::KeyHelpers> = HashMap::new();
    for canonical in &registry.map_order {
        if let Some(h) = map_helpers.kv_helpers(canonical) {
            map_helpers_lookup.insert(canonical.clone(), h);
        }
        if let Some((key, _)) = super::types::parse_map_kv(canonical)
            && let Some(h) = map_helpers.key_helpers(key)
        {
            map_key_helpers_lookup.insert(super::types::normalize_compound(key), h);
        }
    }
    let mut list_ops_lookup: HashMap<String, super::lists::ListOps> = HashMap::new();
    for canonical in &registry.list_order {
        if let Some(o) = list_helpers.list_ops_for(canonical) {
            list_ops_lookup.insert(canonical.clone(), o);
        }
    }
    let mut vfl_ops_lookup: HashMap<String, super::lists::VectorFromListOps> = HashMap::new();
    for canonical in &registry.list_order {
        if let Some(o) = list_helpers.vfl_ops_for(canonical) {
            vfl_ops_lookup.insert(canonical.clone(), o);
        }
    }
    let mut zip_ops_lookup: HashMap<String, u32> = HashMap::new();
    for tup_canonical in &registry.tuple_order {
        if let Some(idx) = list_helpers.zip_op_for(tup_canonical) {
            zip_ops_lookup.insert(tup_canonical.clone(), idx);
        }
    }
    let string_split_ops = list_helpers.string_split_ops();
    let mut packed_sequence_ops: HashMap<String, super::packed_sequences::PackedSequenceOps> =
        packed_sequence_helpers
            .iter()
            .map(|(name, ops)| (name.to_string(), ops))
            .collect();
    // Mirror the flatten-derived qualified aliases onto the canonical
    // pack/unpack pairs (extra lookup keys only — helper emission walks
    // the canonical order). Keeps `FnMap::packed_sequence_ops_lookup` in
    // agreement with the registry's alias-aware `packed_sequence`.
    for (alias, canonical) in &registry.type_name_aliases {
        if let Some(ops) = packed_sequence_ops.get(canonical).copied() {
            packed_sequence_ops.entry(alias.clone()).or_insert(ops);
        }
    }
    let mut eq_helpers_lookup: HashMap<String, u32> = HashMap::new();
    for (name, _kind) in eq_helpers_registry.iter() {
        if let Some(fn_idx) = eq_helpers_registry.lookup_fn_idx(name) {
            eq_helpers_lookup.insert(name.to_string(), fn_idx);
        }
    }
    // Map<K,V> structural-eq fn idxs flow through the same lookup so
    // BinOp::Eq on a Map dispatches via `Call(__eq_Map<K,V>)` (sum_
    // or_record_eq_fn → ctx.fn_map.eq_helpers). Whitespace-free
    // canonical matches what the operand's `.ty().display()` produces
    // at the call site.
    for canonical in &registry.map_order {
        if let Some(h) = map_helpers.kv_helpers(canonical) {
            eq_helpers_lookup.insert(canonical.clone(), h.eq);
        }
    }
    // bignum slice 3 — capture the `__aint_eq` fn idx before
    // `builtin_idx_lookup` is moved into `fn_map`, so the list/vec Int-
    // element eq sites can route through it (an `i64.eq` on a `$AverInt`
    // ref is invalid wasm — a latent slice-1/2 gap for any `Vector<Int>`
    // / `List<Int>`).
    let aint_eq_fn_idx = if registry.bignum {
        builtin_idx_lookup.get("__aint_eq").copied()
    } else {
        None
    };
    // jasisz/aver#1329 — resolve each job kind against this module: the
    // wasm index of the function the manifest bound, the slots its answer is
    // built from, and the global that mints handle ids.
    let jobs = super::jobs::build_lowering(
        job_kinds,
        &registry,
        |function| {
            let flattened = function.replace('.', "_");
            fn_defs
                .iter()
                .position(|fd| fd.name == flattened || fd.name == function)
                .map(|i| import_count + 1 + (i as u32))
        },
        job_next_id_global.unwrap_or_default(),
    )?;
    let fn_map = FnMap {
        by_id,
        jobs,
        builtins: builtin_idx_lookup,
        effects: effect_idx_lookup.clone(),
        map_helpers: map_helpers_lookup,
        map_key_helpers: map_key_helpers_lookup,
        list_ops: list_ops_lookup,
        vfl_ops: vfl_ops_lookup,
        zip_ops: zip_ops_lookup,
        string_split_ops,
        packed_sequence_ops,
        eq_helpers: eq_helpers_lookup,
        eq_memo: eq_helpers_registry.memo_table().and_then(|table| {
            let globals = eq_walk_globals.as_ref()?;
            Some(super::body::EqMemo {
                lookup: table.lookup(),
                insert: table.insert(),
                drop_all: table.drop_all(),
                steps: table.steps_global(globals)?,
                seen: table.seen_global(globals)?,
            })
        }),
        funcref_table,
        call_indirect_types,
        run_failure_global,
        run_turn_globals,
        twins: twins_by_id,
        ..FnMap::default()
    };

    // The body pre-pass runs BEFORE the export section because two exports
    // depend on what the bodies turn out to call: `__aint_cmp` / `__aint_eq`
    // are exported only when the emitted user code really calls them (an
    // export is a DCE root, so exporting an uncalled helper would pin ~200
    // bytes of comparison helper into every Int module).
    //
    // Pre-register the synthesised `aver_http_handle` wrapper as a
    // caller_fn entry — `emit_handler_wrapper` (much later in the
    // code section) pushes this idx as the trailing `caller_fn_idx`
    // arg for every Request.* / Response.* effect call. Has to land
    // BEFORE the pre-pass snapshot below, otherwise data section ends
    // up with one more passive segment than the data count section
    // declared, and the validator rejects the module.
    let wrapper_caller_fn_idx: Option<u32> = handler_wrapper.as_ref().map(|_| {
        caller_fn_collector
            .borrow_mut()
            .register("aver_http_handle")
    });

    // `mir_program` was lowered + optimized up front (before the type
    // section), so the address-taken-fn scan + `call_indirect` functype
    // pre-registration could run during type-section assembly. It is
    // the SAME `optimize`d program the VM consumes.
    //
    // `mir_fn_for[i]` is `Some(&MirFn)` when the i-th fn lowered to
    // MIR (always true on valid input — every resolved fn lowers).
    // `mir_dispatch[i]` is the final per-fn non-stub decision: `true`
    // when the MIR body emitter rendered the fn, `false` when the fn got
    // a trap-stub body. It is computed once in
    // the caller_fn pre-pass below and reused verbatim by the dry-run +
    // real code-emit loops, so all three see the same path per fn and
    // the discovered locals / caller_fn registration stay consistent.
    let mir_fn_for: Vec<Option<&crate::ir::mir::MirFn>> = resolved_fn_defs
        .iter()
        .map(|rfd| mir_program.fn_by_id(rfd.fn_id))
        .collect();
    // A trap stub is the right answer for a shape the MIR body emitter does
    // not cover — the fn lowered, and the module still ships. It is the
    // wrong answer for a fn that never lowered because a name inside it did
    // not resolve: that is a compiler-side gap, and a stub turns it into a
    // trap the caller meets at run time with nothing said at build time.
    // Refuse those by name and line instead.
    for (i, mir_fn) in mir_fn_for.iter().enumerate() {
        if mir_fn.is_some() {
            continue;
        }
        let rfd = &resolved_fn_defs[i];
        let unresolved = crate::ir::hir::collect_unresolved_in_fn(rfd);
        if let Some(first) = unresolved.first() {
            // The input here is the FLATTENED program, so there is no module
            // left to name — the fn's own (mangled) name carries where it
            // came from, and the line is its module's own.
            return Err(WasmGcError::Validation(first.explain(
                &format!("fn `{}`", rfd.name),
                &format!("line {}", first.line),
            )));
        }
    }

    let mut mir_dispatch: Vec<bool> = vec![false; fn_defs.len()];
    // Whether each fn computes its `Int` trees on `i64` first (not where
    // `kept_by_printer`), decided in the pre-pass below.
    let mut trees_for: Vec<bool> = vec![false; fn_defs.len()];
    // Whether a `--certify` build keeps each fn in its ordinary form (the
    // certificate plan printer prints it): it computes no tree and calls no
    // twin.
    let mut kept_for: Vec<bool> = vec![false; fn_defs.len()];
    // The functions the printed plan of each kept fn calls.
    let mut kept_calls: Vec<Vec<u32>> = vec![Vec::new(); fn_defs.len()];
    // The boxed `Int` literals of each fn, pooled for the fns with trees.
    let mut literals_for: Vec<std::collections::BTreeSet<i64>> =
        vec![std::collections::BTreeSet::new(); fn_defs.len()];
    // Such a fn with its `Int` trees on the machine word made explicit by the
    // MIR pass (`ir::mir::int_word`), when the plan printer prints it so: it
    // is emitted and printed from this MIR, and the wall lowers its nodes.
    let mut word_fn_for: Vec<Option<crate::ir::mir::MirFn>> = vec![None; fn_defs.len()];
    let is_word_field = |e: &crate::ast::Spanned<crate::ir::mir::MirExpr>| match &e.node {
        crate::ir::mir::MirExpr::Project(p) => p.node.base.ty().is_some_and(|t| {
            let record = t.display();
            registry.is_eligible_carrier(&record) && registry.newtype_underlying(&record).is_some()
        }),
        _ => false,
    };
    let word_target = crate::ir::mir::int_word::Target {
        kept: true,
        builtins: &mir_program.builtins,
        is_word_field: &is_word_field,
        renders_raw: &|_| false,
        binop_is_raw: &|_| false,
        raw_field: &|_| false,
        int_twin_call: &|_| false,
        held: &|_| false,
    };
    // The locals of each fn emitted without `Int` trees: the plan printer
    // reads a fn with trees as it would without them, so it declines that fn
    // for the reason it has.
    let mut plain_locals_for: Vec<Option<Vec<ValType>>> = vec![None; fn_defs.len()];
    // The boxed `Int` literals of those fns: each is made once, in a global.
    let mut pooled_literals = std::collections::BTreeSet::new();
    let _reset = super::body::IntTreeReset;
    // The emitter's view the certificate plan printer reads: this compile's
    // registry and function indices.
    let cert_layout = super::cert_layout::CertLayout {
        registry: &registry,
        fn_map: &fn_map,
        symbol_table: &symbol_table,
        fn_idx: resolved_fn_defs
            .iter()
            .enumerate()
            .map(|(i, rfd)| (rfd.fn_id, import_count + 1 + i as u32))
            .collect(),
        builtins: &mir_program.builtins,
    };
    let mut trees_types = crate::codegen::cert::TypeTableBuilder::new(&cert_layout);
    // Why each fn the body emitter gave up on was left behind, in words.
    let mut stub_reasons: Vec<Option<String>> = vec![None; fn_defs.len()];

    // Pre-pass over user fn bodies — populates `caller_fn_collector`
    // with every fn name that emits caller_fn at a call site. Needed
    // before data count + data section emit because the count of
    // passive segments is `string_literals + collector.names`, and
    // data count section must precede the code section. Real body
    // emit later in the code section calls `register` again with the
    // same names; the collector is idempotent so the idx assignment
    // matches what the call sites observed during this probe. This
    // pass also decides MIR-emit vs trap-stub per fn (`mir_dispatch`):
    // the MIR emitter runs here so its caller_fn registrations match
    // the real code-emit loop. Trap-stub bodies emit no calls.
    //
    // It doubles as the liveness signal for the two comparison helper
    // exports. The MIR emitter reports through the body it is about to
    // emit and nothing else: it sets a flag on `fn_map` at the one lookup
    // every `__aint_cmp` / `__aint_eq` call site goes through. That is not
    // a second reachability analysis over the module — a helper only
    // reachable from another runtime helper (a
    // `List<Int>` element eq, say) is deliberately NOT live for this
    // purpose: no certified body cites it, so no certificate can bind it,
    // and `wasm-opt -Oz` is free to fold it away with its caller.
    for (i, _fd) in fn_defs.iter().enumerate() {
        let self_wasm_idx = import_count + 1 + (i as u32);
        let mut probe = Function::new([]);
        // Without `Int` trees: the plan printer reads this body's locals.
        super::body::set_int_trees_allowed(false);
        super::body::record_int_literals(true);
        let emitted = match mir_fn_for[i] {
            Some(mir_fn) => emit_fn_body_via_mir(
                &mut probe,
                &resolved_fn_defs[i],
                mir_fn,
                &mir_program,
                &fn_map,
                self_wasm_idx,
                &registry,
                &symbol_table,
                &effect_idx_lookup,
                &caller_fn_collector,
                wasip2_lowering.as_ref(),
            )?,
            None => None,
        };
        super::body::set_int_trees_allowed(true);
        let literals = super::body::record_int_literals(false);
        let used_mir = emitted.is_some();
        let calls = match (mir_fn_for[i], &emitted) {
            (Some(mir_fn), Some(extra)) => kept_by_printer(
                certify,
                mir_fn,
                &resolved_fn_defs[i],
                extra,
                &cert_layout,
                &mut trees_types,
            ),
            _ => None,
        };
        kept_for[i] = calls.is_some();
        kept_calls[i] = calls.unwrap_or_default();
        if kept_for[i]
            && std::env::var_os("AVER_NO_INT_TREE").is_none()
            && let Some(word_fn) = mir_fn_for[i]
                .and_then(|mir_fn| crate::ir::mir::int_word::mark_fn(mir_fn, &word_target))
        {
            let mut probe = Function::new([]);
            super::body::set_int_trees_allowed(false);
            let with_trees = emit_fn_body_via_mir(
                &mut probe,
                &resolved_fn_defs[i],
                &word_fn,
                &mir_program,
                &fn_map,
                self_wasm_idx,
                &registry,
                &symbol_table,
                &effect_idx_lookup,
                &caller_fn_collector,
                wasip2_lowering.as_ref(),
            )?;
            let scratch = super::body::int_word_locals();
            super::body::set_int_trees_allowed(true);
            let printed = with_trees.as_deref().is_some_and(|extra| {
                certify
                    && crate::codegen::cert::print_fn(
                        &word_fn,
                        &resolved_fn_defs[i],
                        extra,
                        &scratch,
                        &cert_layout,
                        &mut trees_types,
                    )
                    .is_ok()
            });
            if printed {
                word_fn_for[i] = Some(word_fn);
            }
        }
        trees_for[i] = emitted.is_some()
            && registry.bignum
            && std::env::var_os("AVER_NO_INT_TREE").is_none()
            && !kept_for[i];
        plain_locals_for[i] = emitted;
        literals_for[i] = literals;
        mir_dispatch[i] = used_mir;
        if !used_mir {
            stub_reasons[i] = Some(super::body::take_unsupported_reason().unwrap_or_else(|| {
                "a construct the wasm-gc body emitter does not lower".to_string()
            }));
        }
    }
    // A kept fn whose emitted form would still call `Int.min` or `Int.max`
    // outside a word tree is not kept: that form calls the three-way helper
    // and evaluates the picked operand again, where a plain build computes
    // the tree on the word. The certificate declines such a fn instead of
    // slowing it down. So is one that would still negate an `Int` there:
    // the printer prints no negation.
    for i in 0..fn_defs.len() {
        if !kept_for[i] {
            continue;
        }
        let body = word_fn_for[i]
            .as_ref()
            .or(mir_fn_for[i])
            .map(|f| &f.body.node);
        if body.is_some_and(|b| plain_pick(b, &mir_program.builtins)) {
            kept_for[i] = false;
            word_fn_for[i] = None;
            trees_for[i] = plain_locals_for[i].is_some()
                && registry.bignum
                && std::env::var_os("AVER_NO_INT_TREE").is_none();
        }
    }
    // A caller of an unprintable function cannot be certified. Release the
    // entire caller chain to normal optimization, including literal pooling
    // and twin calls. If those calls make an original callee dead, plan
    // renumbering declines the stale plan instead of retaining slower code
    // merely to keep its old call target alive.
    let first_user = import_count + 1;
    let user_count = fn_defs.len() as u32;
    loop {
        let mut changed = false;
        for i in 0..fn_defs.len() {
            let calls_unkept = kept_calls[i].iter().any(|&t| {
                t >= first_user
                    && t < first_user + user_count
                    && !kept_for[(t - first_user) as usize]
            });
            if kept_for[i] && calls_unkept {
                kept_for[i] = false;
                word_fn_for[i] = None;
                trees_for[i] = plain_locals_for[i].is_some()
                    && registry.bignum
                    && std::env::var_os("AVER_NO_INT_TREE").is_none();
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    let kept_names: std::collections::HashSet<String> = (0..fn_defs.len())
        .filter(|&i| kept_for[i])
        .map(|i| fn_defs[i].name.clone())
        .collect();
    for i in 0..fn_defs.len() {
        if trees_for[i] {
            pooled_literals.extend(std::mem::take(&mut literals_for[i]));
        }
    }
    // From here on a fn kept with explicit word trees is its marked MIR.
    let mir_fn_for: Vec<Option<&crate::ir::mir::MirFn>> = mir_fn_for
        .iter()
        .zip(&word_fn_for)
        .map(|(plain, word)| word.as_ref().or(*plain))
        .collect();
    // One global per literal, filled with a Small `$AverInt` the first time
    // a use reads it (`int_tree::emit_pooled_literal`). Not built by the
    // global's initializer: Wasmtime compiles every initializer that
    // allocates into one module-init function, and Cranelift's cost on that
    // function grows faster than linearly with the number of allocations in
    // it. A module with a few hundred literals (`aver verify` with a few
    // hundred cases) spent most of its compile time there; a null
    // initializer costs nothing.
    let mut literal_pool = HashMap::new();
    if let Some(aint) = registry.aint_struct_idx {
        for n in pooled_literals {
            let ty = wasm_encoder::GlobalType {
                val_type: super::types::struct_ref(aint),
                mutable: true,
                shared: false,
            };
            globals.global(
                ty,
                &wasm_encoder::ConstExpr::ref_null(HeapType::Concrete(aint)),
            );
            literal_pool.insert(n, next_global_idx);
            next_global_idx += 1;
        }
    }
    // One global per String literal, filled the first time a read builds it
    // (`strings::emit_literal_string`), so a literal or an interpolation's
    // constant pieces are not built again on every call. Null initializers,
    // for the same reason as the Int literal pool. A `--certify` build keeps
    // each literal built where it is read.
    let mut string_literal_pool = HashMap::new();
    if !certify
        && std::env::var_os("AVER_NO_STRING_LITERAL_POOL").is_none()
        && let Some(string_ty) = registry.string_array_type_idx
    {
        let mut segments: Vec<u32> = registry.string_literal_idx.values().copied().collect();
        segments.sort_unstable();
        for seg in segments {
            let ty = wasm_encoder::GlobalType {
                val_type: super::types::struct_ref(string_ty),
                mutable: true,
                shared: false,
            };
            globals.global(
                ty,
                &wasm_encoder::ConstExpr::ref_null(HeapType::Concrete(string_ty)),
            );
            string_literal_pool.insert(seg, next_global_idx);
            next_global_idx += 1;
        }
    }
    // The shared empty map of each `Map<K, V>`, after every other global.
    let map_empty_globals =
        map_helpers.emit_empty_globals(&mut globals, &mut next_global_idx, &registry)?;
    if next_global_idx > 0 {
        module.section(&globals);
    }
    super::body::set_int_literal_pool(literal_pool);
    super::body::set_string_literal_pool(string_literal_pool);

    // `fn_map` records a helper the moment the emitter resolves its index to
    // put a `call` in front of it. A fn that later bails to a trap stub can
    // therefore leave the flag set for a call the module never ships; that
    // direction only keeps an export (and its helper) alive, never drops one.
    let aint_cmp_called = fn_map.aint_cmp_called.get();
    let aint_eq_called = fn_map.aint_eq_called.get();

    // A fn the body emitter gave up on would ship as an `unreachable` stub
    // that compiles clean and traps the first time it runs. That is a
    // compile error naming the fn and what it contains. The one exception
    // is a proof helper reading a `BranchPath`: wasm-gc deliberately has no
    // `BranchPath` runtime and nothing compiled to wasm-gc can build one,
    // so the helper cannot be reached from the program; it keeps its stub.
    // `AVER_WASMGC_REQUIRE_MIR=1` refuses that exception too, for tests
    // that want to see every stub.
    let require_all = std::env::var_os("AVER_WASMGC_REQUIRE_MIR").is_some();
    let refused: Vec<String> = (0..mir_dispatch.len())
        .filter(|&i| !mir_dispatch[i])
        .filter_map(|i| {
            let reason = stub_reasons[i].as_deref().unwrap_or_default();
            let proof_only = reason.starts_with(super::body::PROOF_ONLY_BRANCH_PATH);
            (require_all || !proof_only)
                .then(|| format!("fn `{}`: {reason}", resolved_fn_defs[i].name))
        })
        .collect();
    if !refused.is_empty() {
        return Err(WasmGcError::Validation(format!(
            "the wasm-gc backend cannot compile {} of {} fns: {}",
            refused.len(),
            mir_dispatch.len(),
            refused.join("; ")
        )));
    }

    // ── Export section ─────────────────────────────────────────────
    //
    // Entry-point export name follows the `target`. AverBridge keeps
    // `_start` (the convention every JS host the wasm-gc backend
    // serves understands). Wasip2 exports `wasi:cli/run@0.2.4#run`
    // — the canonical-ABI export name for the WIT function
    // `wasi:cli/run.run`. `wit_component::ComponentEncoder` matches
    // this name against the `wasi:cli/command` world's required
    // `run` export when binding the metadata-declared component
    // surface to the core module.
    let mut exports = ExportSection::new();
    // The one wait of a turn answers in the order its own map puts its keys
    // in. The map already knows that order — `order_slots` heapsorts its
    // occupied buckets by the same canonical key order `Map.keys` uses — so
    // the host reads the wait set through it and never has to state a key
    // order of its own. That is what lets the key be any type a map accepts.
    // Only an external host walks the set this way; a wasip2 component's
    // lowering reads the set itself and carries no export for it.
    if matches!(target, super::TargetMode::AverBridge)
        && let Some(names) = registry.wait_set_type_names()
        && let Some(helpers) = map_helpers.kv_helpers(&names.set)
    {
        exports.export("__rt_wait_set_order", ExportKind::Func, helpers.order_slots);
    }
    let start_export_name: &str = match (target, proxy_mode) {
        (super::TargetMode::AverBridge, _) => "_start",
        (super::TargetMode::Wasip2, false) => "wasi:cli/run@0.2.4#run",
        // `wasi:http/incoming-handler.handle` — the proxy world's
        // sole required export. `wasmtime serve` / Spin / wasmCloud
        // route every inbound HTTP request through this.
        (super::TargetMode::Wasip2, true) => "wasi:http/incoming-handler@0.2.4#handle",
    };
    exports.export(start_export_name, ExportKind::Func, start_wasm_idx);
    // User functions a host calls by name. On `AverBridge` that is `main`
    // (whose result `_start` drops, and which a host reads as the program's
    // answer), the generated external host driver (`__workHost*`, which
    // `tools/wasm-work` runs a coordinator through) and every function the
    // entry module `exposes`; on wasip2 a host
    // reaches the program only through the world's entry point. Every other
    // function is the module's own: an export would only stop `wasm-opt` from
    // removing it once nothing calls it, and the certificate identifies a
    // function by its index, never by an export. In-process hosts that call
    // any function by name (`aver run --wasm-gc --expr`, `aver verify
    // --wasm-gc`) build with `FnExports::All`. The structural equality
    // functions (`eq_fns`) are never exported.
    const HOST_DRIVER_PREFIX: &str = "__workHost";
    let exposed: std::collections::HashSet<&str> = match target {
        super::TargetMode::AverBridge => crate::visibility::module_decl(items)
            .map(|module| module.exposes.iter().map(String::as_str).collect())
            .unwrap_or_default(),
        super::TargetMode::Wasip2 => std::collections::HashSet::new(),
    };
    for (i, fd) in fn_defs.iter().enumerate().take(user_fn_count) {
        let exported = match fn_exports {
            super::FnExports::All => true,
            super::FnExports::Exposed => {
                matches!(target, super::TargetMode::AverBridge)
                    && (fd.name == "main"
                        || fd.name.starts_with(HOST_DRIVER_PREFIX)
                        || exposed.contains(fd.name.as_str()))
            }
        };
        if exported {
            let wasm_idx = import_count + 1 + (i as u32);
            exports.export(&fd.name, ExportKind::Func, wasm_idx);
        }
    }
    if let Some(b) = &bridge {
        // The four `__rt_*` exports are JS-host-callable only — wasip2
        // hosts (wasmtime / Spin / wasmCloud) consume the canonical-
        // ABI surface, never these names. Skip them when target is
        // Wasip2 to keep the component contract clean (no leaked JS
        // runtime names in a non-JS world).
        if matches!(target, super::TargetMode::AverBridge) {
            exports.export("__rt_string_from_lm", ExportKind::Func, b.from_lm_fn);
            exports.export("__rt_string_to_lm", ExportKind::Func, b.to_lm_fn);
            exports.export("__rt_memory_pages", ExportKind::Func, b.pages_fn);
            exports.export("__rt_memory_grow", ExportKind::Func, b.grow_fn);
            // `Int = ℤ`: `Int` entry params are the `$AverInt` carrier, so
            // the host (`aver run --wasm-gc --expr`, record/replay) needs a
            // way to build one from a machine-range i64 it parsed. Re-export
            // the canonical Small constructor under a stable bridge name.
            if let Some(idx) = registry.aint_from_i64_fn_idx {
                exports.export("__rt_aint_from_i64", ExportKind::Func, idx);
            }
            // Result-returning host effects keep Int arguments boxed so an
            // out-of-i64 Big can become `Result.Err` instead of trapping in
            // guest code. Browser hosts use this bridge inside a JS try/catch;
            // native Wasmtime hosts inspect the carrier directly.
            if let Some(idx) = registry.aint_to_i64_checked_fn_idx {
                exports.export("__rt_aint_to_i64_checked", ExportKind::Func, idx);
            }
            // The certificate wall identifies the `__aint_to_index` host
            // role by this named export, exactly like the box helper above.
            // Present only when a Vector/List index extraction instantiated
            // the helper.
            if let Some(idx) = builtin_registry.lookup_wasm_fn_idx(BuiltinName::AintToIndex) {
                exports.export("__aint_to_index", ExportKind::Func, idx);
            }
            // The two Int value-vs-value comparison helpers, named exports on
            // the same rule as the box and index helpers above: the wall reads
            // the helper's function index off the export name, and pins the
            // bytes at that index against a fixed body template.
            //
            // Exported only when the emitted user code actually calls them
            // (`aint_cmp_called` / `aint_eq_called`, decided by the body
            // pre-pass above), and each helper decides on its own: an
            // equality-only module exports `__aint_eq` and not `__aint_cmp`.
            // An export is a liveness root, so exporting a helper nothing
            // calls would stop `wasm-opt -Oz` from tree-shaking it and grow
            // every Int module that never compares two values. Nothing is
            // lost on the certificate side: a comparison certificate can only
            // exist for a body that calls the helper, and such a body makes
            // it live here.
            //
            // `__aint_cmp` renders its shared sub-routines (`decompose`,
            // `strip`, `umag_cmp`) either as a `call` to a registered helper
            // or as an inlined loop, and the two shapes have different bytes.
            // Only the call shape is pinned by the wall, so the export and the
            // inline shape must never coexist: refuse to emit the module at
            // all rather than ship an export whose body the wall cannot
            // recognise. The sub-routines are registered unconditionally
            // alongside `AintCmp` under the same `registry.bignum` gate (see
            // the bignum registration block above), so this is unreachable
            // today by construction — it is a guard against a future
            // registration change silently flipping the emitted shape.
            if let Some(idx) = builtin_registry
                .lookup_wasm_fn_idx(BuiltinName::AintCmp)
                .filter(|_| aint_cmp_called)
            {
                if registry.aint_decompose_fn_idx.is_none()
                    || registry.aint_strip_fn_idx.is_none()
                    || registry.aint_umag_cmp_fn_idx.is_none()
                {
                    return Err(WasmGcError::Validation(
                        "__aint_cmp is exported as a certified host role but its shared \
                         sub-routines (decompose / strip / umag_cmp) are unregistered, so \
                         the helper body would be emitted in the inlined shape the \
                         certificate wall does not recognise"
                            .to_string(),
                    ));
                }
                exports.export("__aint_cmp", ExportKind::Func, idx);
            }
            // `__aint_eq` is self-contained (no inter-helper `call`), so it has
            // a single fixed shape and needs no such guard.
            if let Some(idx) = builtin_registry
                .lookup_wasm_fn_idx(BuiltinName::AintEq)
                .filter(|_| aint_eq_called)
            {
                exports.export("__aint_eq", ExportKind::Func, idx);
            }
        }
        exports.export("memory", ExportKind::Memory, 0);
    } else if let Some(b) = &bytes_bridge {
        b.emit_exports(&mut exports);
        exports.export("memory", ExportKind::Memory, 0);
    } else if cabi_realloc.is_some() {
        // wasip2 path with no bridge (theoretical — cabi_realloc
        // gates on `wasip2_imports.import_count() > 0` which only
        // fires when an effect that needs LM is registered, and
        // every such effect today implies a String). Defensive
        // export so the host can find memory regardless.
        exports.export("memory", ExportKind::Memory, 0);
    }
    if bridge.is_some()
        && matches!(target, super::TargetMode::AverBridge)
        && let Some(b) = &bytes_bridge
    {
        b.emit_exports(&mut exports);
    }
    if let Some(c) = &cabi_realloc {
        // Required by Component Model canonical ABI as the guest's
        // realloc callback. Phase 1.3.1 ships the impl; consumers
        // (Args.get / Env.get / Console.readLine / Disk.readText)
        // start landing in 1.3.2.
        exports.export("cabi_realloc", ExportKind::Func, c.fn_idx);
    }
    factory_exports.emit_exports(&mut exports);
    capability_abi.emit_exports(&mut exports);
    work_abi.emit_exports(&mut exports);
    if let Some(hw) = &handler_wrapper {
        exports.export("aver_http_handle", ExportKind::Func, hw.wrapper_fn);
        exports.export("__rt_list_string_cons", ExportKind::Func, hw.list_cons_fn);
        // Map<String,List<String>> bridge: the JS host needs to build
        // a request-headers map to satisfy `request_headers_load`.
        // Re-export the per-instance Map helper slots under stable
        // bridge names.
        if let Some(map_h) = map_helpers.kv_helpers("Map<String,List<String>>") {
            exports.export(
                "__rt_map_string_list_string_empty",
                ExportKind::Func,
                map_h.empty,
            );
            exports.export(
                "__rt_map_string_list_string_set",
                ExportKind::Func,
                map_h.set,
            );
        }
    }
    if let Some((count_fn_idx, name_fn_idx)) = caller_fn_table_fns {
        exports.export("__caller_fn_count", ExportKind::Func, count_fn_idx);
        exports.export("__caller_fn_name", ExportKind::Func, name_fn_idx);
    }
    module.section(&wasm_encoder::RawSection {
        id: wasm_encoder::SectionId::Export as u8,
        data: &sorted_export_payload(&exports),
    });

    // ── Element section (active funcref-table init) ────────────────
    //
    // Active segment at table 0, offset 0, initialising every slot with
    // the wasm fn idx of the i-th address-taken user fn (so table[i]
    // points at the fn whose `Fn` value carries index `i`). Emitted
    // only when the funcref table exists. Binary section order: Element
    // (id 9) follows Export (id 7) and precedes the DataCount / Code
    // sections below.
    if !funcref_wasm_idxs.is_empty() {
        let mut elements = ElementSection::new();
        elements.active(
            None,
            &ConstExpr::i32_const(0),
            Elements::Functions((&funcref_wasm_idxs[..]).into()),
        );
        module.section(&elements);
    }

    // (No StartSection — 0.16.2's caller_fn globals init is gone;
    // host reads the caller_fn name table via `__caller_fn_count`
    // + `__caller_fn_name(i)` exports at instantiation instead.)

    let caller_fn_segment_count = caller_fn_collector.borrow().names.len() as u32;

    // ── Data count section (must precede code when using passive
    //     segments via array.new_data / data.drop).
    // The case table goes LAST, so every string literal's and every
    // `__caller_fn_name`'s segment index is what it always was.
    let case_segment_count = u32::from(case_blob.is_some());
    let case_segment_idx = case_blob
        .as_ref()
        .map(|_| registry.string_literals.len() as u32 + caller_fn_segment_count);
    let total_segment_count =
        registry.string_literals.len() as u32 + caller_fn_segment_count + case_segment_count;
    if total_segment_count > 0 {
        let count = DataCountSection {
            count: total_segment_count,
        };
        module.section(&count);
    }

    // ── Code section ───────────────────────────────────────────────
    let mut codes = CodeSection::new();

    // Entry-point body. Three shapes, one slot:
    //
    // - AverBridge `_start: () -> ()` — call main, drop any return.
    //   JS host observes side effects via `aver/*` imports.
    // - Wasip2 / CliCommand `wasi:cli/run.run: () -> i32` — same
    //   call+drop, then `i32.const 0` (Ok in `result<_, _>`).
    // - Wasip2 / HttpProxy `wasi:http/incoming-handler.handle:
    //   (request, outparam) -> ()` — body is the full per-request
    //   choreography emitted via `emit_aver_http_handle`. `main`
    //   is never invoked (it's emitted as a normal user fn and
    //   never called from here). The selected handler is an explicit
    //   deployment entry point rather than an inferred listener callback.
    if proxy_mode {
        let user_handler_idx = handler_name
            .and_then(|name| fn_defs.iter().position(|fd| fd.name == name))
            .ok_or_else(|| {
                WasmGcError::Validation(format!(
                    "proxy handler `{}` doesn't match any fn in this module",
                    handler_name.unwrap_or("?")
                ))
            })?;
        let user_handler_wasm_idx = import_count + 1 + (user_handler_idx as u32);

        let string_idx = registry
            .string_array_type_idx
            .ok_or_else(|| WasmGcError::Validation("proxy mode requires String slot".into()))?;
        let http_request_idx = registry.record_type_idx("HttpRequest").ok_or_else(|| {
            WasmGcError::Validation("proxy mode requires HttpRequest record slot".into())
        })?;
        let http_response_idx = registry.record_type_idx("Http.Response").ok_or_else(|| {
            WasmGcError::Validation("proxy mode requires Http.Response record slot".into())
        })?;
        let map_slots = registry
            .map_slots("Map<String,List<String>>")
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "proxy mode requires Map<String, List<String>> slots".into(),
                )
            })?;
        let list_string_idx = registry.list_type_idx("List<String>").ok_or_else(|| {
            WasmGcError::Validation("proxy mode requires List<String> slot".into())
        })?;
        let opt_list_string_idx = registry
            .option_type_idx("Option<List<String>>")
            .ok_or_else(|| {
                WasmGcError::Validation("proxy mode requires Option<List<String>> slot".into())
            })?;
        let cabi = cabi_realloc
            .as_ref()
            .ok_or_else(|| WasmGcError::Validation("proxy mode requires cabi_realloc".into()))?
            .fn_idx;
        let bridge_ref = bridge
            .as_ref()
            .ok_or_else(|| WasmGcError::Validation("proxy mode requires bridge helpers".into()))?;
        let map_h = map_helpers
            .kv_helpers("Map<String,List<String>>")
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "proxy mode requires Map<String, List<String>> kv helpers".into(),
                )
            })?;
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!(
                    "proxy mode requires {name} import (slot not allocated)"
                ))
            })
        };
        use super::wasip2_imports::Wasip2ImportSlot as Slot;
        let indices = super::wasip2_http_handler::ServerHandlerIndices {
            fn_type: start_type_idx,
            fn_idx: start_wasm_idx,
            string_type_idx: string_idx,
            http_request_type_idx: http_request_idx,
            http_response_type_idx: http_response_idx,
            headers_keys_array_type_idx: map_slots.keys_array,
            headers_values_array_type_idx: map_slots.values_array,
            headers_hashes_array_type_idx: map_slots.hashes_array,
            headers_map_type_idx: map_slots.map,
            headers_map_diff_type_idx: map_slots.diff,
            headers_map_reroot_fn: map_helpers
                .kv_helpers("Map<String,List<String>>")
                .ok_or_else(|| {
                    WasmGcError::Validation(
                        "Http headers need the Map<String,List<String>> helpers".into(),
                    )
                })?
                .reroot,
            list_string_type_idx: list_string_idx,
            option_list_string_type_idx: opt_list_string_idx,
            aint_to_i64_checked_fn_idx: registry.aint_to_i64_checked_fn_idx,
        };
        let helpers = super::wasip2_http_handler::ServerHandlerHelperFns {
            cabi_realloc_fn: cabi,
            str_to_lm_fn: bridge_ref.to_lm_fn,
            from_lm_fn: bridge_ref.from_lm_fn,
            incoming_request_method_fn: lookup(
                Slot::HttpTypesIncomingRequestMethod,
                "incoming-request.method",
            )?,
            incoming_request_path_with_query_fn: lookup(
                Slot::HttpTypesIncomingRequestPathWithQuery,
                "incoming-request.path-with-query",
            )?,
            incoming_request_headers_fn: lookup(
                Slot::HttpTypesIncomingRequestHeaders,
                "incoming-request.headers",
            )?,
            incoming_request_consume_fn: lookup(
                Slot::HttpTypesIncomingRequestConsume,
                "incoming-request.consume",
            )?,
            drop_incoming_request_fn: lookup(
                Slot::HttpTypesResourceDropIncomingRequest,
                "[resource-drop]incoming-request",
            )?,
            fields_entries_fn: lookup(Slot::HttpTypesFieldsEntries, "fields.entries")?,
            drop_fields_fn: lookup(Slot::HttpTypesResourceDropFields, "[resource-drop]fields")?,
            incoming_body_stream_fn: lookup(
                Slot::HttpTypesIncomingBodyStream,
                "incoming-body.stream",
            )?,
            incoming_body_finish_fn: lookup(
                Slot::HttpTypesIncomingBodyFinish,
                "incoming-body.finish",
            )?,
            drop_incoming_body_fn: lookup(
                Slot::HttpTypesResourceDropIncomingBody,
                "[resource-drop]incoming-body",
            )?,
            blocking_read_fn: lookup(Slot::InputStreamBlockingRead, "input-stream.blocking-read")?,
            drop_input_stream_fn: lookup(
                Slot::IoStreamsResourceDropInputStream,
                "[resource-drop]input-stream",
            )?,
            drop_future_trailers_fn: lookup(
                Slot::HttpTypesResourceDropFutureTrailers,
                "[resource-drop]future-trailers",
            )?,
            fields_new_fn: lookup(Slot::HttpTypesFieldsNew, "[constructor]fields")?,
            fields_append_fn: lookup(Slot::HttpTypesFieldsAppend, "fields.append")?,
            outgoing_response_new_fn: lookup(
                Slot::HttpTypesOutgoingResponseNew,
                "[constructor]outgoing-response",
            )?,
            set_status_code_fn: lookup(
                Slot::HttpTypesOutgoingResponseSetStatusCode,
                "outgoing-response.set-status-code",
            )?,
            outgoing_response_body_fn: lookup(
                Slot::HttpTypesOutgoingResponseBody,
                "outgoing-response.body",
            )?,
            outgoing_body_write_fn: lookup(
                Slot::HttpTypesOutgoingBodyWrite,
                "outgoing-body.write",
            )?,
            outgoing_body_finish_fn: lookup(
                Slot::HttpTypesOutgoingBodyFinish,
                "outgoing-body.finish",
            )?,
            blocking_write_fn: lookup(
                Slot::OutputStreamBlockingWriteAndFlush,
                "output-stream.blocking-write-and-flush",
            )?,
            drop_output_stream_fn: lookup(
                Slot::IoStreamsResourceDropOutputStream,
                "[resource-drop]output-stream",
            )?,
            drop_outgoing_body_fn: lookup(
                Slot::HttpTypesResourceDropOutgoingBody,
                "[resource-drop]outgoing-body",
            )?,
            response_outparam_set_fn: lookup(
                Slot::HttpTypesResponseOutparamSet,
                "[static]response-outparam.set",
            )?,
            map_set_fn: map_h.set,
            map_get_fn: map_h.get,
            user_handler_fn: user_handler_wasm_idx,
        };
        codes.function(&super::wasip2_http_handler::emit_aver_http_handle(
            &indices, &helpers,
        ));
    } else {
        let exit_with_code_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::CliExitWithCode);
        // `main`'s Int result: the scalar `i64`, or `$AverInt` when the
        // program carries the bignum representation.
        let main_int_result = match (exit_with_code_fn, main_idx) {
            (Some(_), Some(idx)) => {
                let repr = mir_program
                    .fn_by_id(resolved_fn_defs[idx].fn_id)
                    .map(|mf| &mf.repr)
                    .unwrap_or(&default_repr);
                return_results_with_repr(
                    &fn_defs[idx].return_type,
                    Some(&registry),
                    repr.bare_return,
                )?
                .first()
                .copied()
            }
            _ => None,
        };
        let mut start = match main_int_result {
            Some(boxed @ ValType::Ref(_)) => Function::new([(1, ValType::I64), (1, boxed)]),
            Some(_) => Function::new([(1, ValType::I64)]),
            None => Function::new([]),
        };
        // A command whose `main` answers `Err` fails the `wasi:cli/run`
        // call, so the component exits non-zero the way the VM, a native
        // binary and the wasm-gc runner do.
        let mut exit_code_on_stack = false;
        if let (Some(exit_fn), Some(int_result), Some(idx)) =
            (exit_with_code_fn, main_int_result, main_idx)
        {
            // `main -> Int` names the exit status: 0 is `Ok`, 1..=255 goes
            // through `exit-with-code`, and any other value (a Big
            // included) fails the run with status 1.
            start.instruction(&Instruction::Call(import_count + 1 + (idx as u32)));
            if matches!(int_result, ValType::Ref(_)) {
                let aint = registry.aint_struct_idx.ok_or_else(|| {
                    WasmGcError::Validation("boxed Int main requires the $AverInt slot".into())
                })?;
                start.instruction(&Instruction::LocalTee(1));
                start.instruction(&Instruction::StructGet {
                    struct_type_index: aint,
                    field_index: 1,
                });
                start.instruction(&Instruction::RefIsNull);
                start.instruction(&Instruction::If(wasm_encoder::BlockType::Result(
                    ValType::I64,
                )));
                start.instruction(&Instruction::LocalGet(1));
                start.instruction(&Instruction::StructGet {
                    struct_type_index: aint,
                    field_index: 0,
                });
                start.instruction(&Instruction::Else);
                start.instruction(&Instruction::I64Const(-1));
                start.instruction(&Instruction::End);
            }
            start.instruction(&Instruction::LocalTee(0));
            start.instruction(&Instruction::I64Eqz);
            start.instruction(&Instruction::If(wasm_encoder::BlockType::Result(
                ValType::I32,
            )));
            start.instruction(&Instruction::I32Const(0));
            start.instruction(&Instruction::Else);
            start.instruction(&Instruction::LocalGet(0));
            start.instruction(&Instruction::I64Const(255));
            start.instruction(&Instruction::I64LeU);
            start.instruction(&Instruction::If(wasm_encoder::BlockType::Empty));
            start.instruction(&Instruction::LocalGet(0));
            start.instruction(&Instruction::I32WrapI64);
            start.instruction(&Instruction::Call(exit_fn));
            start.instruction(&Instruction::End);
            start.instruction(&Instruction::I32Const(1));
            start.instruction(&Instruction::End);
            exit_code_on_stack = true;
        } else if let Some(idx) = main_idx {
            let main_idx_wasm = import_count + 1 + (idx as u32);
            let return_type = fn_defs[idx].return_type.trim();
            let main_returns_value = !return_type.eq("Unit");
            start.instruction(&Instruction::Call(main_idx_wasm));
            let main_result_idx = if start_returns_i32 && return_type.starts_with("Result<") {
                registry.result_type_idx(return_type)
            } else {
                None
            };
            if let Some(result_idx) = main_result_idx {
                start.instruction(&Instruction::StructGet {
                    struct_type_index: result_idx,
                    field_index: 0,
                });
                start.instruction(&Instruction::I32Const(super::types::RESULT_OK_TAG));
                start.instruction(&Instruction::I32Ne);
                exit_code_on_stack = true;
            } else if main_returns_value {
                start.instruction(&Instruction::Drop);
            }
        }
        if start_returns_i32 && !exit_code_on_stack {
            start.instruction(&Instruction::I32Const(0));
        }
        start.instruction(&Instruction::End);
        codes.function(&start);
    }

    // The declared locals of every MIR-emitted fn, for the certificate plan
    // printer (which transcribes them; the code entry pins them).
    let mut extra_locals_for: Vec<Option<Vec<ValType>>> = vec![None; fn_defs.len()];
    // The wasm local of each `IntWord` scratch local, per fn: the plan
    // printer names them in the printed nodes.
    let mut word_locals_for: Vec<Vec<Option<u32>>> = vec![Vec::new(); fn_defs.len()];
    // The twins' bodies, emitted after every other fn (`super::twins`).
    let mut twin_codes: Vec<Function> = Vec::new();
    for (i, _fd) in fn_defs.iter().enumerate() {
        let self_wasm_idx = import_count + 1 + (i as u32);
        // Dry run: discover extra locals by emitting into a throwaway
        // fn. Cheaper than threading a separate pre-pass. The MIR/stub
        // decision (`mir_dispatch[i]`)
        // was fixed in the caller_fn pre-pass; reuse it here so the
        // discovered locals match the body the real emit produces below.
        // A fn the MIR walker doesn't cover (`mir_dispatch[i] == false`)
        // gets a `unreachable` trap stub with zero extra locals —
        // `unreachable` is polymorphic so it validates for any
        // signature. So the dry-run only needs locals for the MIR path;
        // the stub path contributes none.
        super::body::set_int_trees_allowed(trees_for[i]);
        super::body::set_twin_calls(!kept_for[i]);
        // A fn emitted with its `Int` trees on the machine word is emitted
        // from its MIR with the trees marked (`ir::mir::int_word`), read off
        // the context it is emitted in (inside its twin or not).
        let mark = |self_wasm_idx: u32| -> Result<Option<crate::ir::mir::MirFn>, WasmGcError> {
            match mir_fn_for[i] {
                Some(mir_fn) if trees_for[i] && mir_dispatch[i] => super::body::mark_int_words(
                    &resolved_fn_defs[i],
                    mir_fn,
                    &mir_program,
                    &fn_map,
                    self_wasm_idx,
                    &registry,
                    &symbol_table,
                    &effect_idx_lookup,
                    &caller_fn_collector,
                    wasip2_lowering.as_ref(),
                ),
                _ => Ok(None),
            }
        };
        let emit_body = |self_wasm_idx: u32,
                         marked: Option<&crate::ir::mir::MirFn>|
         -> Result<(Function, Vec<ValType>), WasmGcError> {
            let body_fn = marked.or(mir_fn_for[i]);
            let extra_locals_dry = if mir_dispatch[i] {
                let mut probe = Function::new([]);
                emit_fn_body_via_mir(
                    &mut probe,
                    &resolved_fn_defs[i],
                    body_fn.expect("mir_dispatch ⇒ mir_fn_for is Some"),
                    &mir_program,
                    &fn_map,
                    self_wasm_idx,
                    &registry,
                    &symbol_table,
                    &effect_idx_lookup,
                    &caller_fn_collector,
                    wasip2_lowering.as_ref(),
                )?
                .ok_or_else(|| {
                    WasmGcError::Validation(format!(
                        "MIR dispatch desync for fn `{}` (dry-run)",
                        resolved_fn_defs[i].name
                    ))
                })?
            } else {
                Vec::new()
            };
            let local_groups: Vec<(u32, ValType)> =
                extra_locals_dry.iter().map(|v| (1, *v)).collect();
            let mut func = Function::new(local_groups);
            if mir_dispatch[i] {
                emit_fn_body_via_mir(
                    &mut func,
                    &resolved_fn_defs[i],
                    body_fn.expect("mir_dispatch ⇒ mir_fn_for is Some"),
                    &mir_program,
                    &fn_map,
                    self_wasm_idx,
                    &registry,
                    &symbol_table,
                    &effect_idx_lookup,
                    &caller_fn_collector,
                    wasip2_lowering.as_ref(),
                )?
                .ok_or_else(|| {
                    WasmGcError::Validation(format!(
                        "MIR dispatch desync for fn `{}` (emit)",
                        resolved_fn_defs[i].name
                    ))
                })?;
            } else {
                emit_trap_stub_body(&mut func);
            }
            Ok((func, extra_locals_dry))
        };
        if let (Some(twin), Some(mir_fn)) =
            (fn_map.twins.get(&resolved_fn_defs[i].fn_id), mir_fn_for[i])
        {
            // The fn packs what its twin returns; the twin has the body.
            codes.function(&emit_twin_wrapper(
                &fn_defs[i].params,
                twin,
                &registry,
                &fn_map,
            )?);
            super::body::set_twin_self(Some((twin.clone(), mir_fn)));
            let marked = match mark(twin.wasm_idx) {
                Ok(marked) => marked,
                Err(e) => {
                    super::body::set_twin_self(None);
                    return Err(e);
                }
            };
            if let Some(marked) = &marked {
                super::body::set_twin_self(Some((twin.clone(), marked)));
            }
            let emitted = emit_body(twin.wasm_idx, marked.as_ref()).map(|(func, extra)| {
                (
                    func,
                    extra,
                    super::body::twin_entry_locals(),
                    super::body::twin_record_entry_locals(),
                )
            });
            super::body::set_twin_self(None);
            let (func, extra, entry, record_entry) = emitted?;
            let mut carried = super::body::string_builder_locals();
            let func = with_twin_params(
                &func,
                &extra,
                &fn_defs[i].params,
                &entry,
                &record_entry,
                &twin.records,
                &registry,
                &mut carried,
            )?;
            twin_codes.push(if mir_fn.repr.self_tail_loop && mir_dispatch[i] {
                // Outside a `--certify` build the loop runs only while every
                // `Int` param comes as its machine word (`self_tail_loop.rs`).
                let total = twin_params[i].len() as u32;
                let first_ref = total - (entry.len() + record_entry.len()) as u32;
                let packed: Vec<u32> = if certify || std::env::var_os("AVER_NO_WORD_LOOP").is_some()
                {
                    Vec::new()
                } else {
                    (first_ref..first_ref + entry.len() as u32).collect()
                };
                super::self_tail_loop::lower_split(func, twin.wasm_idx, total, &carried, &packed)?
            } else {
                func
            });
            extra_locals_for[i] = mir_dispatch[i].then_some(extra);
        } else {
            let marked = mark(self_wasm_idx)?;
            let (func, extra) = emit_body(self_wasm_idx, marked.as_ref())?;
            extra_locals_for[i] = mir_dispatch[i].then_some(extra);
            word_locals_for[i] = super::body::int_word_locals();
            let func = if mir_dispatch[i] && mir_fn_for[i].is_some_and(|f| f.repr.self_tail_loop) {
                let params = super::types::param_types(&fn_defs[i].params, Some(&registry))?;
                super::self_tail_loop::lower(
                    func,
                    self_wasm_idx,
                    params.len() as u32,
                    &super::body::string_builder_locals(),
                )?
            } else {
                func
            };
            codes.function(&func);
        }
        super::body::set_int_trees_allowed(true);
        super::body::set_twin_calls(false);
    }

    // Builtin helper bodies — emitted after user fns so their own
    // wasm fn indices come last. Bodies are stubs today (Unreachable);
    // real impls land in `builtins/` per phase 3c roadmap.
    let case_wiring = match (&case_blob, case_segment_idx, case_table_global) {
        (Some(blob), Some(data_segment_idx), Some(global_idx)) => Some(CaseWiring {
            blob,
            data_segment_idx,
            global_idx,
        }),
        _ => None,
    };
    builtin_registry.emit_helper_bodies(&mut codes, &registry, case_wiring.as_ref())?;

    capability_imports.emit_helper_bodies(
        &mut codes,
        bridge.as_ref().map(|bridge| bridge.to_lm_fn),
        bridge.as_ref().map(|bridge| bridge.from_lm_fn),
        cabi_realloc.as_ref().map(|realloc| realloc.fn_idx),
    )?;

    // Map helper bodies (hash, eq, empty, set, get, len per
    // instantiation) — emitted last so their wasm fn indices line up
    // with what `MapHelperRegistry::assign_slots` recorded.
    // Snapshot list / vector eq+hash fn idxes so map record-key
    // helpers can dispatch `List<T>` / `Vector<T>` field types
    // without cross-module lookups.
    let mut compound_eq_hash_lookup: HashMap<String, (u32, u32)> = HashMap::new();
    for canonical in &registry.list_order {
        if let Some(o) = list_helpers.list_ops_for(canonical)
            && let (Some(eq_fn), Some(hash_fn)) = (o.eq, o.hash)
        {
            compound_eq_hash_lookup.insert(canonical.clone(), (eq_fn, hash_fn));
        }
    }
    for canonical in &registry.list_order {
        // vfl_ops keyed by list canonical, but the `Vector<T>`
        // canonical is the right pseudo-K name for record-field
        // dispatch — translate.
        if let Some(elem) = TypeRegistry::list_element_type(canonical)
            && let Some(o) = list_helpers.vfl_ops_for(canonical)
            && let (Some(eq_fn), Some(hash_fn)) = (o.eq, o.hash)
        {
            compound_eq_hash_lookup.insert(format!("Vector<{}>", elem.trim()), (eq_fn, hash_fn));
        }
    }
    // Map<K,V> structural eq + commutative hash — per-instantiation
    // helpers live in MapHelperRegistry::kv. Threading them into the
    // compound lookup lets record/sum/list/vec field dispatch call
    // `__eq_Map<K,V>` / `__hash_Map<K,V>` uniformly with carriers.
    for canonical in &registry.map_order {
        if let Some(h) = map_helpers.kv_helpers(canonical) {
            compound_eq_hash_lookup.insert(canonical.clone(), (h.eq, h.hash));
        }
    }
    // Carrier eq+hash lookup — Option/Result/Tuple and proof-packed nominal
    // instantiations get their helpers from eq_helpers / hash_helpers; map
    // keys and values proxy through these. Build the pair map by zipping the
    // two registries' fn idxs by canonical.
    let mut carrier_eq_hash_lookup: HashMap<String, (u32, u32)> = HashMap::new();
    for (name, kind) in eq_helpers_registry.iter() {
        use super::body::eq_helpers::EqKind as EK;
        if matches!(
            kind,
            EK::PackedSequence | EK::OptionEq | EK::ResultEq | EK::TupleEq
        ) && let Some(eq_fn) = eq_helpers_registry.lookup_fn_idx(name)
            && let Some(hash_fn) = hash_helpers_registry.lookup_fn_idx(name)
        {
            carrier_eq_hash_lookup.insert(name.to_string(), (eq_fn, hash_fn));
        }
    }
    // A map key that reaches itself hashes and compares in steps.
    let walked_key_lookup: HashMap<String, (u32, u32)> = hash_helpers_registry
        .walked()
        .filter(|name| eq_helpers_registry.walks(name))
        .filter_map(|name| {
            let eq_fn = eq_helpers_registry.lookup_fn_idx(name)?;
            let hash_fn = hash_helpers_registry.lookup_fn_idx(name)?;
            Some((name.to_string(), (eq_fn, hash_fn)))
        })
        .collect();
    map_helpers.emit_helper_bodies(
        &mut codes,
        &registry,
        &compound_eq_hash_lookup,
        &carrier_eq_hash_lookup,
        &walked_key_lookup,
        &map_empty_globals,
    )?;

    // List / Vector.fromList / String.split-join helper bodies.
    // Snapshot eq-helper fn idxs so list/vec eq+hash bodies can
    // dispatch nominal-element `==`/hash through `Call(__eq_<X>)`.
    // Merge in list_helpers' own list/vec canonicals so `List<List<X>>`
    // / `List<Vector<X>>` element dispatch finds the inner helper.
    let string_eq_fn_idx = builtin_registry.lookup_wasm_fn_idx(BuiltinName::StringEq);
    let mut eq_helper_fn_idx_map: HashMap<String, u32> = eq_helpers_registry
        .iter()
        .filter_map(|(n, _k)| {
            eq_helpers_registry
                .lookup_fn_idx(n)
                .map(|i| (n.to_string(), i))
        })
        .collect();
    let mut hash_helper_fn_idx_map: HashMap<String, u32> = hash_helpers_registry
        .iter()
        .filter_map(|(n, _k)| {
            hash_helpers_registry
                .lookup_fn_idx(n)
                .map(|i| (n.to_string(), i))
        })
        .collect();
    for (canonical, (eq_fn, hash_fn)) in &compound_eq_hash_lookup {
        eq_helper_fn_idx_map.insert(canonical.clone(), *eq_fn);
        hash_helper_fn_idx_map.insert(canonical.clone(), *hash_fn);
    }
    list_helpers.emit_helper_bodies(
        &mut codes,
        &registry,
        string_eq_fn_idx,
        &eq_helper_fn_idx_map,
        &hash_helper_fn_idx_map,
        aint_eq_fn_idx,
    )?;
    packed_sequence_helpers.emit_helper_bodies(&mut codes, &registry)?;

    // Per-(record/sum) `__eq_<TypeName>` helper bodies — emit after
    // list helpers so any String fields can call `__wasmgc_string_eq`
    // by the index recorded above. The compound eq lookup forwards
    // `List<T>` / `Vector<T>` fn idxs so a record field of type
    // `List<Option<Int>>` (etc.) can dispatch via
    // `Call(__eq_List<…>)`. Same shape on the hash side.
    let compound_hash_lookup: HashMap<String, u32> = compound_eq_hash_lookup
        .iter()
        .map(|(n, (_, h))| (n.clone(), *h))
        .collect();
    eq_helpers_registry.emit_helper_bodies(&mut codes, &registry, eq_walk_globals.as_ref())?;
    // `__hash_<X>` helper bodies — emitted right after eq helpers so
    // every nominal/carrier hash dispatch finds its target fn_idx.
    hash_helpers_registry.emit_helper_bodies(
        &mut codes,
        &registry,
        &compound_hash_lookup,
        hash_walk_globals.as_ref(),
    )?;

    if let Some(hw) = &handler_wrapper {
        let user_handler_wasm_idx = import_count + 1 + (hw.user_handler_idx as u32);
        // Reserve a caller_fn idx for the synthesised wrapper itself.
        // `emit_handler_wrapper` pushes this constant before every
        // host-effect `Call` to satisfy the ABI's trailing
        // `caller_fn_idx: i32` param (added in 0.16). The idx was
        // pre-registered above the pre-pass so the data count section
        // already accounts for the segment.
        let wrapper_caller_fn_idx = wrapper_caller_fn_idx
            .expect("handler_wrapper present implies wrapper_caller_fn_idx pre-registered");
        codes.function(&emit_handler_wrapper(
            &registry,
            &fn_map,
            user_handler_wasm_idx,
            wrapper_caller_fn_idx,
        )?);
        codes.function(&emit_list_string_cons(&registry)?);
        let _ = hw.list_cons_type; // type idx already consumed by emit_function_section
    }

    if bridge.is_some() {
        emit_bridge_bodies(&mut codes, &registry)?;
    }
    if let Some(b) = &bytes_bridge {
        b.emit_bodies(&mut codes, &registry)?;
    }

    if cabi_realloc.is_some() {
        // `wasip2_globals` is `Some` whenever `cabi_realloc` is —
        // both gate on `wasip2_imports.import_count() > 0` and
        // `Wasip2Globals::bump_alloc_ptr` is allocated
        // unconditionally on that path. Unwrap is sound;
        // `expect` carries a louder message than a silent panic
        // if the invariant ever drifts.
        let bump_global = wasip2_globals
            .as_ref()
            .expect("cabi_realloc emit requires Wasip2Globals (same gate)")
            .bump_alloc_ptr;
        codes.function(&emit_cabi_realloc(bump_global));
    }
    if let Some(d) = &decode_list_string {
        codes.function(&emit_decode_list_string(
            d.string_type_idx,
            d.list_string_type_idx,
        ));
    }
    if let Some(c) = &console_read_line {
        let stdin_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.stdin_handle)
            .expect("console_read_line emit requires stdin_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("console_read_line emit requires cabi_realloc fn idx (gate matches)")
            .fn_idx;
        let get_stdin = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::CliStdinGetStdin)
            .expect("console_read_line emit requires CliStdinGetStdin fn idx (gate matches)");
        let blocking_read = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("console_read_line emit requires InputStreamBlockingRead fn idx");
        codes.function(&emit_console_read_line(
            c.string_type_idx,
            c.result_string_string_type_idx,
            stdin_global,
            cabi,
            get_stdin,
            blocking_read,
        ));
    }
    if time_sleep.is_some() {
        let cabi = cabi_realloc
            .as_ref()
            .expect("time_sleep emit requires cabi_realloc fn idx (gate matches)")
            .fn_idx;
        let subscribe = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::ClocksMonotonicSubscribeDuration,
            )
            .expect("time_sleep emit requires subscribe-duration fn idx (gate matches)");
        let poll = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollPoll)
            .expect("time_sleep emit requires poll fn idx (gate matches)");
        let drop_pollable = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable)
            .expect("time_sleep emit requires drop-pollable fn idx (gate matches)");
        codes.function(&emit_time_sleep(cabi, subscribe, poll, drop_pollable));
    }
    if disk_exists.is_some() {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_exists emit requires disk_preopen_handle global (gate matches)");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_exists emit requires cabi_realloc fn idx (gate matches)")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_exists emit requires bridge (string marshalling)")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_exists emit requires get-directories fn idx (gate matches)");
        let stat_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesStatAt)
            .expect("disk_exists emit requires stat-at fn idx (gate matches)");
        codes.function(&emit_disk_exists(
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            stat_at,
        ));
    }
    if let Some(indices) = &disk_size {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|globals| globals.disk_preopen_handle)
            .expect("disk_size emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_size emit requires cabi_realloc")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_size emit requires string bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_size emit requires get-directories");
        let stat_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesStatAt)
            .expect("disk_size emit requires stat-at");
        let aint_from_i64 = registry
            .aint_from_i64_fn_idx
            .expect("disk_size emit requires __aint_from_i64");
        codes.function(&emit_disk_size(
            indices,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            stat_at,
            aint_from_i64,
        ));
    }
    if let Some(rt) = &disk_read_text {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_read_text emit requires disk_preopen_handle global (gate matches)");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_read_text emit requires cabi_realloc fn idx (gate matches)")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_read_text emit requires bridge (string marshalling)")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_read_text emit requires get-directories fn idx");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_read_text emit requires open-at fn idx");
        let read_via_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadViaStream,
            )
            .expect("disk_read_text emit requires read-via-stream fn idx");
        let blocking_read = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("disk_read_text emit requires blocking-read fn idx");
        let drop_descriptor = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .expect("disk_read_text emit requires drop-descriptor fn idx");
        let drop_input_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("disk_read_text emit requires drop-input-stream fn idx");
        let bump_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("disk_read_text emit requires bump_alloc_ptr global");
        codes.function(&emit_disk_read_text(
            rt.string_type_idx,
            rt.result_string_string_type_idx,
            preopen_global,
            bump_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            read_via_stream,
            blocking_read,
            drop_descriptor,
            drop_input_stream,
        ));
    }
    // Set when `Disk.readBytesAt` keeps its descriptor; every helper that
    // changes the filesystem forgets it first.
    let read_at_handle = disk_read_bytes_at.as_ref().and_then(|read_at| {
        let globals = wasip2_globals.as_ref()?;
        Some(super::wasip2_disk_read_at::ReadAtHandle {
            fd_global: globals.read_at_fd?,
            path_global: globals.read_at_path?,
            string_type: read_at.string_type_idx,
            drop_descriptor_fn: wasip2_imports.lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )?,
        })
    });
    if let Some(wt) = &disk_write_text {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_write_text emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_write_text emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_write_text emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_write_text emit requires get-directories fn idx");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_write_text emit requires open-at fn idx");
        let write_via_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesWriteViaStream,
            )
            .expect("disk_write_text emit requires write-via-stream fn idx");
        let blocking_write = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .expect("disk_write_text emit requires blocking-write-and-flush fn idx");
        let drop_descriptor = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .expect("disk_write_text emit requires drop-descriptor fn idx");
        let drop_output_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("disk_write_text emit requires drop-output-stream fn idx");
        codes.function(&emit_disk_write_text(
            wt.string_type_idx,
            wt.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            write_via_stream,
            blocking_write,
            drop_descriptor,
            drop_output_stream,
            false, // is_append: writeText uses CREATE | TRUNCATE + write-via-stream
            read_at_handle,
        ));
    }
    if let Some(at) = &disk_append_text {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_append_text emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_append_text emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_append_text emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_append_text emit requires get-directories fn idx");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_append_text emit requires open-at fn idx");
        let append_via_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesAppendViaStream,
            )
            .expect("disk_append_text emit requires append-via-stream fn idx");
        let blocking_write = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .expect("disk_append_text emit requires blocking-write-and-flush fn idx");
        let drop_descriptor = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .expect("disk_append_text emit requires drop-descriptor fn idx");
        let drop_output_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("disk_append_text emit requires drop-output-stream fn idx");
        codes.function(&emit_disk_write_text(
            at.string_type_idx,
            at.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            append_via_stream,
            blocking_write,
            drop_descriptor,
            drop_output_stream,
            true, // is_append: CREATE only + append-via-stream (no offset arg)
            read_at_handle,
        ));
    }
    if let Some(rb) = &disk_read_bytes {
        let read_text_fn = disk_read_text
            .as_ref()
            .expect("disk_read_bytes allocation requires disk_read_text")
            .fn_idx;
        let result_ok_fn = factory_exports
            .result_bytes_string_ok
            .expect("disk_read_bytes requires Result<Bytes,String> Ok factory")
            .fn_idx;
        let result_err_fn = factory_exports
            .result_bytes_string_err
            .expect("disk_read_bytes requires Result<Bytes,String> Err factory")
            .fn_idx;
        let aint_from_i64_fn = registry
            .aint_from_i64_fn_idx
            .expect("disk_read_bytes requires __aint_from_i64");
        codes.function(&emit_disk_read_bytes(
            rb,
            read_text_fn,
            result_ok_fn,
            result_err_fn,
            aint_from_i64_fn,
        ));
    }
    if let Some(read_at) = &disk_read_bytes_at {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|globals| globals.disk_preopen_handle)
            .expect("disk_read_bytes_at requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_read_bytes_at requires cabi_realloc")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_read_bytes_at requires string bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_read_bytes_at requires get-directories");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_read_bytes_at requires open-at");
        let read_via_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadViaStream,
            )
            .expect("disk_read_bytes_at requires read-via-stream");
        let blocking_read = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("disk_read_bytes_at requires blocking-read");
        let drop_input_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("disk_read_bytes_at requires drop-input-stream");
        let result_ok = factory_exports
            .result_bytes_string_ok
            .expect("disk_read_bytes_at requires Result<Bytes,String> Ok factory")
            .fn_idx;
        let result_err = factory_exports
            .result_bytes_string_err
            .expect("disk_read_bytes_at requires Result<Bytes,String> Err factory")
            .fn_idx;
        let aint_from_i64 = registry
            .aint_from_i64_fn_idx
            .expect("disk_read_bytes_at requires __aint_from_i64");
        let bump_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("disk_read_bytes_at requires bump_alloc_ptr global");
        codes.function(&emit_disk_read_bytes_at(
            read_at,
            preopen_global,
            bump_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            read_via_stream,
            blocking_read,
            drop_input_stream,
            result_ok,
            result_err,
            aint_from_i64,
            read_at_handle.expect("disk_read_bytes_at requires its kept-descriptor globals"),
        ));
    }
    if let Some(wb) = &disk_write_bytes {
        let write_text_fn = disk_write_text
            .as_ref()
            .expect("disk_write_bytes allocation requires disk_write_text")
            .fn_idx;
        codes.function(&emit_disk_write_bytes(
            wb,
            write_text_fn,
            packed_sequence_helpers
                .ops_for("Bytes")
                .map(|ops| ops.unpack),
            "Disk.writeBytes",
        ));
    }
    if let Some(ab) = &disk_append_bytes {
        let append_text_fn = disk_append_text
            .as_ref()
            .expect("disk_append_bytes allocation requires disk_append_text")
            .fn_idx;
        codes.function(&emit_disk_write_bytes(
            ab,
            append_text_fn,
            packed_sequence_helpers
                .ops_for("Bytes")
                .map(|ops| ops.unpack),
            "Disk.appendBytes",
        ));
    }
    // Three single-call ops share `emit_disk_simple_path_op` —
    // identical pipeline (preopen + path + 4-byte retptr + tag
    // check), only the wasi op fn idx and Err message differ.
    if let Some(d) = &disk_delete {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_delete emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_delete emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_delete emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_delete emit requires get-directories fn idx");
        let op_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesUnlinkFileAt,
            )
            .expect("disk_delete emit requires unlink-file-at fn idx");
        codes.function(&emit_disk_simple_path_op(
            d.string_type_idx,
            d.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            op_fn,
            b"delete failed",
            read_at_handle,
        ));
    }
    if let Some(d) = &disk_delete_dir {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_delete_dir emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_delete_dir emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_delete_dir emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_delete_dir emit requires get-directories fn idx");
        let op_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesRemoveDirectoryAt,
            )
            .expect("disk_delete_dir emit requires remove-directory-at fn idx");
        codes.function(&emit_disk_simple_path_op(
            d.string_type_idx,
            d.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            op_fn,
            b"deleteDir failed",
            read_at_handle,
        ));
    }
    if let Some(d) = &disk_make_dir {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_make_dir emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_make_dir emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_make_dir emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_make_dir emit requires get-directories fn idx");
        let op_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesCreateDirectoryAt,
            )
            .expect("disk_make_dir emit requires create-directory-at fn idx");
        codes.function(&emit_disk_simple_path_op(
            d.string_type_idx,
            d.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            op_fn,
            b"makeDir failed",
            None,
        ));
    }
    if let Some(d) = &disk_sync {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_sync emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_sync emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_sync emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_sync emit requires get-directories fn idx");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_sync emit requires open-at fn idx");
        let sync_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesSync)
            .expect("disk_sync emit requires descriptor.sync fn idx");
        let drop_descriptor = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .expect("disk_sync emit requires drop-descriptor fn idx");
        codes.function(&emit_disk_sync(
            d.string_type_idx,
            d.result_unit_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            sync_fn,
            drop_descriptor,
        ));
    }
    if let Some(ld) = &disk_list_dir {
        let preopen_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.disk_preopen_handle)
            .expect("disk_list_dir emit requires disk_preopen_handle global");
        let cabi = cabi_realloc
            .as_ref()
            .expect("disk_list_dir emit requires cabi_realloc fn idx")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("disk_list_dir emit requires bridge")
            .to_lm_fn;
        let get_directories = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemPreopensGetDirectories,
            )
            .expect("disk_list_dir emit requires get-directories fn idx");
        let open_at = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesOpenAt)
            .expect("disk_list_dir emit requires open-at fn idx");
        let read_directory = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesReadDirectory,
            )
            .expect("disk_list_dir emit requires read-directory fn idx");
        let read_dir_entry = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesDirectoryEntryStreamReadDirectoryEntry,
            )
            .expect("disk_list_dir emit requires read-directory-entry fn idx");
        let drop_descriptor = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDescriptor,
            )
            .expect("disk_list_dir emit requires drop-descriptor fn idx");
        let drop_dir_stream = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::FilesystemTypesResourceDropDirectoryEntryStream,
            )
            .expect("disk_list_dir emit requires drop-directory-entry-stream fn idx");
        codes.function(&emit_disk_list_dir(
            ld.string_type_idx,
            ld.list_string_type_idx,
            ld.result_list_string_string_type_idx,
            preopen_global,
            cabi,
            str_to_lm,
            get_directories,
            open_at,
            read_directory,
            read_dir_entry,
            drop_descriptor,
            drop_dir_stream,
        ));
    }
    if let Some(hg) = &http_get {
        let cabi = cabi_realloc
            .as_ref()
            .expect("http_get emit requires cabi_realloc fn idx (gate matches)")
            .fn_idx;
        let str_to_lm = bridge
            .as_ref()
            .expect("http_get emit requires bridge (string marshalling)")
            .to_lm_fn;
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot, name: &'static str| -> u32 {
            wasip2_imports
                .lookup_wasm_fn_idx(slot)
                .unwrap_or_else(|| panic!("http_get emit requires {name} fn idx"))
        };
        let helpers = super::wasip2_http::HttpGetHelperFns {
            cabi_realloc_fn: cabi,
            str_to_lm_fn: str_to_lm,
            fields_new_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsNew,
                "HttpTypesFieldsNew",
            ),
            outgoing_request_new_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestNew,
                "HttpTypesOutgoingRequestNew",
            ),
            set_scheme_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetScheme,
                "HttpTypesOutgoingRequestSetScheme",
            ),
            set_authority_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetAuthority,
                "HttpTypesOutgoingRequestSetAuthority",
            ),
            set_path_with_query_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetPathWithQuery,
                "HttpTypesOutgoingRequestSetPathWithQuery",
            ),
            handle_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpOutgoingHandlerHandle,
                "HttpOutgoingHandlerHandle",
            ),
            future_subscribe_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesFutureIncomingResponseSubscribe,
                "HttpTypesFutureIncomingResponseSubscribe",
            ),
            poll_fn: lookup(super::wasip2_imports::Wasip2ImportSlot::IoPollPoll, "IoPollPoll"),
            drop_pollable_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
                "IoPollResourceDropPollable",
            ),
            future_get_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesFutureIncomingResponseGet,
                "HttpTypesFutureIncomingResponseGet",
            ),
            status_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseStatus,
                "HttpTypesIncomingResponseStatus",
            ),
            consume_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseConsume,
                "HttpTypesIncomingResponseConsume",
            ),
            body_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingBodyStream,
                "HttpTypesIncomingBodyStream",
            ),
            blocking_read_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead,
                "InputStreamBlockingRead",
            ),
            body_finish_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingBodyFinish,
                "HttpTypesIncomingBodyFinish",
            ),
            drop_input_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
                "IoStreamsResourceDropInputStream",
            ),
            drop_outgoing_request_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropOutgoingRequest,
                "HttpTypesResourceDropOutgoingRequest",
            ),
            drop_future_response_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFutureIncomingResponse,
                "HttpTypesResourceDropFutureIncomingResponse",
            ),
            drop_incoming_response_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropIncomingResponse,
                "HttpTypesResourceDropIncomingResponse",
            ),
            drop_future_trailers_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFutureTrailers,
                "HttpTypesResourceDropFutureTrailers",
            ),
            // Step F + G additions.
            drop_incoming_body_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropIncomingBody,
                "HttpTypesResourceDropIncomingBody",
            ),
            headers_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesIncomingResponseHeaders,
                "HttpTypesIncomingResponseHeaders",
            ),
            entries_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsEntries,
                "HttpTypesFieldsEntries",
            ),
            drop_fields_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropFields,
                "HttpTypesResourceDropFields",
            ),
            from_lm_fn: bridge
                .as_ref()
                .expect("http_get emit requires bridge (from_lm helper)")
                .from_lm_fn,
            map_set_fn: fn_map
                .map_helpers
                .get("Map<String,List<String>>")
                .expect("http_get emit requires Map<String,List<String>> helpers")
                .set,
            map_get_fn: fn_map
                .map_helpers
                .get("Map<String,List<String>>")
                .expect("http_get emit requires Map<String,List<String>> helpers")
                .get,
            set_method_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestSetMethod,
                "HttpTypesOutgoingRequestSetMethod",
            ),
            outgoing_request_body_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingRequestBody,
                "HttpTypesOutgoingRequestBody",
            ),
            outgoing_body_write_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingBodyWrite,
                "HttpTypesOutgoingBodyWrite",
            ),
            outgoing_body_finish_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesOutgoingBodyFinish,
                "HttpTypesOutgoingBodyFinish",
            ),
            fields_append_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesFieldsAppend,
                "HttpTypesFieldsAppend",
            ),
            drop_outgoing_body_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::HttpTypesResourceDropOutgoingBody,
                "HttpTypesResourceDropOutgoingBody",
            ),
            blocking_write_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
                "OutputStreamBlockingWriteAndFlush",
            ),
            drop_output_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
                "IoStreamsResourceDropOutputStream",
            ),
        };
        codes.function(&super::wasip2_http::emit_http_get(hg, &helpers));
    }
    // Phase 4.2.1 (0.20) — stub `__rt_tcp_connect` body. Reads the
    // pre-registered "tcp: connect not yet implemented" data segment,
    // wraps it via `__rt_result_tcp_connection_string_err`, returns.
    // No wasi:sockets calls happen here yet; the real DNS / socket /
    // connect pipeline replaces this body in Phase 4.2.2+.
    if let Some(tc) = &tcp.connect {
        let result_err_fn = factory_exports
            .result_tcp_connection_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires \
                     __rt_result_tcp_connection_string_err factory slot"
                        .into(),
                )
            })?
            .fn_idx;
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.connect emit requires {name} fn idx"))
            })
        };
        let instance_network_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsInstanceNetworkInstanceNetwork,
            "SocketsInstanceNetworkInstanceNetwork",
        )?;
        let resolve_addresses_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddresses,
            "SocketsIpNameLookupResolveAddresses",
        )?;
        let drop_resolve_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResourceDropResolveAddressStream,
            "SocketsIpNameLookupResourceDropResolveAddressStream",
        )?;
        let stream_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddressStreamSubscribe,
            "SocketsIpNameLookupResolveAddressStreamSubscribe",
        )?;
        let poll_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollPoll,
            "IoPollPoll",
        )?;
        let drop_pollable_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
            "IoPollResourceDropPollable",
        )?;
        let resolve_next_address_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveNextAddress,
            "SocketsIpNameLookupResolveNextAddress",
        )?;
        let create_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpCreateSocketCreateTcpSocket,
            "SocketsTcpCreateSocketCreateTcpSocket",
        )?;
        let start_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpStartConnect,
            "SocketsTcpStartConnect",
        )?;
        let socket_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpSubscribe,
            "SocketsTcpSubscribe",
        )?;
        let finish_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpFinishConnect,
            "SocketsTcpFinishConnect",
        )?;
        let drop_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            "SocketsTcpResourceDropTcpSocket",
        )?;
        let network_handle_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.network_handle)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires network_handle global \
                     (Phase 4.1b wireup gate)"
                        .into(),
                )
            })?;
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.connect emit requires cabi_realloc fn idx".into())
        })?;
        let str_to_lm_fn = bridge.as_ref().map(|b| b.to_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.connect emit requires bridge (__rt_string_to_lm fn idx)".into(),
            )
        })?;
        let (_format_id_ty, format_id_fn) = tcp
            .format_id
            .expect("tcp_format_id allocated when tcp.connect is allocated");
        let record_make_fn = factory_exports
            .tcp_connection_make
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires __rt_record_tcp_connection_make factory slot".into(),
                )
            })?
            .fn_idx;
        let result_ok_fn = factory_exports
            .result_tcp_connection_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires __rt_result_tcp_connection_string_ok factory slot"
                        .into(),
                )
            })?
            .fn_idx;
        let tcp_next_id_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_next_id)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires tcp_next_id global (Phase 4.1b gate)".into(),
                )
            })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.connect emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let tcp_slot_type_idx = registry
            .tcp_slot_type_idx
            .expect("tcp_slot type slot allocated alongside tcp_pool when needs_tcp");
        let tcp_pool_type_idx = registry
            .tcp_pool_type_idx
            .expect("tcp_pool type slot allocated alongside tcp_slot when needs_tcp");
        // Phase 4.2.2e — stale-slot recovery needs `shutdown` +
        // Phase 4.7+ fix #10 — pool wraparound now refuses with Err
        // instead of force-dropping the live occupant, so the
        // stale-recovery shutdown/drop trio is gone. close + helper
        // emit still pulls those slots from `wasip2_imports`.
        let bump_alloc_ptr_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("tcp.connect emit requires bump_alloc_ptr global (Phase 4.2.2f rewind)");
        let helpers = super::wasip2_tcp::TcpConnectHelperFns {
            pool: super::wasip2_tcp::TcpConnectPool {
                tcp_next_id_global,
                tcp_pool_global,
                tcp_slot_type_idx,
                tcp_pool_type_idx,
                bump_alloc_ptr_global,
            },
            dns: super::wasip2_tcp::TcpConnectDns {
                instance_network_fn,
                network_handle_global,
                resolve_addresses_fn,
                resolve_next_address_fn,
                drop_resolve_stream_fn,
                stream_subscribe_fn,
                poll_fn,
                drop_pollable_fn,
            },
            socket: super::wasip2_tcp::TcpConnectSocket {
                create_tcp_socket_fn,
                start_connect_fn,
                finish_connect_fn,
                socket_subscribe_fn,
                drop_tcp_socket_fn,
            },
            materialize: super::wasip2_tcp::TcpConnectMaterialize {
                cabi_realloc_fn,
                str_to_lm_fn,
                format_id_fn,
                record_make_fn,
                result_ok_fn,
                result_err_fn,
            },
        };
        codes.function(&super::wasip2_tcp::emit_tcp_connect_stub(tc, &helpers));
        let string_type_idx = registry
            .string_array_type_idx
            .expect("tcp_format_id requires string slot");
        let from_lm_fn = bridge.as_ref().map(|b| b.from_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp_format_id requires bridge (__rt_string_from_lm fn idx)".into(),
            )
        })?;
        codes.function(&super::wasip2_tcp::emit_tcp_format_id(
            string_type_idx,
            from_lm_fn,
        ));
    }
    // parse_id is emitted independently of connect — close / write /
    // read can be the only consumers (e.g. a fn that takes a
    // `Tcp.Connection` as input without ever calling `Tcp.connect`).
    if tcp.parse_id.is_some() {
        let string_type_idx = registry
            .string_array_type_idx
            .expect("tcp_parse_id allocated when registry has the string slot");
        codes.function(&super::wasip2_tcp::emit_tcp_parse_id(string_type_idx));
    }
    // Code-section order MUST match allocation order in
    // tcp_*_fn_type_idx blocks above: connect → format_id →
    // parse_id → write_line → write_bytes → read_line → close → send. Diverging
    // shifts every Call(idx) and surfaces as wasm validator
    // type-mismatch errors at cryptic offsets.
    if let Some(tw) = &tcp.write_line {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.write_line gated on tcp_parse_id allocation");
        let str_to_lm_fn = bridge.as_ref().map(|b| b.to_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.write_line emit requires bridge (__rt_string_to_lm fn idx)".into(),
            )
        })?;
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.write_line emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_write_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .expect("tcp.write_line gate requires blocking-write slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.write_line gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.write_line gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.write_line gate requires drop-tcp-socket slot");
        let result_ok_fn = factory_exports
            .result_unit_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_line emit requires __rt_result_unit_string_ok factory slot".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_unit_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_line emit requires __rt_result_unit_string_err factory slot".into(),
                )
            })?
            .fn_idx;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_line emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let helpers = super::wasip2_tcp::TcpWriteLineHelperFns {
            parse_id_fn,
            str_to_lm_fn,
            cabi_realloc_fn,
            blocking_write_fn,
            result_ok_fn,
            result_err_fn,
            tcp_pool_global,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.write_line emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_write_line(tw, &helpers));
    }
    if let Some(tw) = &tcp.write_bytes {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.write_bytes gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.write_bytes emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_write_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            )
            .expect("tcp.write_bytes gate requires blocking-write slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.write_bytes gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.write_bytes gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.write_bytes gate requires drop-tcp-socket slot");
        let result_ok_fn = factory_exports
            .result_unit_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_bytes emit requires Result<Unit,String> Ok factory".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_unit_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_bytes emit requires Result<Unit,String> Err factory".into(),
                )
            })?
            .fn_idx;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_bytes emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let helpers = super::wasip2_tcp::TcpWriteBytesHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            blocking_write_fn,
            result_ok_fn,
            result_err_fn,
            tcp_pool_global,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.write_bytes emit requires bump_alloc_ptr global"),
            bytes_unpack_fn: packed_sequence_helpers
                .ops_for("Bytes")
                .map(|ops| ops.unpack),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_write_bytes(tw, &helpers));
    }
    if let Some(tw) = &tcp.write_now {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.write_now gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.write_now emit requires cabi_realloc fn idx".into())
        })?;
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.write_now emit requires {name} fn idx"))
            })
        };
        let result_ok_fn = factory_exports
            .result_int_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_now emit requires Result<Int,String> Ok factory".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_int_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.write_now emit requires Result<Int,String> Err factory".into(),
                )
            })?
            .fn_idx;
        let aint_from_i64_fn = registry.aint_from_i64_fn_idx.ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.write_now emit requires __aint_from_i64 for the accepted count".into(),
            )
        })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation("tcp.write_now emit requires tcp_pool global".into())
            })?;
        let helpers = super::wasip2_tcp::TcpWriteNowHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            check_write_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamCheckWrite,
                "OutputStreamCheckWrite",
            )?,
            write_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamWrite,
                "OutputStreamWrite",
            )?,
            flush_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamFlush,
                "OutputStreamFlush",
            )?,
            result_ok_fn,
            result_err_fn,
            aint_from_i64_fn,
            tcp_pool_global,
            drop_input_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
                "IoStreamsResourceDropInputStream",
            )?,
            drop_output_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
                "IoStreamsResourceDropOutputStream",
            )?,
            drop_tcp_socket_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
                "SocketsTcpResourceDropTcpSocket",
            )?,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.write_now emit requires bump_alloc_ptr global"),
            bytes_unpack_fn: packed_sequence_helpers
                .ops_for("Bytes")
                .map(|ops| ops.unpack),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_write_now(tw, &helpers));
    }
    if let Some(tr) = &tcp.read_line {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.read_line gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.read_line emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_read_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("tcp.read_line gate requires blocking-read slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.read_line gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.read_line gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.read_line gate requires drop-tcp-socket slot");
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_line emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let helpers = super::wasip2_tcp::TcpReadLineHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            blocking_read_fn,
            tcp_pool_global,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.read_line emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_read_line(tr, &helpers));
    }
    if let Some(tr) = &tcp.read_bytes {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.read_bytes gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.read_bytes emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_read_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("tcp.read_bytes gate requires blocking-read slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.read_bytes gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.read_bytes gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.read_bytes gate requires drop-tcp-socket slot");
        let result_ok_fn = factory_exports
            .result_bytes_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_bytes emit requires Result<Bytes,String> Ok factory".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_bytes_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_bytes emit requires Result<Bytes,String> Err factory".into(),
                )
            })?
            .fn_idx;
        let aint_from_i64_fn = registry.aint_from_i64_fn_idx.ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.read_bytes emit requires __aint_from_i64 for List<Int> result".into(),
            )
        })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_bytes emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let helpers = super::wasip2_tcp::TcpReadBytesHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            blocking_read_fn,
            result_ok_fn,
            result_err_fn,
            aint_from_i64_fn,
            tcp_pool_global,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.read_bytes emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_read_bytes(tr, &helpers));
    }
    if let Some(tr) = &tcp.read_some {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.read_some gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.read_some emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_read_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead)
            .expect("tcp.read_some gate requires blocking-read slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.read_some gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.read_some gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.read_some gate requires drop-tcp-socket slot");
        let result_ok_fn = factory_exports
            .result_bytes_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_some emit requires Result<Bytes,String> Ok factory".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_bytes_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.read_some emit requires Result<Bytes,String> Err factory".into(),
                )
            })?
            .fn_idx;
        let aint_from_i64_fn = registry.aint_from_i64_fn_idx.ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.read_some emit requires __aint_from_i64 for List<Int> result".into(),
            )
        })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation("tcp.read_some emit requires tcp_pool global".into())
            })?;
        let helpers = super::wasip2_tcp::TcpReadSomeHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            blocking_read_fn,
            result_ok_fn,
            result_err_fn,
            aint_from_i64_fn,
            tcp_pool_global,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.read_some emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_read_some(tr, &helpers));
    }
    if let Some(tr) = &tcp.read_now {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.read_now gated on tcp_parse_id allocation");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.read_now emit requires cabi_realloc fn idx".into())
        })?;
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.read_now emit requires {name} fn idx"))
            })
        };
        let factory = |slot: Option<FactorySlot>, name: &'static str| -> Result<u32, WasmGcError> {
            slot.map(|slot| slot.fn_idx).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.read_now emit requires the {name} factory"))
            })
        };
        let aint_from_i64_fn = registry.aint_from_i64_fn_idx.ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.read_now emit requires __aint_from_i64 for List<Int> result".into(),
            )
        })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation("tcp.read_now emit requires tcp_pool global".into())
            })?;
        let helpers = super::wasip2_tcp::TcpReadNowHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            read_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::InputStreamRead,
                "InputStreamRead",
            )?,
            result_bytes_ok_fn: factory(
                factory_exports.result_bytes_string_ok,
                "Result<Bytes,String> Ok",
            )?,
            result_some_fn: factory(
                factory_exports.result_option_bytes_string_some,
                "Result<Option<Bytes>,String> Some",
            )?,
            result_none_fn: factory(
                factory_exports.result_option_bytes_string_none,
                "Result<Option<Bytes>,String> None",
            )?,
            result_err_fn: factory(
                factory_exports.result_option_bytes_string_err,
                "Result<Option<Bytes>,String> Err",
            )?,
            aint_from_i64_fn,
            tcp_pool_global,
            drop_input_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
                "IoStreamsResourceDropInputStream",
            )?,
            drop_output_stream_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
                "IoStreamsResourceDropOutputStream",
            )?,
            drop_tcp_socket_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
                "SocketsTcpResourceDropTcpSocket",
            )?,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.read_now emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_read_now(tr, &helpers));
    }
    // The one wait of a turn reuses every index the socket poll needs, over
    // its own `Map<Int, Wait.Item>` (jasisz/aver#1329).
    for tp in [tcp.poll.as_ref(), tcp.wait.as_ref()].into_iter().flatten() {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.poll gated on tcp_parse_id allocation");
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.poll emit requires {name} fn idx"))
            })
        };
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.poll emit requires cabi_realloc fn idx".into())
        })?;
        let aint_cmp_fn = builtin_registry
            .lookup_wasm_fn_idx(super::builtins::BuiltinName::AintCmp)
            .ok_or_else(|| {
                WasmGcError::Validation("tcp.poll emit requires __aint_cmp fn idx".into())
            })?;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|globals| globals.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation("tcp.poll emit requires tcp_pool global".into())
            })?;
        let helpers = super::wasip2_tcp::TcpPollHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            input_subscribe_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::InputStreamSubscribe,
                "InputStreamSubscribe",
            )?,
            output_subscribe_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::OutputStreamSubscribe,
                "OutputStreamSubscribe",
            )?,
            timeout_subscribe_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::ClocksMonotonicSubscribeDuration,
                "ClocksMonotonicSubscribeDuration",
            )?,
            poll_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoPollPoll,
                "IoPollPoll",
            )?,
            drop_pollable_fn: lookup(
                super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
                "IoPollResourceDropPollable",
            )?,
            aint_cmp_fn,
            tcp_pool_global,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|globals| globals.bump_alloc_ptr)
                .expect("tcp.poll emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_poll(tp, &helpers));
    }
    if let Some(tc) = &tcp.close {
        let (_, parse_id_fn) = tcp
            .parse_id
            .expect("tcp.close gated on tcp_parse_id allocation");
        let shutdown_fn = wasip2_imports
            .lookup_wasm_fn_idx(super::wasip2_imports::Wasip2ImportSlot::SocketsTcpShutdown)
            .expect("tcp.close gate requires shutdown slot");
        let drop_input_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            )
            .expect("tcp.close gate requires drop-input-stream slot");
        let drop_output_stream_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            )
            .expect("tcp.close gate requires drop-output-stream slot");
        let drop_tcp_socket_fn = wasip2_imports
            .lookup_wasm_fn_idx(
                super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            )
            .expect("tcp.close gate requires drop-tcp-socket slot");
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.close emit requires cabi_realloc fn idx".into())
        })?;
        let result_ok_fn = factory_exports
            .result_unit_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.close emit requires __rt_result_unit_string_ok factory slot".into(),
                )
            })?
            .fn_idx;
        let result_err_fn = factory_exports
            .result_unit_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.close emit requires __rt_result_unit_string_err factory slot \
                     (Phase 4.7+ cross-backend alignment surfaces stale-conn as Err)"
                        .into(),
                )
            })?
            .fn_idx;
        let tcp_pool_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.tcp_pool)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.close emit requires tcp_pool global (Phase 4.1b gate)".into(),
                )
            })?;
        let helpers = super::wasip2_tcp::TcpCloseHelperFns {
            parse_id_fn,
            cabi_realloc_fn,
            shutdown_fn,
            drop_input_stream_fn,
            drop_output_stream_fn,
            drop_tcp_socket_fn,
            result_ok_fn,
            result_err_fn,
            tcp_pool_global,
            bump_alloc_ptr_global: wasip2_globals
                .as_ref()
                .map(|g| g.bump_alloc_ptr)
                .expect("tcp.close emit requires bump_alloc_ptr global"),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_close(tc, &helpers));
    }
    if let Some(ts) = &tcp.send {
        // Phase 4.7+ pass 4 — send no longer goes through
        // `__rt_tcp_connect`. The dialing pipeline lives inline in
        // `emit_tcp_send`, so we re-lookup every wasi-sockets
        // import the body uses directly.
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.send emit requires {name} fn idx"))
            })
        };
        let instance_network_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsInstanceNetworkInstanceNetwork,
            "SocketsInstanceNetworkInstanceNetwork",
        )?;
        let resolve_addresses_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddresses,
            "SocketsIpNameLookupResolveAddresses",
        )?;
        let drop_resolve_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResourceDropResolveAddressStream,
            "SocketsIpNameLookupResourceDropResolveAddressStream",
        )?;
        let stream_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddressStreamSubscribe,
            "SocketsIpNameLookupResolveAddressStreamSubscribe",
        )?;
        let poll_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollPoll,
            "IoPollPoll",
        )?;
        let drop_pollable_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
            "IoPollResourceDropPollable",
        )?;
        let resolve_next_address_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveNextAddress,
            "SocketsIpNameLookupResolveNextAddress",
        )?;
        let create_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpCreateSocketCreateTcpSocket,
            "SocketsTcpCreateSocketCreateTcpSocket",
        )?;
        let start_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpStartConnect,
            "SocketsTcpStartConnect",
        )?;
        let socket_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpSubscribe,
            "SocketsTcpSubscribe",
        )?;
        let finish_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpFinishConnect,
            "SocketsTcpFinishConnect",
        )?;
        let drop_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            "SocketsTcpResourceDropTcpSocket",
        )?;
        let drop_input_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            "IoStreamsResourceDropInputStream",
        )?;
        let drop_output_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            "IoStreamsResourceDropOutputStream",
        )?;
        let str_to_lm_fn = bridge.as_ref().map(|b| b.to_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.send emit requires bridge (__rt_string_to_lm fn idx)".into(),
            )
        })?;
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.send emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_write_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            "OutputStreamBlockingWriteAndFlush",
        )?;
        let blocking_read_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead,
            "InputStreamBlockingRead",
        )?;
        let shutdown_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpShutdown,
            "SocketsTcpShutdown",
        )?;
        let network_handle_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.network_handle)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.send emit requires network_handle global (Phase 4.1b wireup gate)".into(),
                )
            })?;
        let bump_alloc_ptr_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("tcp.send emit requires bump_alloc_ptr global");
        let result_string_string_err_fn = factory_exports
            .result_string_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.send emit requires __rt_result_string_string_err factory slot".into(),
                )
            })?
            .fn_idx;
        let helpers = super::wasip2_tcp::TcpSendHelperFns {
            instance_network_fn,
            network_handle_global,
            resolve_addresses_fn,
            resolve_next_address_fn,
            drop_resolve_stream_fn,
            stream_subscribe_fn,
            poll_fn,
            drop_pollable_fn,
            create_tcp_socket_fn,
            start_connect_fn,
            finish_connect_fn,
            socket_subscribe_fn,
            drop_tcp_socket_fn,
            drop_input_stream_fn,
            drop_output_stream_fn,
            str_to_lm_fn,
            cabi_realloc_fn,
            blocking_write_fn,
            blocking_read_fn,
            shutdown_fn,
            bump_alloc_ptr_global,
            result_string_string_err_fn,
        };
        codes.function(&super::wasip2_tcp::emit_tcp_send(ts, &helpers));
    }
    if let Some(ts) = &tcp.send_bytes {
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.sendBytes emit requires {name} fn idx"))
            })
        };
        let instance_network_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsInstanceNetworkInstanceNetwork,
            "SocketsInstanceNetworkInstanceNetwork",
        )?;
        let resolve_addresses_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddresses,
            "SocketsIpNameLookupResolveAddresses",
        )?;
        let drop_resolve_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResourceDropResolveAddressStream,
            "SocketsIpNameLookupResourceDropResolveAddressStream",
        )?;
        let stream_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddressStreamSubscribe,
            "SocketsIpNameLookupResolveAddressStreamSubscribe",
        )?;
        let poll_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollPoll,
            "IoPollPoll",
        )?;
        let drop_pollable_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
            "IoPollResourceDropPollable",
        )?;
        let resolve_next_address_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveNextAddress,
            "SocketsIpNameLookupResolveNextAddress",
        )?;
        let create_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpCreateSocketCreateTcpSocket,
            "SocketsTcpCreateSocketCreateTcpSocket",
        )?;
        let start_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpStartConnect,
            "SocketsTcpStartConnect",
        )?;
        let socket_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpSubscribe,
            "SocketsTcpSubscribe",
        )?;
        let finish_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpFinishConnect,
            "SocketsTcpFinishConnect",
        )?;
        let drop_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            "SocketsTcpResourceDropTcpSocket",
        )?;
        let drop_input_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            "IoStreamsResourceDropInputStream",
        )?;
        let drop_output_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            "IoStreamsResourceDropOutputStream",
        )?;
        let str_to_lm_fn = bridge.as_ref().map(|b| b.to_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.sendBytes emit requires bridge (__rt_string_to_lm fn idx)".into(),
            )
        })?;
        let string_from_lm_fn = bridge.as_ref().map(|b| b.from_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.sendBytes emit requires bridge (__rt_string_from_lm fn idx)".into(),
            )
        })?;
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.sendBytes emit requires cabi_realloc fn idx".into())
        })?;
        let blocking_write_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::OutputStreamBlockingWriteAndFlush,
            "OutputStreamBlockingWriteAndFlush",
        )?;
        let blocking_read_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::InputStreamBlockingRead,
            "InputStreamBlockingRead",
        )?;
        let shutdown_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpShutdown,
            "SocketsTcpShutdown",
        )?;
        let network_handle_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.network_handle)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.sendBytes emit requires network_handle global (Phase 4.1b wireup gate)"
                        .into(),
                )
            })?;
        let bump_alloc_ptr_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("tcp.sendBytes emit requires bump_alloc_ptr global");
        let aint_from_i64_fn = if ts.aint_struct_type_idx.is_some() {
            Some(registry.aint_from_i64_fn_idx.ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.sendBytes emit requires __aint_from_i64 for List<Int> result".into(),
                )
            })?)
        } else {
            None
        };
        let aint_to_string_fn = if ts.aint_struct_type_idx.is_some() {
            Some(
                builtin_registry
                    .lookup_wasm_fn_idx(BuiltinName::StringFromInt)
                    .ok_or_else(|| {
                        WasmGcError::Validation(
                            "tcp.sendBytes emit requires String.fromInt for byte range errors"
                                .into(),
                        )
                    })?,
            )
        } else {
            None
        };
        let helpers = super::wasip2_tcp::TcpSendBytesHelperFns {
            instance_network_fn,
            network_handle_global,
            resolve_addresses_fn,
            resolve_next_address_fn,
            drop_resolve_stream_fn,
            stream_subscribe_fn,
            poll_fn,
            drop_pollable_fn,
            create_tcp_socket_fn,
            start_connect_fn,
            finish_connect_fn,
            socket_subscribe_fn,
            drop_tcp_socket_fn,
            drop_input_stream_fn,
            drop_output_stream_fn,
            str_to_lm_fn,
            cabi_realloc_fn,
            blocking_write_fn,
            blocking_read_fn,
            shutdown_fn,
            bump_alloc_ptr_global,
            string_from_lm_fn,
            aint_from_i64_fn,
            aint_to_string_fn,
            bytes_pack_fn: packed_sequence_helpers.ops_for("Bytes").map(|ops| ops.pack),
            bytes_unpack_fn: packed_sequence_helpers
                .ops_for("Bytes")
                .map(|ops| ops.unpack),
        };
        codes.function(&super::wasip2_tcp::emit_tcp_send_bytes(ts, &helpers));
    }
    if let Some(tp) = &tcp.ping {
        // Phase 4.7+ pass 5 fix #21 — ping is ephemeral (inline DNS
        // + socket + connect, no pool). Same dial pipeline as
        // `Tcp.send`, with a Result.Ok(()) tail instead of write +
        // read. Re-resolves every wasi-sockets import the body uses
        // directly, mirroring the send block above.
        let lookup = |slot: super::wasip2_imports::Wasip2ImportSlot,
                      name: &'static str|
         -> Result<u32, WasmGcError> {
            wasip2_imports.lookup_wasm_fn_idx(slot).ok_or_else(|| {
                WasmGcError::Validation(format!("tcp.ping emit requires {name} fn idx"))
            })
        };
        let instance_network_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsInstanceNetworkInstanceNetwork,
            "SocketsInstanceNetworkInstanceNetwork",
        )?;
        let resolve_addresses_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddresses,
            "SocketsIpNameLookupResolveAddresses",
        )?;
        let drop_resolve_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResourceDropResolveAddressStream,
            "SocketsIpNameLookupResourceDropResolveAddressStream",
        )?;
        let stream_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveAddressStreamSubscribe,
            "SocketsIpNameLookupResolveAddressStreamSubscribe",
        )?;
        let poll_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollPoll,
            "IoPollPoll",
        )?;
        let drop_pollable_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoPollResourceDropPollable,
            "IoPollResourceDropPollable",
        )?;
        let resolve_next_address_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsIpNameLookupResolveNextAddress,
            "SocketsIpNameLookupResolveNextAddress",
        )?;
        let create_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpCreateSocketCreateTcpSocket,
            "SocketsTcpCreateSocketCreateTcpSocket",
        )?;
        let start_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpStartConnect,
            "SocketsTcpStartConnect",
        )?;
        let socket_subscribe_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpSubscribe,
            "SocketsTcpSubscribe",
        )?;
        let finish_connect_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpFinishConnect,
            "SocketsTcpFinishConnect",
        )?;
        let drop_tcp_socket_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::SocketsTcpResourceDropTcpSocket,
            "SocketsTcpResourceDropTcpSocket",
        )?;
        let drop_input_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropInputStream,
            "IoStreamsResourceDropInputStream",
        )?;
        let drop_output_stream_fn = lookup(
            super::wasip2_imports::Wasip2ImportSlot::IoStreamsResourceDropOutputStream,
            "IoStreamsResourceDropOutputStream",
        )?;
        let str_to_lm_fn = bridge.as_ref().map(|b| b.to_lm_fn).ok_or_else(|| {
            WasmGcError::Validation(
                "tcp.ping emit requires bridge (__rt_string_to_lm fn idx)".into(),
            )
        })?;
        let cabi_realloc_fn = cabi_realloc.as_ref().map(|c| c.fn_idx).ok_or_else(|| {
            WasmGcError::Validation("tcp.ping emit requires cabi_realloc fn idx".into())
        })?;
        let network_handle_global = wasip2_globals
            .as_ref()
            .and_then(|g| g.network_handle)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.ping emit requires network_handle global (Phase 4.1b wireup gate)".into(),
                )
            })?;
        let bump_alloc_ptr_global = wasip2_globals
            .as_ref()
            .map(|g| g.bump_alloc_ptr)
            .expect("tcp.ping emit requires bump_alloc_ptr global");
        let result_unit_string_ok_fn = factory_exports
            .result_unit_string_ok
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.ping emit requires __rt_result_unit_string_ok factory slot".into(),
                )
            })?
            .fn_idx;
        let result_unit_string_err_fn = factory_exports
            .result_unit_string_err
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "tcp.ping emit requires __rt_result_unit_string_err factory slot".into(),
                )
            })?
            .fn_idx;
        let helpers = super::wasip2_tcp::TcpPingHelperFns {
            instance_network_fn,
            network_handle_global,
            resolve_addresses_fn,
            resolve_next_address_fn,
            drop_resolve_stream_fn,
            stream_subscribe_fn,
            poll_fn,
            drop_pollable_fn,
            create_tcp_socket_fn,
            start_connect_fn,
            finish_connect_fn,
            socket_subscribe_fn,
            drop_tcp_socket_fn,
            drop_input_stream_fn,
            drop_output_stream_fn,
            str_to_lm_fn,
            cabi_realloc_fn,
            bump_alloc_ptr_global,
            result_unit_string_ok_fn,
            result_unit_string_err_fn,
        };
        codes.function(&super::wasip2_tcp::emit_tcp_ping(tp, &helpers));
    }
    if let Some(e) = &env_get_lookup {
        codes.function(&emit_env_get_lookup(
            e.string_type_idx,
            e.option_string_type_idx,
        ));
    }
    if let Some(fmt) = &format_iso8601 {
        codes.function(&emit_format_iso8601(fmt.string_type_idx));
    }

    factory_exports.emit_bodies(
        &mut codes,
        &registry,
        map_helpers
            .kv_helpers("Map<String,List<String>>")
            .map(|helpers| helpers.empty),
    )?;
    capability_abi.emit_bodies(&mut codes);
    work_abi.emit_bodies(&mut codes, &registry, fn_map.jobs.as_ref(), &work_imports)?;

    // `__caller_fn_count` + `__caller_fn_name` bodies. Emitted after
    // every helper so their fn idxs land last in the code section,
    // matching the function section allocation order. The collector
    // is fully populated at this point — every user-fn body ran
    // through the pre-pass and the real-emit pass.
    if let Some((_count_fn_idx, _name_fn_idx)) = caller_fn_table_fns {
        let names = caller_fn_collector.borrow();
        let string_idx = registry
            .string_array_type_idx
            .expect("caller_fn name table requires the $string slot");
        // Caller-fn name segments occupy the data section slot range
        // [string_literals.len()..string_literals.len()+names.len()];
        // `array.new_data` in `__caller_fn_name(i)` reads from those
        // idxs.
        let segment_base = registry.string_literals.len() as u32;

        // __caller_fn_count: pure constant.
        let mut count_fn = Function::new([]);
        count_fn.instruction(&Instruction::I32Const(names.names.len() as i32));
        count_fn.instruction(&Instruction::End);
        codes.function(&count_fn);

        // __caller_fn_name(idx) -> ref null $string. Switch on idx
        // via `br_table`; each arm materialises the matching String
        // ref via `array.new_data`. A trailing default arm returns
        // ref.null for out-of-range idxs (host shouldn't pass them,
        // but the wasm validator wants a fallthrough).
        let string_ref_ty = ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
        });
        let mut name_fn = Function::new([]);
        let block_ty = wasm_encoder::BlockType::Result(string_ref_ty);
        name_fn.instruction(&Instruction::Block(block_ty));
        for (i, fn_name) in names.names.iter().enumerate() {
            let bytes = fn_name.as_bytes();
            // Inner block: if idx == i, this arm emits the ref and
            // breaks out of the outer block. Otherwise falls through
            // to the next arm.
            name_fn.instruction(&Instruction::Block(wasm_encoder::BlockType::Empty));
            // if local 0 != i { br 0 } — skip to next arm.
            name_fn.instruction(&Instruction::LocalGet(0));
            name_fn.instruction(&Instruction::I32Const(i as i32));
            name_fn.instruction(&Instruction::I32Ne);
            name_fn.instruction(&Instruction::BrIf(0));
            // Match: emit ref + break to outer.
            name_fn.instruction(&Instruction::I32Const(0));
            name_fn.instruction(&Instruction::I32Const(bytes.len() as i32));
            name_fn.instruction(&Instruction::ArrayNewData {
                array_type_index: string_idx,
                array_data_index: segment_base + i as u32,
            });
            name_fn.instruction(&Instruction::Br(1));
            name_fn.instruction(&Instruction::End);
        }
        // Default arm — out-of-range idx returns ref.null.
        name_fn.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
            string_idx,
        )));
        name_fn.instruction(&Instruction::End);
        name_fn.instruction(&Instruction::End);
        codes.function(&name_fn);
    }
    for func in &twin_codes {
        codes.function(func);
    }
    for name in builtin_registry.last() {
        codes.function(&name.emit_helper_body(&registry, case_wiring.as_ref())?);
    }

    module.section(&codes);

    // ── Data section ───────────────────────────────────────────────
    // Passive segments holding String literal byte sequences. Emitted
    // last; `array.new_data $string $segment_idx` reads from these.
    // Order: pre-walked program literals first, caller_fn names
    // second, the Unicode case table (when the program calls
    // `String.toLower` / `String.toUpper`) last.
    // `__caller_fn_name`'s body uses
    // `segment_base = registry.string_literals.len()` so its arms
    // hit the right slots regardless of how many literals the
    // program has.
    if total_segment_count > 0 {
        let mut data = DataSection::new();
        for bytes in &registry.string_literals {
            data.passive(bytes.iter().copied());
        }
        let names = caller_fn_collector.borrow();
        for fn_name in &names.names {
            data.passive(fn_name.as_bytes().iter().copied());
        }
        if let Some(blob) = &case_blob {
            data.passive(blob.bytes.iter().copied());
        }
        module.section(&data);
    }

    // ── Name section ───────────────────────────────────────────────
    // Custom section: no bearing on validation, indices or semantics.
    // It names the map insert helpers, the only bodies that can trap,
    // so a stop inside one prints `Map.set Map<K,V> (table grows; a
    // stop here is a resize bug)` in the engine backtrace instead of
    // `<wasm function N>`. Emitted only when the program instantiates
    // a map, so a map-free module's bytes are unchanged.
    let map_helper_names = map_helpers.capacity_helper_names();
    if !map_helper_names.is_empty() {
        let mut names = wasm_encoder::NameSection::new();
        let mut fn_names = wasm_encoder::NameMap::new();
        for (idx, name) in &map_helper_names {
            fn_names.append(*idx, name);
        }
        names.functions(&fn_names);
        module.section(&names);
    }

    // The descriptor is what an external host reads to move values in and out
    // of this module: the job kinds it may submit, and the types its wait set
    // is built from. A program that waits without running any job of its own
    // still needs the second half — the host cannot decode a wait set without
    // it — so the descriptor is emitted whenever either door exists, and a
    // program with no job kinds simply lists none.
    let waits = matches!(target, super::TargetMode::AverBridge)
        && effect_registry.iter().any(|e| e == EffectName::WaitPoll);
    if work_imports.count() > 0 || waits {
        module.section(&wasm_encoder::CustomSection {
            name: std::borrow::Cow::Borrowed("aver:work/v1"),
            data: std::borrow::Cow::Owned(super::work_manifest::render(job_kinds, &registry)?),
        });
    }
    let bytes = module.finish();
    if let Err(e) = validate(&bytes) {
        // Keep the invalid bytes for `wasm-tools print`, and name the
        // function whose body holds the failing offset: code entry `k` is
        // function `import_count + k`, `_start` first, then the user fns.
        let path = std::env::temp_dir().join("aver_wasm_gc_invalid.wasm");
        let _ = std::fs::write(&path, &bytes);
        let at = match code_entry_at(&bytes, e.offset()) {
            Some(0) => " in `_start`".to_string(),
            Some(k) => match resolved_fn_defs.get(k as usize - 1) {
                Some(fd) => format!(" in fn `{}` (function {})", fd.name, import_count + k),
                None => format!(" in helper function {}", import_count + k),
            },
            None => String::new(),
        };
        return Err(WasmGcError::Validation(format!(
            "{e}{at}; module written to {}",
            path.display()
        )));
    }
    // Every defined function the module's roots cannot reach goes: helper
    // families are registered per instantiated type and their indices fixed
    // as they are written, so only the finished module knows which of them a
    // program calls (`dead_functions.rs`). The canonical module, the one a
    // certificate binds, is the shrunk one.
    //
    // One root no section names: the certificate wall finds the bignum
    // sub-routines through the `Int` add helper's calls (`aver-cert`
    // `module_facts::derive_roles`), and a module exporting the box helper
    // must carry it to have a host-role table at all.
    //
    // A wasip2 core exports only its world's entry points, never the entry
    // module's `exposes`; the functions listed there are kept all the same,
    // as roots without an export, so `exposes` keeps a function in the
    // artifact (and so in its certificate) on both targets.
    let mut kept: Vec<u32> = builtin_registry
        .lookup_wasm_fn_idx(BuiltinName::AintAdd)
        .into_iter()
        .collect();
    if matches!(target, super::TargetMode::Wasip2) {
        let exposed: std::collections::HashSet<&str> = crate::visibility::module_decl(items)
            .map(|module| module.exposes.iter().map(String::as_str).collect())
            .unwrap_or_default();
        kept.extend(
            fn_defs
                .iter()
                .enumerate()
                .take(user_fn_count)
                .filter(|(_, fd)| exposed.contains(fd.name.as_str()))
                .map(|(i, _)| import_count + 1 + i as u32),
        );
    }
    let (bytes, renumbering) = super::dead_functions::drop_dead_functions(bytes, &kept)?;
    if renumbering.dropped() > 0
        && let Err(e) = validate(&bytes)
    {
        return Err(WasmGcError::Validation(format!(
            "{e} after dropping {} dead functions",
            renumbering.dropped()
        )));
    }
    // Second return value: how many fns the MIR body emitter actually
    // rendered (the real `emit_fn_body_via_mir` Some/None decision fixed
    // in the pre-pass, NOT the structural `coverage_report` predicate).
    // The byte-differential test asserts this is non-zero so its
    // byte-identity check can't pass vacuously with the MIR path dead.
    let mir_emitted = mir_dispatch.iter().filter(|&&used| used).count();
    // Surface the count to the multi-module games byte-differential,
    // which drives `aver compile` as a subprocess and can't read the
    // return value — `AVER_WASMGC_MIR_COUNT=1` prints it so the test can
    // assert MIR actually fired on the (flattened) game.
    if std::env::var_os("AVER_WASMGC_MIR_COUNT").is_some() {
        eprintln!("AVER_WASMGC_MIR_EMITTED={mir_emitted}");
    }
    // The certificate plans, for a `--certify` build: every emitted user fn's
    // MIR printed 1:1 against the registry and function indices of THIS
    // compile. Read-only: printing never changes a byte.
    if !certify {
        return Ok(((bytes, mir_emitted, Default::default()), kept_names));
    }
    // A plan is printed for every user fn the module still contains, against
    // the emission-time indices, and then moved onto the shrunk module's.
    let planned: Vec<_> = resolved_fn_defs
        .iter()
        .enumerate()
        .filter(|(i, _)| renumbering.get(import_count + 1 + *i as u32).is_some())
        .map(|(i, rfd)| {
            (
                import_count + 1 + i as u32,
                mir_fn_for[i],
                rfd,
                if trees_for[i] {
                    plain_locals_for[i].as_deref()
                } else {
                    extra_locals_for[i].as_deref()
                },
                word_locals_for[i].as_slice(),
            )
        })
        .collect();
    let mut cert_plans = crate::codegen::cert::print_module(
        &planned,
        &cert_layout,
        registry.aint_eq_fn_idx.filter(|_| registry.bignum),
    );
    super::dead_functions::renumber_plans(&mut cert_plans, &renumbering);
    cert_plans.absent = resolved_fn_defs
        .iter()
        .enumerate()
        .filter(|(i, _)| renumbering.get(import_count + 1 + *i as u32).is_none())
        .map(|(_, rfd)| rfd.name.clone())
        .collect();
    Ok(((bytes, mir_emitted, cert_plans), kept_names))
}

/// Whether a `--certify` build keeps `mir_fn` in its ordinary lowering, with
/// no `Int` tree computed on `i64` (`body/from_mir/int_tree.rs`) and no twin
/// called (`super::twins`); `extra` are its locals emitted so. A fn the
/// certificate plan printer admits is kept, so a certificate reads the bytes
/// it reads: the checker lowers the printed plan the ordinary way and compares
/// it with the code (the rule `ir::cert_shape` keeps for the fabricating
/// passes). A plain build asks the printer nothing. `Some` holds the call
/// targets so the caller can release a function that calls an unkept one.
fn kept_by_printer(
    certify: bool,
    mir_fn: &crate::ir::mir::MirFn,
    rfd: &crate::ir::hir::ResolvedFnDef,
    extra: &[ValType],
    layout: &super::cert_layout::CertLayout<'_>,
    types: &mut crate::codegen::cert::TypeTableBuilder,
) -> Option<Vec<u32>> {
    if !certify {
        return None;
    }
    // A negation is read as the difference `0 - a` its word tree computes.
    let mir_fn = &crate::ir::mir::int_word::negations_as_differences(mir_fn);
    let plan = crate::codegen::cert::print_fn(mir_fn, rfd, extra, &[], layout, types).ok()?;
    let mut calls = Vec::new();
    crate::codegen::cert::call_targets(&plan.body, &mut calls);
    Some(calls)
}

/// The body of a fn that has a twin (`super::twins`): call the twin with the
/// same params, each `Int` it takes unpacked as a meaningless `i64` and its
/// packed value as the ref (the twin's entry reads it), and pack the result
/// as the fn always returned it. Small: V8 sizes its inlining budget by the
/// share of small fns in a module.
fn emit_twin_wrapper(
    params: &[(String, String)],
    twin: &super::twins::TwinEntry,
    registry: &TypeRegistry,
    fn_map: &FnMap,
) -> Result<Function, WasmGcError> {
    let values: Vec<usize> = (0..params.len())
        .filter(|k| params[*k].1.trim() != "Unit")
        .collect();
    let n = values.len() as u32;
    let aint = super::types::struct_ref(registry.aint_struct_idx.unwrap_or_default());
    let mut f = Function::new([(1, ValType::I64), (1, aint)]);
    let unpacked = |k: usize| twin.unpacked.get(k).copied().unwrap_or(false);
    for (p, k) in values.iter().enumerate() {
        if twin.records.get(*k).is_none_or(Option::is_none) {
            f.instruction(&if unpacked(*k) {
                Instruction::I64Const(0)
            } else {
                Instruction::LocalGet(p as u32)
            });
        }
    }
    for (p, k) in values.iter().enumerate() {
        if unpacked(*k) {
            f.instruction(&Instruction::LocalGet(p as u32));
        }
    }
    for (p, k) in values.iter().enumerate() {
        if let Some(record) = twin.records.get(*k).and_then(Option::as_ref) {
            for j in 0..record.fields.len() {
                f.instruction(&Instruction::LocalGet(p as u32));
                f.instruction(&Instruction::StructGet {
                    struct_type_index: record.struct_idx,
                    field_index: j as u32,
                });
            }
        }
    }
    f.instruction(&Instruction::Call(twin.wasm_idx));
    match &twin.kind {
        super::twins::TwinKind::Int => {
            let from_i64 = fn_map
                .builtins
                .get("__aint_from_i64")
                .copied()
                .ok_or_else(|| {
                    WasmGcError::Validation("an Int twin needs __aint_from_i64".into())
                })?;
            f.instruction(&Instruction::LocalSet(n + 1));
            f.instruction(&Instruction::LocalSet(n));
            f.instruction(&Instruction::LocalGet(n + 1));
            f.instruction(&Instruction::RefIsNull);
            f.instruction(&Instruction::If(wasm_encoder::BlockType::Result(aint)));
            f.instruction(&Instruction::LocalGet(n));
            f.instruction(&Instruction::Call(from_i64));
            f.instruction(&Instruction::Else);
            f.instruction(&Instruction::LocalGet(n + 1));
            f.instruction(&Instruction::End);
        }
        super::twins::TwinKind::Fields { struct_idx, .. } => {
            f.instruction(&Instruction::StructNew(*struct_idx));
        }
        super::twins::TwinKind::Plain => {}
    }
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Remap a body emitted with the source function's parameter slots into its
/// twin's convention. Record refs disappear; unpacked Int refs and record
/// fields follow the remaining params. The prologue reads these into the
/// body's field/word locals, and every local instruction is remapped once,
/// as are the `carried` locals of its self tail loop.
#[allow(clippy::too_many_arguments)]
fn with_twin_params(
    body: &Function,
    locals: &[ValType],
    params: &[(String, String)],
    entry: &[(usize, u32, u32)],
    record_entry: &[u32],
    records: &[Option<super::twins::RecordFields>],
    registry: &TypeRegistry,
    carried: &mut [u32],
) -> Result<Function, WasmGcError> {
    let source_param = |k: usize| {
        params[..k]
            .iter()
            .filter(|(_, t)| t.trim() != "Unit")
            .count() as u32
    };
    let first = source_param(params.len());
    let mut kept = Vec::new();
    for (k, (_, ty)) in params.iter().enumerate() {
        if ty.trim() != "Unit" && records.get(k).is_none_or(Option::is_none) {
            kept.push(source_param(k));
        }
    }
    let param_count = kept.len() as u32;
    let refs = entry.len() as u32;
    let extra = refs + record_entry.len() as u32;
    let moved = |i: u32| -> Result<u32, WasmGcError> {
        if i >= first {
            Ok(param_count + extra + i - first)
        } else {
            kept.iter()
                .position(|p| *p == i)
                .map(|p| p as u32)
                .ok_or_else(|| {
                    WasmGcError::Validation(
                        "unpacked record read through its removed parameter slot".into(),
                    )
                })
        }
    };
    for local in carried.iter_mut() {
        *local = moved(*local)?;
    }
    let aint = registry.aint_struct_idx.unwrap_or_default();
    let mut f = Function::new(locals.iter().map(|v| (1, *v)));
    for (j, (k, packed, big)) in entry.iter().enumerate() {
        let (from, word) = (
            Instruction::LocalGet(param_count + j as u32),
            moved(source_param(*k))?,
        );
        super::body::twin_read_packed(&mut f, from, word, moved(*packed)?, moved(*big)?, aint);
    }
    for (j, local) in record_entry.iter().enumerate() {
        f.instruction(&Instruction::LocalGet(param_count + refs + j as u32));
        f.instruction(&Instruction::LocalSet(moved(*local)?));
    }
    let raw = body.clone().into_raw_body();
    let invalid = |e: &dyn std::fmt::Display| WasmGcError::Validation(format!("twin body: {e}"));
    let reader = wasmparser::FunctionBody::new(wasmparser::BinaryReader::new(&raw, 0));
    let mut ops = reader.get_operators_reader().map_err(|e| invalid(&e))?;
    let mut re = wasm_encoder::reencode::RoundtripReencoder;
    while !ops.eof() {
        let op = ops.read().map_err(|e| invalid(&e))?;
        let i = match op {
            wasmparser::Operator::LocalGet { local_index } => {
                Instruction::LocalGet(moved(local_index)?)
            }
            wasmparser::Operator::LocalSet { local_index } => {
                Instruction::LocalSet(moved(local_index)?)
            }
            wasmparser::Operator::LocalTee { local_index } => {
                Instruction::LocalTee(moved(local_index)?)
            }
            op => wasm_encoder::reencode::Reencode::instruction(&mut re, op)
                .map_err(|e| invalid(&e))?,
        };
        f.instruction(&i);
    }
    Ok(f)
}

fn emit_user_types(
    types: &mut TypeSection,
    items: &[TopLevel],
    registry: &TypeRegistry,
) -> Result<(), WasmGcError> {
    // ALL user types — records, variants, string array, vectors,
    // results, lists, options, maps, builtin records — go into a
    // single explicit rec group. Inside a rec group wasm-gc allows
    // forward references between members, which lifts the strict
    // bottom-up ordering constraint that otherwise made
    // `Vector<List<Int>>` / `List<Map<K, V>>` / any cross-collection
    // nesting impossible to express. Type indices follow registry
    // insertion order exactly the way they did before the rec group;
    // the difference is that members can refer to peers at higher
    // indices without crossing a group boundary.
    use wasm_encoder::{ArrayType, CompositeInnerType, CompositeType, StructType, SubType};
    // Each entry pairs a registry-recorded type idx with the subtype
    // shape. Sorting by idx at the end guarantees the rec-group emit
    // position matches what `vector_type_idx` / `list_type_idx` /
    // `option_type_idx` / `map_slots` / `record_type_idx` recorded —
    // critical because eager registrations (`Option<Vector<T>>`,
    // `List<K>` for Map keys, etc.) interleave categories so the
    // per-collection iteration order no longer matches insertion
    // order.
    let mut entries: Vec<(u32, SubType)> = Vec::new();
    let mk_sub_struct = |fields: Vec<wasm_encoder::FieldType>,
                         is_final: bool,
                         supertype_idx: Option<u32>| SubType {
        is_final,
        supertype_idx,
        composite_type: CompositeType {
            inner: CompositeInnerType::Struct(StructType {
                fields: fields.into_boxed_slice(),
            }),
            shared: false,
            descriptor: None,
            describes: None,
        },
    };
    let mk_struct = |fields: Vec<wasm_encoder::FieldType>| SubType {
        is_final: true,
        supertype_idx: None,
        composite_type: CompositeType {
            inner: CompositeInnerType::Struct(StructType {
                fields: fields.into_boxed_slice(),
            }),
            shared: false,
            descriptor: None,
            describes: None,
        },
    };
    let mk_array = |elem: wasm_encoder::FieldType| SubType {
        is_final: true,
        supertype_idx: None,
        composite_type: CompositeType {
            inner: CompositeInnerType::Array(ArrayType(elem)),
            shared: false,
            descriptor: None,
            describes: None,
        },
    };
    // Records / variants — registered first in `TypeRegistry::build`,
    // idx assigned in source order. Look up the recorded idx for each.
    for item in items {
        match item {
            TopLevel::TypeDef(TypeDef::Product { name, fields, .. }) => {
                let st = record_struct_type(name, fields, registry)?;
                let idx = registry
                    .record_type_idx(name)
                    .ok_or(WasmGcError::Validation(format!(
                        "record `{name}` not registered"
                    )))?;
                entries.push((idx, mk_struct(st.fields.to_vec())));
            }
            TopLevel::TypeDef(TypeDef::Sum {
                name: parent,
                variants,
                ..
            }) => {
                let root_idx =
                    registry
                        .sum_root_type_idx(parent)
                        .ok_or(WasmGcError::Validation(format!(
                            "sum `{parent}` root not registered"
                        )))?;
                // Empty, non-final nominal carrier. It precedes all variants
                // by registry construction and shares this rec group with all
                // user types, so recursive payload graphs remain valid.
                entries.push((root_idx, mk_sub_struct(Vec::new(), false, None)));
                for v in variants {
                    let mut fields = Vec::new();
                    for ty in &v.fields {
                        // `Unit` has no stack value, and a variant field that
                        // is one keeps the same unobservable `i32` placeholder
                        // a record field of that type already keeps
                        // (`record_field_val_type`). The reply sum a program
                        // declares for an operation returning `Unit` carries
                        // `Now(Unit)`, so a program answering one of its own
                        // capabilities reaches this shape as soon as it
                        // declares such an operation.
                        let val_ty =
                            super::types::aver_to_wasm(ty, Some(registry))?.unwrap_or(ValType::I32);
                        fields.push(wasm_encoder::FieldType {
                            element_type: wasm_encoder::StorageType::Val(val_ty),
                            mutable: false,
                        });
                    }
                    // Look up by (parent, variant) so two sumtypes
                    // sharing a bare variant name (e.g. payment_ops's
                    // `Query.ProviderSummary` and `QueryOutput.
                    // ProviderSummary`) each emit their own struct
                    // type idx with their own field shape — instead of
                    // both nadpisując the same entry under the `bare`
                    // key.
                    let info =
                        registry
                            .variant_in(parent, &v.name)
                            .ok_or(WasmGcError::Validation(format!(
                                "variant `{parent}.{}` not registered",
                                v.name
                            )))?;
                    entries.push((info.type_idx, mk_sub_struct(fields, true, Some(root_idx))));
                }
            }
            _ => {}
        }
    }

    // String slot.
    if let Some(idx) = registry.string_array_type_idx {
        entries.push((
            idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::I8,
                mutable: true,
            }),
        ));
    }

    // Compiler-internal growable String builder. The byte array reuses the
    // mutable String storage type; its logical prefix is the accumulated text
    // and `array.len(data)` is the capacity. Finalization copies only `len`
    // bytes into the immutable-by-convention String result.
    if let Some(idx) = registry.string_buffer_type_idx {
        let string_idx = registry.string_array_type_idx.ok_or_else(|| {
            WasmGcError::Validation("String builder allocated without String storage".into())
        })?;
        entries.push((
            idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Concrete(string_idx),
                        },
                    )),
                    mutable: true,
                },
            ]),
        ));
    }

    // Compiler-internal byte sink. The mutable capacity array is the same
    // nominal packed-u8 `Bytes` carrier returned on success. A nullable
    // `$AverInt` preserves the exact first invalid arbitrary-precision value.
    if let Some(idx) = registry.byte_builder_type_idx {
        let bytes_idx = registry
            .byte_payload_packed_sequence()
            .map(|packed| packed.array_idx)
            .ok_or_else(|| {
                WasmGcError::Validation(
                    "byte builder allocated without proven packed-u8 `Bytes`".into(),
                )
            })?;
        let aint_idx = registry.aint_struct_idx.ok_or_else(|| {
            WasmGcError::Validation("byte builder allocated without arbitrary-precision Int".into())
        })?;
        entries.push((
            idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Concrete(bytes_idx),
                        },
                    )),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Concrete(aint_idx),
                        },
                    )),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                    mutable: true,
                },
            ]),
        ));
    }

    // Compiler-internal codepoint→byte boundary table. It is separate from
    // user `Vector<Int>`: offsets are machine `i32`s even when Aver `Int`
    // uses the arbitrary-precision carrier.
    if let Some(idx) = registry.string_index_array_type_idx {
        entries.push((
            idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                mutable: true,
            }),
        ));
    }

    // Proof-derived structural refinement carriers. `i8` / `i16` are wasm
    // packed storage; wider intervals use ordinary i32/i64 array elements.
    // Signedness affects loads in the generated bridge helpers, not the array
    // declaration itself.
    for name in &registry.packed_sequence_order {
        let packed = registry
            .packed_sequence(name)
            .expect("packed sequence order entry missing layout");
        use crate::codegen::proof_lower::PackedIntElement;
        let element_type = match packed.layout.element {
            PackedIntElement::U8 | PackedIntElement::I8 => wasm_encoder::StorageType::I8,
            PackedIntElement::U16 | PackedIntElement::I16 => wasm_encoder::StorageType::I16,
            PackedIntElement::U32 | PackedIntElement::I32 => {
                wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32)
            }
            PackedIntElement::I64 => wasm_encoder::StorageType::Val(wasm_encoder::ValType::I64),
        };
        entries.push((
            packed.array_idx,
            mk_array(wasm_encoder::FieldType {
                element_type,
                mutable: true,
            }),
        ));
        // A view: the array, the first element's place in it, and how many
        // elements follow.
        if packed.is_view() {
            let array_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
                nullable: true,
                heap_type: wasm_encoder::HeapType::Concrete(packed.array_idx),
            });
            entries.push((
                packed.type_idx,
                mk_struct(vec![
                    wasm_encoder::FieldType {
                        element_type: wasm_encoder::StorageType::Val(array_ref),
                        mutable: false,
                    },
                    wasm_encoder::FieldType {
                        element_type: wasm_encoder::StorageType::Val(ValType::I32),
                        mutable: false,
                    },
                    wasm_encoder::FieldType {
                        element_type: wasm_encoder::StorageType::Val(ValType::I32),
                        mutable: false,
                    },
                    // Null, or the `cell_idx` cell: how much of the array
                    // views sharing it use (see `emit_concat_view`).
                    wasm_encoder::FieldType {
                        element_type: wasm_encoder::StorageType::Val(ValType::Ref(
                            wasm_encoder::RefType {
                                nullable: true,
                                heap_type: wasm_encoder::HeapType::Abstract {
                                    shared: false,
                                    ty: wasm_encoder::AbstractHeapType::Struct,
                                },
                            },
                        )),
                        mutable: false,
                    },
                ]),
            ));
            entries.push((
                packed.cell_idx(),
                mk_struct(vec![wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                }]),
            ));
            // The octet groups' byte buffer (`octet_buffers`); an empty
            // struct where lists keep no length.
            let buffer = match super::octet_buffers::layout(registry, &packed) {
                Some(layout) => mk_sub_struct(layout.buffer_fields, true, Some(layout.list_idx)),
                None => mk_struct(Vec::new()),
            };
            entries.push((packed.octet_buffer_idx(), buffer));
        }
    }

    // Scratch storage for the pure SHA-256 helper. Both arrays carry i32:
    // message elements are octets in the low 8 bits, schedule elements are
    // modulo-2^32 words. They are private implementation details and exist
    // only when `Crypto.sha256` is reachable.
    for idx in [
        registry.crypto_byte_array_type_idx,
        registry.crypto_word_array_type_idx,
    ]
    .into_iter()
    .flatten()
    {
        entries.push((
            idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::I32),
                mutable: true,
            }),
        ));
    }

    // bignum slice 1 — `$AverInt` carrier + its `(array i64)` limb
    // magnitude. Emitted only when the registry allocated them (opt-in
    // flag + reachable Int arithmetic). The magnitude array slot sits
    // one below the struct slot so the struct's `$mag` field references
    // an already-defined idx (a single rec group makes forward refs
    // legal too, but this keeps the layout obvious).
    if let (Some(mag_idx), Some(struct_idx)) =
        (registry.aint_mag_array_idx, registry.aint_struct_idx)
    {
        use wasm_encoder::{HeapType, RefType, StorageType, ValType};
        // (array (mut i64)) — little-endian unsigned u64 limbs.
        entries.push((
            mag_idx,
            mk_array(wasm_encoder::FieldType {
                element_type: StorageType::Val(ValType::I64),
                mutable: true,
            }),
        ));
        // (struct (field $small i64)
        //         (field $mag (ref null (array i64)))
        //         (field $sign i32))
        // Mutable fields so a helper can renormalize in place when it
        // demotes a Big to Small without a fresh allocation.
        entries.push((
            struct_idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: StorageType::Val(ValType::I64),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: StorageType::Val(ValType::Ref(RefType {
                        nullable: true,
                        heap_type: HeapType::Concrete(mag_idx),
                    })),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: StorageType::Val(ValType::I32),
                    mutable: true,
                },
            ]),
        ));
    }

    // jasisz/aver#1329 — the `Work.Job` handle.
    //   0  id      the handle's identity — the only field this build reads
    //   1  state   0 finished, 1 taken, 2 cancelled
    //   2  kind    the job kind that minted it
    //   3  value   the answer the bound function already computed
    // The handle is the whole job: it runs at `begin`, so there is no table
    // beside it and two copies of one handle are one job. `jobs.rs` writes
    // every field.
    if let Some(job_idx) = registry.job_struct_idx {
        entries.push((
            job_idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I64),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(wasm_encoder::ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Abstract {
                                shared: false,
                                ty: wasm_encoder::AbstractHeapType::Any,
                            },
                        },
                    )),
                    mutable: true,
                },
            ]),
        ));
    }

    // Phase 4 (0.20) — TCP connection pool slot type + array type.
    // `$tcp_slot` carries five mutable i32 fields per connection:
    //   0  socket
    //   1  in_stream
    //   2  out_stream
    //   3  in_use         (1 while live, 0 after Tcp.close)
    //   4  id_value       (the full `tcp_next_id` snapshot when the
    //                      slot was claimed — see Phase 4.7 fix #2)
    // `$tcp_pool` is the `(array (mut $tcp_slot))` that holds 256 of
    // them. The slot struct is emitted first so the array element
    // type can name it by index without a forward reference.
    if let Some(slot_idx) = registry.tcp_slot_type_idx {
        entries.push((
            slot_idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
            ]),
        ));
    }
    if let Some(pool_idx) = registry.tcp_pool_type_idx {
        let slot_idx = registry
            .tcp_slot_type_idx
            .expect("tcp_pool_type_idx allocated without matching tcp_slot_type_idx");
        let slot_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(slot_idx),
        });
        entries.push((
            pool_idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(slot_ref),
                mutable: true,
            }),
        ));
    }

    // Vector<T> instantiations.
    for canonical in &registry.vector_order {
        let element =
            TypeRegistry::vector_element_type(canonical).ok_or(WasmGcError::Validation(
                format!("registered vector `{canonical}` has no parsable element type"),
            ))?;
        // Unit has no stack value, but a mutable wasm array still needs a
        // physical element slot. Match Result/record placeholders with i32;
        // custom capability ABI helpers hide that slot from the host.
        let elem_val = super::types::aver_to_wasm(element, Some(registry))?.unwrap_or(ValType::I32);
        let idx = *registry
            .vector_types
            .get(canonical)
            .expect("vector order entry missing its allocated slot");
        entries.push((
            idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(elem_val),
                mutable: true,
            }),
        ));
        // A `Vector<T>` value: a version over that array (`vectors.rs`),
        // and what one cell held in an older version. A program with no
        // Vector value has neither.
        let Some(&slots) = registry.vector_versions.get(canonical) else {
            continue;
        };
        let nullable = |heap: u32| {
            wasm_encoder::StorageType::Val(ValType::Ref(wasm_encoder::RefType {
                nullable: true,
                heap_type: wasm_encoder::HeapType::Concrete(heap),
            }))
        };
        let field = |element_type| wasm_encoder::FieldType {
            element_type,
            mutable: true,
        };
        entries.push((
            slots.version,
            mk_struct(vec![
                field(nullable(slots.array)),
                field(nullable(slots.diff)),
                field(wasm_encoder::StorageType::Val(ValType::I32)),
            ]),
        ));
        entries.push((
            slots.diff,
            mk_struct(vec![
                field(nullable(slots.version)),
                field(wasm_encoder::StorageType::Val(ValType::I32)),
                field(wasm_encoder::StorageType::Val(elem_val)),
            ]),
        ));
    }

    // `Result<T, E>` — `(struct (mut i32 tag) (mut T ok) (mut E err))`.
    // Unit on either side has no wasm value; we use a dummy `i32` slot
    // so the struct shape stays uniform. The slot is never read for
    // Unit-typed sides — pattern matching only inspects the tag and
    // unwraps the *other* side.
    for canonical in &registry.result_order {
        let (t_aver, e_aver) =
            TypeRegistry::result_te(canonical).ok_or(WasmGcError::Validation(format!(
                "registered result `{canonical}` has no parsable T, E"
            )))?;
        let t_val = super::types::aver_to_wasm(t_aver, Some(registry))?.unwrap_or(ValType::I32);
        let e_val = super::types::aver_to_wasm(e_aver, Some(registry))?.unwrap_or(ValType::I32);
        let idx = *registry
            .result_types
            .get(canonical)
            .expect("result order entry missing its allocated slot");
        entries.push((
            idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(t_val),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(e_val),
                    mutable: true,
                },
            ]),
        ));
    }

    // `List<T>` — recursive Cons cell.
    for canonical in &registry.list_order {
        let element = TypeRegistry::list_element_type(canonical).ok_or(WasmGcError::Validation(
            format!("registered list `{canonical}` has no parsable element type"),
        ))?;
        let elem_val = super::types::aver_to_wasm(element, Some(registry))?.unwrap_or(ValType::I32);
        let own_idx = *registry
            .list_types
            .get(canonical)
            .expect("list order entry missing its allocated slot");
        let tail_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(own_idx),
        });
        let mut fields = vec![
            wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(elem_val),
                mutable: false,
            },
            wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(tail_ref),
                mutable: false,
            },
        ];
        // The length of the list from this cell on, or `LIST_LEN_UNKNOWN`
        // until `List.len` counts it (see `lists::emit_list_len`).
        if super::lists::counted_lists() {
            fields.push(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(ValType::I32),
                mutable: true,
            });
        }
        // `List<Int>` has a subtype, the octet groups' byte buffer.
        let open = canonical == "List<Int>" && super::octet_buffers::enabled(registry);
        entries.push((own_idx, mk_sub_struct(fields, !open, None)));
    }

    // Option<T> — `(struct (mut i32 tag) (mut T value))`.
    for canonical in &registry.option_order {
        let element =
            TypeRegistry::option_element_type(canonical).ok_or(WasmGcError::Validation(
                format!("registered option `{canonical}` has no parsable element type"),
            ))?;
        let elem_val = super::types::aver_to_wasm(element, Some(registry))?.unwrap_or(ValType::I32);
        let idx = *registry
            .option_types
            .get(canonical)
            .expect("option order entry missing its allocated slot");
        entries.push((
            idx,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(elem_val),
                    mutable: true,
                },
            ]),
        ));
    }

    // `Map<K, V>` — four wasm types per registered instantiation
    // (keys array, values array, cached-hashes array, map struct).
    for canonical in &registry.map_order {
        let (k_aver, v_aver) = super::types::parse_map_kv(canonical).ok_or(
            WasmGcError::Validation(format!("registered map `{canonical}` has no parsable K, V")),
        )?;
        let v_val =
            super::types::aver_to_wasm(v_aver, Some(registry))?.ok_or(WasmGcError::Validation(
                format!("Map value type `{v_aver}` has no wasm representation"),
            ))?;
        // Keys array element: for primitive K, a `(ref null
        // $primitive_key_box_K)` so the empty-slot marker stays
        // uniform; for ref K (String / record), the K's own ref.
        let key_storage_val = if let Some(box_idx) = registry.primitive_key_box_idx(k_aver) {
            ValType::Ref(wasm_encoder::RefType {
                nullable: true,
                heap_type: wasm_encoder::HeapType::Concrete(box_idx),
            })
        } else {
            super::types::aver_to_wasm(k_aver, Some(registry))?.ok_or(WasmGcError::Validation(
                format!("Map key type `{k_aver}` has no wasm representation"),
            ))?
        };
        let slots = *registry
            .map_types
            .get(canonical)
            .expect("map order entry missing its allocated slots");
        entries.push((
            slots.keys_array,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(key_storage_val),
                mutable: true,
            }),
        ));
        entries.push((
            slots.values_array,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(v_val),
                mutable: true,
            }),
        ));
        entries.push((
            slots.hashes_array,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(ValType::I32),
                mutable: true,
            }),
        ));
        let keys_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(slots.keys_array),
        });
        let values_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(slots.values_array),
        });
        let hashes_ref = wasm_encoder::ValType::Ref(wasm_encoder::RefType {
            nullable: true,
            heap_type: wasm_encoder::HeapType::Concrete(slots.hashes_array),
        });
        entries.push((
            slots.map,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(keys_ref),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(values_ref),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(hashes_ref),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Concrete(slots.diff),
                        },
                    )),
                    mutable: true,
                },
            ]),
        ));
        // One bucket of an older version: the version it leads to, the
        // bucket, and the key, value and hash that bucket held before the
        // newer version wrote over it (see `maps.rs`).
        entries.push((
            slots.diff,
            mk_struct(vec![
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::Ref(
                        wasm_encoder::RefType {
                            nullable: true,
                            heap_type: wasm_encoder::HeapType::Concrete(slots.map),
                        },
                    )),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(key_storage_val),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(v_val),
                    mutable: true,
                },
                wasm_encoder::FieldType {
                    element_type: wasm_encoder::StorageType::Val(ValType::I32),
                    mutable: true,
                },
            ]),
        ));
    }

    if let Some(idx) = registry.map_order_indices_type_idx {
        entries.push((
            idx,
            mk_array(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(ValType::I32),
                mutable: true,
            }),
        ));
    }

    // Map-key boxes — `(struct (mut K_val))` for primitive K and List K.
    // Scalars have no null marker; List's valid `[]` value is null. The outer
    // box makes `keys[i] == null` unambiguously mean an unused bucket.
    for k_aver in &registry.primitive_key_box_order {
        let k_val =
            super::types::aver_to_wasm(k_aver, Some(registry))?.ok_or(WasmGcError::Validation(
                format!("primitive key box: K=`{k_aver}` has no wasm representation"),
            ))?;
        let idx = *registry
            .primitive_key_box
            .get(k_aver)
            .expect("primitive-key-box order entry missing its allocated slot");
        entries.push((
            idx,
            mk_struct(vec![wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(k_val),
                mutable: true,
            }]),
        ));
    }

    // `Tuple<A, B, ..., N>` — `(struct (mut A) (mut B) ... (mut N))`.
    // Variadic arity: 2-tuples used by Map.entries / Map.fromList /
    // List.zip; 3+ tuples used by user code (`scoreTriple`,
    // `scoreQuad`) and `(...)!` independent products.
    for canonical in &registry.tuple_order {
        let elems = TypeRegistry::tuple_elements(canonical).ok_or(WasmGcError::Validation(
            format!("registered tuple `{canonical}` has no parsable elements"),
        ))?;
        let mut fields: Vec<wasm_encoder::FieldType> = Vec::with_capacity(elems.len());
        for elem_aver in &elems {
            // Unit tuple element → i32 placeholder slot (same logic as
            // Result<Unit, E>): keeps the struct shape uniform; the
            // slot is never read because Unit has no observable value.
            let elem_val =
                super::types::aver_to_wasm(elem_aver, Some(registry))?.unwrap_or(ValType::I32);
            fields.push(wasm_encoder::FieldType {
                element_type: wasm_encoder::StorageType::Val(elem_val),
                mutable: true,
            });
        }
        let idx = *registry
            .tuple_types
            .get(canonical)
            .expect("tuple order entry missing its allocated slot");
        entries.push((idx, mk_struct(fields)));
    }

    // Compiler-owned carrier records (HttpRequest / Tcp.Connection /
    // Tcp.Dial / Tcp.Listener) — registered with their own deferred idx.
    //
    // Skip names the user already redeclared with `record <Name>` —
    // the items pass above pushed their entry with the same registry
    // idx, so a second push from the builtin pass would duplicate the
    // struct in the rec group and slide every subsequent type index
    // up by one. Validator then complains "type index N is not a
    // function type" because effect imports / fn types end up
    // referring to the duplicated user-record slots instead of the
    // function-type slots they reserved.
    let user_record_names: std::collections::HashSet<&str> = items
        .iter()
        .filter_map(|item| match item {
            TopLevel::TypeDef(TypeDef::Product { name, .. }) => Some(name.as_str()),
            _ => None,
        })
        .collect();
    for record in crate::codegen::builtin_records::BUILTIN_RECORDS {
        if !registry.records.contains_key(record.aver_name) {
            continue;
        }
        if user_record_names.contains(record.aver_name) {
            continue;
        }
        let fields = registry
            .record_fields
            .get(record.aver_name)
            .expect("builtin record registered without fields");
        let st = super::types::record_struct_type(record.aver_name, fields, registry)?;
        let idx = registry
            .record_type_idx(record.aver_name)
            .ok_or(WasmGcError::Validation(format!(
                "builtin record `{}` not registered",
                record.aver_name
            )))?;
        entries.push((idx, mk_struct(st.fields.to_vec())));
    }

    // Sort entries by registry-recorded type idx so the rec-group
    // emit position matches every recorded `*_type_idx` lookup. The
    // sort is stable; equal idx values would mean a registry bug.
    entries.sort_by_key(|(idx, _)| *idx);
    let subtypes: Vec<SubType> = entries.into_iter().map(|(_, t)| t).collect();

    // The rec group counts as ONE type-section entry (single 0x4e
    // prefix + N subtypes), so route through `ty()` which advances
    // `num_added` by 1 for the whole group.
    types.ty().rec(subtypes);
    Ok(())
}

/// Walk a fn body looking for dotted builtin calls and register each
/// unique one in `registry`. Discovery happens once per module before
/// any wasm bytes get emitted, so slot allocation can run with the
/// full set known.
fn discover_builtins_in_fn(
    fd: &crate::ir::hir::ResolvedFnDef,
    builtins: &mut BuiltinRegistry,
    effects: &mut EffectRegistry,
    eq_helpers: &mut EqHelperRegistry,
    type_registry: &TypeRegistry,
    symbol_table: &crate::ir::SymbolTable,
) {
    let crate::ir::hir::ResolvedFnBody::Block(stmts) = fd.body.as_ref();
    for stmt in stmts {
        discover_builtins_in_stmt(
            stmt,
            builtins,
            effects,
            eq_helpers,
            type_registry,
            symbol_table,
        );
    }
}

fn discover_builtins_in_stmt(
    stmt: &crate::ir::hir::ResolvedStmt,
    builtins: &mut BuiltinRegistry,
    effects: &mut EffectRegistry,
    eq_helpers: &mut EqHelperRegistry,
    type_registry: &TypeRegistry,
    symbol_table: &crate::ir::SymbolTable,
) {
    match stmt {
        crate::ir::hir::ResolvedStmt::Binding { value: e, .. }
        | crate::ir::hir::ResolvedStmt::Expr(e) => discover_builtins_in_expr(
            &e.node,
            builtins,
            effects,
            eq_helpers,
            type_registry,
            symbol_table,
        ),
    }
}

/// Recursively walks `t` and registers every nominal record/sum it
/// reaches in `eq_helpers`. Needed for `==` on collection types
/// whose element/key/value type is nominal — `List<Tree>`,
/// `Map<Color, Tree>`, `Option<Box>`, etc. Without this, the
/// helper-body emit (`emit_list_eq`, `emit_eq_record`) would dispatch by `Call(__eq_<Tree>)` against
/// an unregistered slot.
/// Canonical wasm-gc `TypeRegistry` key for a `Type::Named` reference.
///
/// Resolves the bare/canonical name of a nominal type by routing through
/// the post-flatten `SymbolTable` when the typechecker stamped a `TypeId`.
/// Returns the registry key shape `TypeRegistry::build_with_handler`
/// inserts under: bare for non-colliding dep types (where the wasm-gc
/// link stage keeps the `TypeDef.name` as written) and canonical
/// `Prefix.Name` for the cross-module same-bare-name collision case
/// (where #180 Phase 6 PR 3's `flatten_multimodule` renamed the dep
/// `TypeDef.name`). Falls back to `name` for builtins / unresolved refs
/// whose `id` is `None`.
fn named_type_registry_key(symbol_table: &crate::ir::SymbolTable, ty: &AverType) -> Option<String> {
    match ty {
        AverType::Named {
            id: Some(type_id), ..
        } => Some(symbol_table.type_entry(*type_id).key.canonical()),
        AverType::Named { id: None, name } => Some(name.clone()),
        _ => None,
    }
}

/// Recursively walks `t` and registers every nominal record/sum it
/// reaches in `eq_helpers`. Needed for `==` on collection types
/// whose element/key/value type is nominal — `List<Tree>`,
/// `Map<Color, Tree>`, `Option<Box>`, etc. Without this, the
/// helper-body emit (`emit_list_eq`, `emit_eq_record`) would dispatch by `Call(__eq_<Tree>)` against
/// an unregistered slot.
fn register_nominal_in_type(
    t: &AverType,
    eq_helpers: &mut EqHelperRegistry,
    type_registry: &super::types::TypeRegistry,
    symbol_table: &crate::ir::SymbolTable,
) {
    let canonical: String = t.display().chars().filter(|c| !c.is_whitespace()).collect();
    match t {
        AverType::Named { .. } => {
            let Some(key) = named_type_registry_key(symbol_table, t) else {
                return;
            };
            // ETAP-2 carrier-`i64`: an eligible carrier is `i64`-erased — no
            // struct, no per-type helper (its eq/hash inlines raw at the use
            // site). Skip so no `__eq_/__hash_<Carrier>` slot is allocated
            // (a struct-shaped body over an `i64` is invalid wasm).
            if type_registry.is_eligible_carrier(&key) {
                return;
            }
            if type_registry.record_fields.contains_key(&key) {
                eq_helpers.register_transitive(&key, EqKind::Record, type_registry);
            } else if type_registry
                .variants
                .values()
                .flat_map(|v| v.iter())
                .any(|v| v.parent == key)
            {
                eq_helpers.register_transitive(&key, EqKind::Sum, type_registry);
            }
        }
        AverType::Option(inner) => {
            eq_helpers.register_transitive(&canonical, EqKind::OptionEq, type_registry);
            register_nominal_in_type(inner, eq_helpers, type_registry, symbol_table);
        }
        AverType::Result(ok, err) => {
            eq_helpers.register_transitive(&canonical, EqKind::ResultEq, type_registry);
            register_nominal_in_type(ok, eq_helpers, type_registry, symbol_table);
            register_nominal_in_type(err, eq_helpers, type_registry, symbol_table);
        }
        AverType::Tuple(items) => {
            eq_helpers.register_transitive(&canonical, EqKind::TupleEq, type_registry);
            for item in items {
                register_nominal_in_type(item, eq_helpers, type_registry, symbol_table);
            }
        }
        AverType::List(inner) | AverType::Vector(inner) => {
            register_nominal_in_type(inner, eq_helpers, type_registry, symbol_table);
        }
        AverType::Map(k, v) => {
            register_nominal_in_type(k, eq_helpers, type_registry, symbol_table);
            register_nominal_in_type(v, eq_helpers, type_registry, symbol_table);
        }
        _ => {}
    }
}

fn discover_builtins_in_expr(
    expr: &crate::ir::hir::ResolvedExpr,
    builtins: &mut BuiltinRegistry,
    effects: &mut EffectRegistry,
    eq_helpers: &mut EqHelperRegistry,
    type_registry: &TypeRegistry,
    symbol_table: &crate::ir::SymbolTable,
) {
    use crate::ir::hir::{ResolvedCallee, ResolvedExpr, ResolvedStrPart};
    match expr {
        ResolvedExpr::Call(callee, args) => {
            if let ResolvedCallee::Builtin(dotted) = callee {
                if let Some(name) = BuiltinName::from_dotted(dotted) {
                    builtins.register(name);
                }
                if let Some(name) = EffectName::from_dotted(dotted) {
                    effects.register(name);
                }
                // `Args.get()` (no args, returns List<String>) lowers
                // inline as `args_len + loop args_get(i) cons` — no
                // single host import. Force-register both effects here
                // so `emit_args_get_inline` can look them up by name.
                if dotted == "Args.get" && args.is_empty() {
                    effects.register(EffectName::ArgsLen);
                    effects.register(EffectName::ArgsGet);
                }
                // `Int.mod` lowers to a per-site `i64.rem_s` plus a
                // proxied `__int_mod_euclid` Call to fold the negative
                // result back into `[0, |b|)`. The helper isn't a
                // surface builtin (no `from_dotted` mapping); register
                // explicitly here whenever discovery hits an `Int.mod`
                // call. Both the unfused Result-wrap shape and the
                // fused `Result.withDefault(Int.mod(...), default)`
                // shape need it.
                if dotted == "Int.mod" {
                    builtins.register(BuiltinName::IntModEuclid);
                }
                // `Int.div` is Euclidean (flooring) division — the partner of
                // `Int.mod` — and folds through its own `__int_div_euclid`
                // helper the same way. Register it whenever discovery hits an
                // `Int.div` call (fused-withDefault or unfused).
                if dotted == "Int.div" {
                    builtins.register(BuiltinName::IntDivEuclid);
                }
            }
            if let ResolvedCallee::Intrinsic(intrinsic) = callee {
                if let Some(name) = BuiltinName::from_dotted(intrinsic.name()) {
                    builtins.register(name);
                }
                if matches!(intrinsic, crate::ir::hir::BuiltinIntrinsic::ToStr)
                    && let Some(arg) = args.first()
                {
                    match arg.ty().map(|ty| ty.display()).as_deref() {
                        Some("Int") => builtins.register(BuiltinName::StringFromInt),
                        Some("Float") => builtins.register(BuiltinName::StringFromFloat),
                        Some("Bool") => builtins.register(BuiltinName::StringFromBool),
                        _ => {}
                    }
                }
                if matches!(intrinsic, crate::ir::hir::BuiltinIntrinsic::ResultProven) {
                    effects.register(EffectName::ProviderContractViolation);
                }
            }
            for arg in args {
                discover_builtins_in_expr(
                    &arg.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::BinOp(op, l, r) => {
            // String `+` lowers to `__wasmgc_concat_n`; String `==`/`!=`
            // lower to `__wasmgc_string_eq`. Both helpers must be
            // registered up front so emit can `Call` them by index.
            // Read the operand type off the typed AST — Step 3 stamps
            // every node's `ty`.
            if let Some(t) = l.ty()
                && t.display().trim() == "String"
            {
                use crate::ast::BinOp as Op;
                // An indexed slice compared with a string is compared in
                // place (`emit_mir_string_binop`).
                let indexed_slice = |e: &ResolvedExpr| {
                    matches!(
                        e,
                        ResolvedExpr::Call(
                            ResolvedCallee::Intrinsic(
                                crate::ir::hir::BuiltinIntrinsic::StrIndexSlice
                            ),
                            _
                        )
                    )
                };
                // Its helper comes after everything else
                // (`BuiltinRegistry::place_last`), so a `--certify` build
                // has it too.
                if matches!(op, Op::Eq | Op::Neq)
                    && (indexed_slice(&l.node) || indexed_slice(&r.node))
                {
                    builtins.register(BuiltinName::StringIndexSliceEq);
                }
                match op {
                    Op::Add => builtins.register(BuiltinName::StringConcatN),
                    Op::Eq | Op::Neq => builtins.register(BuiltinName::StringEq),
                    Op::Lt | Op::Gt | Op::Lte | Op::Gte => {
                        builtins.register(BuiltinName::StringCompare);
                    }
                    _ => {}
                }
            }
            // Sum/record `==`/`!=` need a per-type `__eq_<TypeName>`
            // helper — register on discovery so the slot is allocated
            // before emit runs the BinOp dispatch. Use the typed-key
            // resolver so non-colliding dep types resolve to their
            // registry-bare key and the cross-module same-bare-name
            // collision case (#180 Phase 6 PR 3) resolves to the
            // renamed canonical `Prefix.Name` key.
            use crate::ast::BinOp as Op;
            if matches!(op, Op::Eq | Op::Neq)
                && let Some(t) = l.ty()
                && matches!(t, AverType::Named { .. })
                && let Some(key) = named_type_registry_key(symbol_table, t)
            {
                // ETAP-2 carrier-`i64`: a direct carrier `==` lowers via the
                // project box-bridge (each side boxed to `$AverInt`, compared
                // with `__aint_eq`) — NOT a struct `__eq_<Carrier>` helper. An
                // eligible carrier is `i64`-erased and gets no such helper.
                if type_registry.is_eligible_carrier(&key) {
                    // no helper — handled inline
                } else if type_registry.record_fields.contains_key(&key) {
                    eq_helpers.register_transitive(&key, EqKind::Record, type_registry);
                } else if type_registry
                    .variants
                    .values()
                    .flat_map(|v| v.iter())
                    .any(|v| v.parent == key)
                {
                    eq_helpers.register_transitive(&key, EqKind::Sum, type_registry);
                }
            }
            // List / Vector / Map / Option / Result / Tuple `==` —
            // dispatch reaches the per-element/key __eq_<X> through
            // the helper bodies, so any nominal element type also
            // needs an __eq slot. Walk the operand type recursively
            // and register every nominal we hit.
            if matches!(op, Op::Eq | Op::Neq)
                && let Some(t) = l.ty()
            {
                register_nominal_in_type(t, eq_helpers, type_registry, symbol_table);
            }
            discover_builtins_in_expr(
                &l.node,
                builtins,
                effects,
                eq_helpers,
                type_registry,
                symbol_table,
            );
            discover_builtins_in_expr(
                &r.node,
                builtins,
                effects,
                eq_helpers,
                type_registry,
                symbol_table,
            );
        }
        ResolvedExpr::Neg(inner) => {
            discover_builtins_in_expr(
                &inner.node,
                builtins,
                effects,
                eq_helpers,
                type_registry,
                symbol_table,
            );
        }
        ResolvedExpr::Match { subject, arms } => {
            discover_builtins_in_expr(
                &subject.node,
                builtins,
                effects,
                eq_helpers,
                type_registry,
                symbol_table,
            );
            // String-subject match (`match path { "/" -> ... }`)
            // needs `StringEq` to compare each non-default arm's
            // literal against the subject. Register it eagerly when
            // any arm is `Pattern::Literal(Str(_))`, at the top or as an
            // element of a tuple pattern (`("a", 0) -> …`).
            fn has_string_literal(pattern: &crate::ir::hir::ResolvedPattern) -> bool {
                match pattern {
                    crate::ir::hir::ResolvedPattern::Literal(crate::ast::Literal::Str(_)) => true,
                    crate::ir::hir::ResolvedPattern::Tuple(items) => {
                        items.iter().any(has_string_literal)
                    }
                    _ => false,
                }
            }
            if arms.iter().any(|a| has_string_literal(&a.pattern)) {
                builtins.register(BuiltinName::StringEq);
            }
            for arm in arms {
                discover_builtins_in_expr(
                    &arm.body.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::TailCall { args, .. } => {
            for arg in args {
                discover_builtins_in_expr(
                    &arg.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::Attr(obj, _) => discover_builtins_in_expr(
            &obj.node,
            builtins,
            effects,
            eq_helpers,
            type_registry,
            symbol_table,
        ),
        ResolvedExpr::ErrorProp(inner) => discover_builtins_in_expr(
            &inner.node,
            builtins,
            effects,
            eq_helpers,
            type_registry,
            symbol_table,
        ),
        ResolvedExpr::Ctor(_, args) => {
            for a in args {
                discover_builtins_in_expr(
                    &a.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::RecordCreate { fields, .. } => {
            for (_, e) in fields {
                discover_builtins_in_expr(
                    &e.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::RecordUpdate { base, updates, .. } => {
            discover_builtins_in_expr(
                &base.node,
                builtins,
                effects,
                eq_helpers,
                type_registry,
                symbol_table,
            );
            for (_, e) in updates {
                discover_builtins_in_expr(
                    &e.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        // `InterpolatedStr` lowers to `array.new_fixed` + the variadic
        // concat helper. Register it here so the helper's wasm fn
        // index is allocated by the time emission runs. Each Parsed
        // part may also need `String.fromInt` (if its type is Int) —
        // we conservatively register that too; unused registrations
        // are stripped by `wasm-opt -Oz`.
        ResolvedExpr::InterpolatedStr(parts) => {
            // Variadic concat is mandatory; the per-type stringifiers
            // are registered conservatively whenever interpolation
            // exists in the program — unused registrations get DCE'd
            // by `wasm-opt -Oz`. Cheaper than a per-part type-driven
            // walk.
            builtins.register(BuiltinName::StringConcatN);
            builtins.register(BuiltinName::StringFromInt);
            builtins.register(BuiltinName::StringFromFloat);
            builtins.register(BuiltinName::StringFromBool);
            for p in parts {
                if let ResolvedStrPart::Parsed(inner) = p {
                    discover_builtins_in_expr(
                        &inner.node,
                        builtins,
                        effects,
                        eq_helpers,
                        type_registry,
                        symbol_table,
                    );
                }
            }
        }
        ResolvedExpr::List(items) => {
            for item in items {
                discover_builtins_in_expr(
                    &item.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::Tuple(items) => {
            for item in items {
                discover_builtins_in_expr(
                    &item.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::IndependentProduct(items, _) => {
            // `?!` and `!` lower as sequential evaluation in wasm-gc,
            // but the recorder still needs the structural-scope
            // markers (`enter_group`, `set_branch`, `exit_group`) so
            // cross-backend traces from VM/self-host (which annotate
            // group_id / branch_path / effect_occurrence per effect)
            // line up with what wasm-gc emits. Eagerly register the
            // three host imports as soon as discovery sees an
            // independent product anywhere in the program.
            effects.register(EffectName::RecordEnterGroup);
            effects.register(EffectName::RecordSetBranch);
            effects.register(EffectName::RecordExitGroup);
            for item in items {
                discover_builtins_in_expr(
                    &item.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        ResolvedExpr::MapLiteral(entries) => {
            for (k, v) in entries {
                discover_builtins_in_expr(
                    &k.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
                discover_builtins_in_expr(
                    &v.node,
                    builtins,
                    effects,
                    eq_helpers,
                    type_registry,
                    symbol_table,
                );
            }
        }
        // A big-int literal lowers through `Int.fromString` (the string→bignum
        // parser); register that helper so its wasm fn index is allocated.
        ResolvedExpr::Literal(crate::ast::Literal::BigInt(_)) => {
            builtins.register(BuiltinName::IntFromString);
        }
        _ => {}
    }
}

/// Every fn name referenced as a value (`MirExpr::FnValue(name)`)
/// anywhere in the program, insertion-order deduped. These are the
/// "address-taken" fns — each needs a slot in the module's funcref
/// table so a `Fn`-param can carry its dense index. Mirror of the
/// full-tree walk shape `ir::mir::expr::walk_children` uses; built
/// here standalone so module assembly doesn't depend on optimizer
/// internals.
/// Refuse any fabricated intrinsic the wasm-gc family cannot lower.
///
/// The fabricating passes synthesize the `__buf_*`, `__to_str`, `__lst_*`,
/// and `__byt_*` contracts. wasm-gc / wasip2 lower the closed String-builder,
/// String-index, cursor, and packed-byte families directly; generic list
/// sinks remain VM/Rust-only. If an unsupported pass's exclusion ever
/// regresses, the synthesized
/// nodes reach this backend — and the failure used to be silent: the
/// body emitter's `Intrinsic` arm fell through to the per-fn trap-stub
/// fallback (or the type reader panicked first on a synthesized node
/// with no type stamp) while the pass had already moved real call
/// sites onto the rewritten variant, so the artifact shipped and
/// trapped at runtime. This scan runs before any body is emitted so
/// the regression surfaces as a compile error that names the
/// intrinsic.
///
/// The classifying match is exhaustive on purpose (the
/// [`crate::codegen::expr_walk`] lock): a new [`BuiltinIntrinsic`]
/// variant fails this build until someone states whether the wasm-gc
/// family lowers it.
/// Whether any function reads a packed carrier through `__packed_byte_at`
/// (`ir::mir::optimize::packed_index`), so its `byte_at` helper is needed.
fn mir_reads_packed_bytes(program: &crate::ir::mir::MirProgram) -> bool {
    fn reads(e: &crate::ir::mir::MirExpr) -> bool {
        if let crate::ir::mir::MirExpr::Call(c) = e
            && c.node.callee
                == crate::ir::mir::MirCallee::Intrinsic(
                    crate::ir::hir::BuiltinIntrinsic::PackedByteAt,
                )
        {
            return true;
        }
        let mut found = false;
        crate::ir::mir::expr::walk_children(e, &mut |child| found = found || reads(child));
        found
    }
    program.iter().any(|(_, f)| reads(&f.body.node))
}

fn refuse_fabricated_intrinsics(
    mir_program: &crate::ir::mir::MirProgram,
) -> Result<(), WasmGcError> {
    use crate::ir::hir::BuiltinIntrinsic;
    use crate::ir::mir::{MirCallee, MirExpr, MirStrPart};

    /// `true` ⟺ the body emitter's `MirCallee::Intrinsic` arm
    /// (`body/from_mir/mod.rs`) has a lowering for this intrinsic.
    fn lowered_here(intr: BuiltinIntrinsic) -> bool {
        match intr {
            // Resolver / const-fold discharges backed by a registered
            // wasm helper or the bignum divmod / Bits routes.
            BuiltinIntrinsic::IntDivEuclid
            | BuiltinIntrinsic::IntModEuclid
            | BuiltinIntrinsic::BitsShiftLeft
            | BuiltinIntrinsic::BitsShiftRight
            | BuiltinIntrinsic::BitsLow
            | BuiltinIntrinsic::BitsPopCount
            | BuiltinIntrinsic::VectorNew
            | BuiltinIntrinsic::ResultProven
            | BuiltinIntrinsic::StrIndexBuild
            | BuiltinIntrinsic::StrIndexCharAt
            | BuiltinIntrinsic::StrIndexCodeAt
            | BuiltinIntrinsic::StrIndexSlice
            | BuiltinIntrinsic::StrIndexLen
            | BuiltinIntrinsic::StrCursorEnd
            | BuiltinIntrinsic::StrCursorHead
            | BuiltinIntrinsic::StrCursorNext
            | BuiltinIntrinsic::StrCode1
            | BuiltinIntrinsic::StrCode1Lower
            | BuiltinIntrinsic::StrCode1Upper
            | BuiltinIntrinsic::StrCursorCode
            | BuiltinIntrinsic::StrFoldLower
            | BuiltinIntrinsic::StrFoldUpper
            | BuiltinIntrinsic::BufNew
            | BuiltinIntrinsic::BufAppend
            | BuiltinIntrinsic::BufAppendSepUnlessFirst
            | BuiltinIntrinsic::BufFinalize
            | BuiltinIntrinsic::ToStr
            | BuiltinIntrinsic::BytNew
            | BuiltinIntrinsic::BytPush
            | BuiltinIntrinsic::BytFinalize
            // The octet groups' byte buffers (`octets`).
            | BuiltinIntrinsic::OctPush
            | BuiltinIntrinsic::OctBytes
            | BuiltinIntrinsic::OctLast
            // The structural equality functions (`eq_fns`).
            | BuiltinIntrinsic::EqSameRef
            | BuiltinIntrinsic::EqScope
            | BuiltinIntrinsic::EqCount
            | BuiltinIntrinsic::EqPast
            | BuiltinIntrinsic::EqMemo
            // The packed carrier's own `byte_at` helper.
            | BuiltinIntrinsic::PackedByteAt => true,
            // Generic collector fabrications remain VM / Rust only.
            BuiltinIntrinsic::LstNew
            | BuiltinIntrinsic::LstPush
            | BuiltinIntrinsic::LstFinalize
            | BuiltinIntrinsic::BranchPathChild
            | BuiltinIntrinsic::BranchPathParse
            // Rust only (its representation rewrite).
            | BuiltinIntrinsic::StrIndexPosition
            | BuiltinIntrinsic::PositionOffset => false,
        }
    }

    /// BranchPath is deliberately proof-only on wasm-gc: its carrier is the
    /// opaque `(ref null eq)` used only to keep dead Oracle helper signatures
    /// representable. A helper containing one of these resolver discharges
    /// therefore takes the backend's established whole-function trap-stub
    /// fallback. Unlike the fusion intrinsics above, no runtime call site was
    /// rewritten under a false promise that wasm-gc implements BranchPath.
    fn allowed_proof_only_fallback(intr: BuiltinIntrinsic) -> bool {
        matches!(
            intr,
            BuiltinIntrinsic::BranchPathChild | BuiltinIntrinsic::BranchPathParse
        )
    }

    fn walk(e: &MirExpr, fn_name: &str) -> Result<(), WasmGcError> {
        match e {
            MirExpr::Literal(_) | MirExpr::Local(_) | MirExpr::FnValue(_) => Ok(()),
            MirExpr::Let(l) => {
                walk(&l.node.value.node, fn_name)?;
                walk(&l.node.body.node, fn_name)
            }
            MirExpr::Call(c) => {
                if let MirCallee::Intrinsic(intr) = c.node.callee
                    && !lowered_here(intr)
                    && !allowed_proof_only_fallback(intr)
                {
                    return Err(WasmGcError::Validation(format!(
                        "fn `{fn_name}` calls the fabricated intrinsic `{}`; the wasm-gc \
                         family does not lower fabricated intrinsics — the pass that \
                         synthesized this call must stay excluded on this path",
                        intr.name()
                    )));
                }
                for a in &c.node.args {
                    walk(&a.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::TailCall(tc) => {
                for a in &tc.node.args {
                    walk(&a.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::BinOp(b) => {
                walk(&b.node.lhs.node, fn_name)?;
                walk(&b.node.rhs.node, fn_name)
            }
            MirExpr::Neg(inner)
            | MirExpr::Try(inner)
            | MirExpr::Return(inner)
            | MirExpr::Box(inner)
            | MirExpr::Unbox(inner) => walk(&inner.node, fn_name),
            MirExpr::IntWord(w) => {
                for leaf in w.node.leaves() {
                    walk(&leaf.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::Match(m) => {
                walk(&m.node.subject.node, fn_name)?;
                for arm in &m.node.arms {
                    walk(&arm.body.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::Construct(c) => {
                for a in &c.node.args {
                    walk(&a.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::RecordCreate(r) => {
                for field in &r.node.fields {
                    walk(&field.value.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::RecordUpdate(u) => {
                walk(&u.node.base.node, fn_name)?;
                for field in &u.node.updates {
                    walk(&field.value.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::Project(p) => walk(&p.node.base.node, fn_name),
            MirExpr::IfThenElse(ite) => {
                walk(&ite.node.cond.node, fn_name)?;
                walk(&ite.node.then_branch.node, fn_name)?;
                walk(&ite.node.else_branch.node, fn_name)
            }
            MirExpr::List(items) | MirExpr::Tuple(items) => {
                for i in items {
                    walk(&i.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::MapLiteral(pairs) => {
                for (k, v) in pairs {
                    walk(&k.node, fn_name)?;
                    walk(&v.node, fn_name)?;
                }
                Ok(())
            }
            MirExpr::InterpolatedStr(parts) => {
                for p in parts {
                    if let MirStrPart::Expr(e) = p {
                        walk(&e.node, fn_name)?;
                    }
                }
                Ok(())
            }
            MirExpr::IndependentProduct(ip) => {
                for i in &ip.node.items {
                    walk(&i.node, fn_name)?;
                }
                Ok(())
            }
        }
    }

    // Deterministic fn order (sort by FnId, same as every other
    // program-wide scan here) so the named offender is stable.
    let mut fns: Vec<(&crate::ir::FnId, &crate::ir::mir::MirFn)> = mir_program.iter().collect();
    fns.sort_by_key(|(id, _)| **id);
    for (_, mir_fn) in fns {
        walk(&mir_fn.body.node, &mir_fn.name)?;
    }
    Ok(())
}

fn collect_address_taken(mir_program: &crate::ir::mir::MirProgram) -> Vec<String> {
    use crate::ir::mir::{MirExpr, MirStrPart};
    let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
    let mut order: Vec<String> = Vec::new();
    fn walk(
        e: &crate::ir::mir::MirExpr,
        seen: &mut std::collections::HashSet<String>,
        order: &mut Vec<String>,
    ) {
        match e {
            MirExpr::Literal(_) | MirExpr::Local(_) => {}
            MirExpr::FnValue(name) => {
                if seen.insert(name.clone()) {
                    order.push(name.clone());
                }
            }
            MirExpr::Let(l) => {
                walk(&l.node.value.node, seen, order);
                walk(&l.node.body.node, seen, order);
            }
            MirExpr::Call(c) => {
                for a in &c.node.args {
                    walk(&a.node, seen, order);
                }
            }
            MirExpr::TailCall(tc) => {
                for a in &tc.node.args {
                    walk(&a.node, seen, order);
                }
            }
            MirExpr::BinOp(b) => {
                walk(&b.node.lhs.node, seen, order);
                walk(&b.node.rhs.node, seen, order);
            }
            MirExpr::Neg(inner)
            | MirExpr::Try(inner)
            | MirExpr::Return(inner)
            | MirExpr::Box(inner)
            | MirExpr::Unbox(inner) => {
                walk(&inner.node, seen, order);
            }
            MirExpr::IntWord(w) => {
                for leaf in w.node.leaves() {
                    walk(&leaf.node, seen, order);
                }
            }
            MirExpr::Match(m) => {
                walk(&m.node.subject.node, seen, order);
                for arm in &m.node.arms {
                    walk(&arm.body.node, seen, order);
                }
            }
            MirExpr::Construct(c) => {
                for a in &c.node.args {
                    walk(&a.node, seen, order);
                }
            }
            MirExpr::RecordCreate(r) => {
                for field in &r.node.fields {
                    walk(&field.value.node, seen, order);
                }
            }
            MirExpr::RecordUpdate(u) => {
                walk(&u.node.base.node, seen, order);
                for field in &u.node.updates {
                    walk(&field.value.node, seen, order);
                }
            }
            MirExpr::Project(p) => walk(&p.node.base.node, seen, order),
            MirExpr::IfThenElse(ite) => {
                walk(&ite.node.cond.node, seen, order);
                walk(&ite.node.then_branch.node, seen, order);
                walk(&ite.node.else_branch.node, seen, order);
            }
            MirExpr::List(items) | MirExpr::Tuple(items) => {
                for i in items {
                    walk(&i.node, seen, order);
                }
            }
            MirExpr::MapLiteral(pairs) => {
                for (k, v) in pairs {
                    walk(&k.node, seen, order);
                    walk(&v.node, seen, order);
                }
            }
            MirExpr::InterpolatedStr(parts) => {
                for p in parts {
                    if let MirStrPart::Expr(e) = p {
                        walk(&e.node, seen, order);
                    }
                }
            }
            MirExpr::IndependentProduct(ip) => {
                for i in &ip.node.items {
                    walk(&i.node, seen, order);
                }
            }
        }
    }
    // Deterministic fn order — sort by FnId so the table index assigned
    // to each name is stable across runs (HashMap iteration is not).
    let mut fns: Vec<(&crate::ir::FnId, &crate::ir::mir::MirFn)> = mir_program.iter().collect();
    fns.sort_by_key(|(id, _)| **id);
    for (_, mir_fn) in fns {
        walk(&mir_fn.body.node, &mut seen, &mut order);
    }
    order
}

/// Collect the unique `call_indirect` functypes the program needs: for
/// every `MirCallee::LocalSlot { name, .. }` call site, find the
/// enclosing fn's `Fn(..)` param whose name matches and lower its sig
/// to `(params, results)` + a dedupe key. Returns
/// `(key, (params, results))` per unique functype, in first-seen order.
/// LocalSlot names that are NOT a `Fn`-typed param (let-bound fn
/// values) are skipped — those call sites fall back to the trap stub.
///
/// `fn_params_by_id` resolves a `FnId` to the enclosing fn's params as
/// real `Type`s — the SAME `(String, Type)` slice `EmitCtx::params`
/// (the call-site key source) holds, so the key the body emitter
/// recomputes hits the entry registered here. (The `MirParam::ty`
/// string is a `{:?}` debug form, not parseable, so it can't be used.)
#[allow(clippy::type_complexity)]
fn collect_call_indirect_sigs(
    mir_program: &crate::ir::mir::MirProgram,
    fn_params_by_id: &HashMap<crate::ir::FnId, &[(String, crate::types::Type)]>,
    registry: &super::types::TypeRegistry,
) -> Result<Vec<(String, (Vec<ValType>, Vec<ValType>))>, WasmGcError> {
    use crate::ir::mir::{MirCallee, MirExpr, MirStrPart};
    use crate::types::Type;

    let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();
    let mut out: Vec<(String, (Vec<ValType>, Vec<ValType>))> = Vec::new();

    // Walk `e`, calling `note(name)` for every `LocalSlot` callee name.
    fn walk(e: &crate::ir::mir::MirExpr, note: &mut dyn FnMut(&str)) {
        match e {
            MirExpr::Literal(_) | MirExpr::Local(_) | MirExpr::FnValue(_) => {}
            MirExpr::Let(l) => {
                walk(&l.node.value.node, note);
                walk(&l.node.body.node, note);
            }
            MirExpr::Call(c) => {
                if let MirCallee::LocalSlot { name, .. } = &c.node.callee {
                    note(name);
                }
                for a in &c.node.args {
                    walk(&a.node, note);
                }
            }
            MirExpr::TailCall(tc) => {
                for a in &tc.node.args {
                    walk(&a.node, note);
                }
            }
            MirExpr::BinOp(b) => {
                walk(&b.node.lhs.node, note);
                walk(&b.node.rhs.node, note);
            }
            MirExpr::Neg(inner)
            | MirExpr::Try(inner)
            | MirExpr::Return(inner)
            | MirExpr::Box(inner)
            | MirExpr::Unbox(inner) => walk(&inner.node, note),
            MirExpr::IntWord(w) => {
                for leaf in w.node.leaves() {
                    walk(&leaf.node, note);
                }
            }
            MirExpr::Match(m) => {
                walk(&m.node.subject.node, note);
                for arm in &m.node.arms {
                    walk(&arm.body.node, note);
                }
            }
            MirExpr::Construct(c) => {
                for a in &c.node.args {
                    walk(&a.node, note);
                }
            }
            MirExpr::RecordCreate(r) => {
                for field in &r.node.fields {
                    walk(&field.value.node, note);
                }
            }
            MirExpr::RecordUpdate(u) => {
                walk(&u.node.base.node, note);
                for field in &u.node.updates {
                    walk(&field.value.node, note);
                }
            }
            MirExpr::Project(p) => walk(&p.node.base.node, note),
            MirExpr::IfThenElse(ite) => {
                walk(&ite.node.cond.node, note);
                walk(&ite.node.then_branch.node, note);
                walk(&ite.node.else_branch.node, note);
            }
            MirExpr::List(items) | MirExpr::Tuple(items) => {
                for i in items {
                    walk(&i.node, note);
                }
            }
            MirExpr::MapLiteral(pairs) => {
                for (k, v) in pairs {
                    walk(&k.node, note);
                    walk(&v.node, note);
                }
            }
            MirExpr::InterpolatedStr(parts) => {
                for p in parts {
                    if let MirStrPart::Expr(e) = p {
                        walk(&e.node, note);
                    }
                }
            }
            MirExpr::IndependentProduct(ip) => {
                for i in &ip.node.items {
                    walk(&i.node, note);
                }
            }
        }
    }

    let mut fns: Vec<(&crate::ir::FnId, &crate::ir::mir::MirFn)> = mir_program.iter().collect();
    fns.sort_by_key(|(id, _)| **id);
    for (fn_id, mir_fn) in fns {
        let Some(params_real) = fn_params_by_id.get(fn_id) else {
            continue;
        };
        // Per enclosing fn: collect every `LocalSlot` callee name.
        let mut pending: Vec<String> = Vec::new();
        walk(&mir_fn.body.node, &mut |name| {
            pending.push(name.to_string())
        });
        for name in pending {
            let Some((_, ty)) = params_real.iter().find(|(n, _)| *n == name) else {
                // LocalSlot name isn't a param (let-bound fn value) →
                // skip; that call site falls back to the trap stub.
                continue;
            };
            let Type::Fn(args, ret, _) = ty else {
                continue;
            };
            let (params, results) = super::types::fn_sig_wasm(args, ret, Some(registry))?;
            let key = super::types::fn_sig_key(&params, &results);
            if seen.insert(key.clone()) {
                out.push((key, (params, results)));
            }
        }
    }
    Ok(out)
}

/// True iff any reachable fn body calls `String.split` or `String.join`.
/// Used to gate registration of the (T=String) split/join helpers in
/// `lists::ListHelperRegistry::assign_slots`.
fn fn_defs_use_string_split_join(fn_defs: &[crate::ir::hir::ResolvedFnDef]) -> bool {
    use crate::ir::hir::{
        ResolvedCallee, ResolvedExpr, ResolvedFnBody, ResolvedStmt, ResolvedStrPart,
    };
    fn walk(e: &ResolvedExpr) -> bool {
        match e {
            ResolvedExpr::Call(callee, args) => {
                if let ResolvedCallee::Builtin(name) = callee
                    && (name == "String.split" || name == "String.join")
                {
                    return true;
                }
                args.iter().any(|a| walk(&a.node))
            }
            ResolvedExpr::BinOp(_, l, r) => walk(&l.node) || walk(&r.node),
            ResolvedExpr::Neg(inner) => walk(&inner.node),
            ResolvedExpr::Match { subject, arms } => {
                walk(&subject.node) || arms.iter().any(|a| walk(&a.body.node))
            }
            ResolvedExpr::TailCall { args, .. } => args.iter().any(|a| walk(&a.node)),
            ResolvedExpr::Attr(obj, _) => walk(&obj.node),
            ResolvedExpr::RecordCreate { fields, .. } => fields.iter().any(|(_, e)| walk(&e.node)),
            ResolvedExpr::Ctor(_, args) => args.iter().any(|a| walk(&a.node)),
            ResolvedExpr::List(items)
            | ResolvedExpr::Tuple(items)
            | ResolvedExpr::IndependentProduct(items, _) => items.iter().any(|x| walk(&x.node)),
            ResolvedExpr::ErrorProp(inner) => walk(&inner.node),
            // A `String.split`/`String.join` can hide inside an interpolation
            // (`"... {String.join(xs, sep)}"`) — the original arm returned
            // `false` here, so a program that ONLY uses join via interpolation
            // never registered the helper and the emitted call failed validation
            // (examples/data/words.av). Walk the parsed parts. Over-detecting is
            // safe: an unused helper is DCE'd by `wasm-opt`; under-detecting trapped.
            ResolvedExpr::InterpolatedStr(parts) => parts
                .iter()
                .any(|p| matches!(p, ResolvedStrPart::Parsed(inner) if walk(&inner.node))),
            _ => false,
        }
    }
    for fd in fn_defs {
        let ResolvedFnBody::Block(stmts) = fd.body.as_ref();
        for stmt in stmts {
            let e = match stmt {
                ResolvedStmt::Binding { value: e, .. } | ResolvedStmt::Expr(e) => &e.node,
            };
            if walk(e) {
                return true;
            }
        }
    }
    false
}

/// `__rt_list_string_cons(head, tail) -> list`. Lets the JS host
/// build a `(ref null $list_String)` from outside without going
/// through user code; used by the host bridge that satisfies
/// `request_headers_load`.
fn emit_list_string_cons(registry: &TypeRegistry) -> Result<wasm_encoder::Function, WasmGcError> {
    let list_idx = registry
        .list_type_idx("List<String>")
        .ok_or(WasmGcError::Validation(
            "list_cons helper requires List<String> slot".into(),
        ))?;
    let mut f = wasm_encoder::Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::LocalGet(1));
    crate::codegen::wasm_gc::lists::push_len_unknown(&mut f);
    f.instruction(&Instruction::StructNew(list_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Wasm-owned value factory exports. Effect imports that return
/// structured GC refs (`Option<String>`, records, `Result<T,E>`) can't
/// be implemented in JS directly because JS has no API to construct a
/// wasm-gc struct/variant. Instead, the binary exports per-type
/// constructor helpers; the host calls them and gets back a wasm-owned
/// ref it can hand straight to the importing code.
///
/// This is the same per-instantiation pattern as `__rt_string_from_lm`
/// and the per-(K,V) Map probes — pre-1.0 we ship one helper pair per
/// concrete result shape that needs it. Generic factories aren't worth the
/// slot churn: the registry allocates only the shapes reached by this module,
/// including the uniform `Result<Unit,String>` terminal control/output family.
#[derive(Default)]
struct FactoryExports {
    /// `__rt_option_string_some(s)` / `__rt_option_string_none()` —
    /// emitted when `Env.get` or `Terminal.readKey` is registered.
    opt_string_some: Option<FactorySlot>,
    opt_string_none: Option<FactorySlot>,
    /// `Terminal.readKey` host/replay builders for
    /// `Result<Option<String>, String>`.
    result_option_string_string_ok: Option<FactorySlot>,
    result_option_string_string_err: Option<FactorySlot>,
    /// `__rt_record_terminal_size_make(width, height)` — emitted when
    /// `Terminal.size` is registered.
    terminal_size_make: Option<FactorySlot>,
    /// `Terminal.size` host/replay builders for
    /// `Result<Terminal.Size, String>`.
    result_terminal_size_string_ok: Option<FactorySlot>,
    result_terminal_size_string_err: Option<FactorySlot>,
    /// `__rt_result_string_string_ok(s)` / `_err(s)` — emitted when
    /// `Console.readLine` (or any host effect that reports back a
    /// `Result<String, String>`, e.g. `Disk.readText`) is registered.
    result_string_string_ok: Option<FactorySlot>,
    result_string_string_err: Option<FactorySlot>,
    /// `Disk.size` host/replay builders for `Result<Int, String>`.
    result_int_string_ok: Option<FactorySlot>,
    result_int_string_err: Option<FactorySlot>,
    /// `__rt_result_unit_string_ok()` / `_err(s)` — emitted when any
    /// effect with a `Result<Unit, String>` return shape is registered
    /// (e.g. `Disk.writeText`, `Disk.delete`, `Tcp.close`).
    result_unit_string_ok: Option<FactorySlot>,
    result_unit_string_err: Option<FactorySlot>,
    /// `__rt_result_list_string_string_ok(list)` / `_err(s)` — emitted
    /// when an effect returning `Result<List<String>, String>` is
    /// registered (e.g. `Disk.listDir`).
    result_list_string_string_ok: Option<FactorySlot>,
    result_list_string_string_err: Option<FactorySlot>,
    /// `Tcp.poll` host/replay builders for `Result<List<Int>, String>`.
    result_list_int_string_ok: Option<FactorySlot>,
    result_list_int_string_err: Option<FactorySlot>,
    /// `__rt_list_string_cons(head, tail) -> List<String>` /
    /// `__rt_list_string_nil() -> List<String>` — emitted when the
    /// host has to materialise a `List<String>` from the outside (the
    /// only case so far is `Disk.listDir`'s success arm).
    list_string_cons: Option<FactorySlot>,
    list_string_nil: Option<FactorySlot>,
    /// Byte-clean TCP host-return builders for the nominal
    /// `Result<Bytes, String>` shape. The host still assembles the
    /// private `List<Int>` carrier before the Ok factory wraps it.
    result_bytes_string_ok: Option<FactorySlot>,
    result_bytes_string_err: Option<FactorySlot>,
    list_int_cons: Option<FactorySlot>,
    list_int_nil: Option<FactorySlot>,
    /// `Wait.poll` host/replay builders, over the key type this program keys
    /// its waits by. They are a separate family from the `List<Int>` pair
    /// above because the socket poll stays keyed by whole numbers while the
    /// wait is keyed by whatever the program chose; when the program chose
    /// `Int` the two families have identical bodies and different names.
    wait_keys_cons: Option<FactorySlot>,
    wait_keys_nil: Option<FactorySlot>,
    /// Read the key in one bucket of the wait set. A primitive key travels
    /// boxed inside the map and a key of the program's own type does not, so
    /// the guest does the reading and the host asks for a bucket, whatever
    /// the key's shape.
    wait_set_key_at: Option<FactorySlot>,
    result_wait_keys_string_ok: Option<FactorySlot>,
    result_wait_keys_string_err: Option<FactorySlot>,
    /// When Bytes is proof-packed, the host-facing Ok factory still accepts
    /// the private `List<Int>` it historically received and calls this bridge
    /// before storing the Result payload.
    bytes_pack_fn: Option<u32>,
    /// `__rt_record_tcp_connection_make(id, host, port)` — emitted
    /// when any `Tcp.*` effect is registered. The host hands the
    /// resulting record back as a Connection handle; subsequent
    /// `Tcp.writeLine / readLine / close` calls extract the `id`
    /// field on the host side to look up the underlying socket.
    tcp_connection_make: Option<FactorySlot>,
    /// `__rt_tcp_connection_id(c) -> String` — getter the host uses
    /// to recover the socket-pool key when dispatching writeLine /
    /// readLine / close.
    tcp_connection_id: Option<FactorySlot>,
    /// Resource-token getters for the opaque reactor handles. JavaScript
    /// cannot inspect WebAssembly GC records directly, so every consuming
    /// host operation needs the same explicit bridge as Tcp.Connection.
    tcp_dial_id: Option<FactorySlot>,
    tcp_listener_id: Option<FactorySlot>,
    /// `__rt_tcp_socket_kind(socket) -> i32` — nominal discriminator
    /// for the three `Tcp.Socket` variants. The host cannot infer this
    /// from structural field shapes because `Tcp.Dial` and
    /// `Tcp.Listener` deliberately have the same opaque representation.
    tcp_socket_kind: Option<FactorySlot>,
    /// JS-facing probes for the native `Map<Int, Tcp.Socket>` passed to
    /// `Tcp.poll`. GC structs/arrays are opaque to JavaScript, so the raw
    /// host ABI must expose the occupied table slots explicitly.
    tcp_poll_capacity: Option<FactorySlot>,
    tcp_poll_key_at: Option<FactorySlot>,
    tcp_poll_socket_at: Option<FactorySlot>,
    /// One stable host token for any `Tcp.Socket` variant. Listener and Dial
    /// resources and Connection records all carry their token in field 0.
    tcp_socket_id: Option<FactorySlot>,
    /// `__rt_wait_item_kind(item) -> i32` — nominal discriminator for the two
    /// `Wait.Item` variants, `0` for `Socket` and `1` for `Job`
    /// (jasisz/aver#1329). The host splits one wait set into the sockets it
    /// polls and the job keys that are ready by construction, and it cannot
    /// tell the two apart from field shapes: both carry one reference.
    wait_item_kind: Option<FactorySlot>,
    /// Resource/result builders for the reactor lifecycle operations.
    result_tcp_dial_string_ok: Option<FactorySlot>,
    result_tcp_dial_string_err: Option<FactorySlot>,
    result_tcp_listener_string_ok: Option<FactorySlot>,
    result_tcp_listener_string_err: Option<FactorySlot>,
    result_option_tcp_connection_string_some: Option<FactorySlot>,
    result_option_tcp_connection_string_none: Option<FactorySlot>,
    result_option_tcp_connection_string_err: Option<FactorySlot>,
    /// `Result<Option<Bytes>, String>` builders for `Tcp.readNow`: the host
    /// materialises the `Bytes` through the ordinary
    /// `__rt_result_bytes_string_ok` path and lifts the payload here.
    result_option_bytes_string_some: Option<FactorySlot>,
    result_option_bytes_string_none: Option<FactorySlot>,
    result_option_bytes_string_err: Option<FactorySlot>,
    /// `__rt_result_tcp_connection_string_ok(c)` /
    /// `__rt_result_tcp_connection_string_err(e)` — emitted when
    /// `Tcp.connect` is registered.
    result_tcp_connection_string_ok: Option<FactorySlot>,
    result_tcp_connection_string_err: Option<FactorySlot>,
    /// `__rt_record_http_response_make(status, body, headers)` — emitted
    /// when any `Http.*` verb effect is registered.
    http_response_make: Option<FactorySlot>,
    /// `__rt_result_http_response_string_ok(r)` /
    /// `__rt_result_http_response_string_err(e)` — same gate.
    result_http_response_string_ok: Option<FactorySlot>,
    result_http_response_string_err: Option<FactorySlot>,
    /// `__rt_map_string_list_string_empty()` — empty headers map for
    /// the host to attach to its synthesised Http.Response refs.
    map_string_list_string_empty: Option<FactorySlot>,
}

#[derive(Clone, Copy)]
struct FactorySlot {
    type_idx: u32,
    fn_idx: u32,
}

fn allocate_factory_resource_id(
    types: &mut TypeSection,
    next_type_idx: &mut u32,
    next_fn_idx: &mut u32,
    registry: &TypeRegistry,
    resource: &str,
    slot: &mut Option<FactorySlot>,
) -> Result<(), WasmGcError> {
    let resource_idx = registry
        .record_type_idx(resource)
        .ok_or_else(|| WasmGcError::Validation(format!("getter requires {resource}")))?;
    let string_idx = registry
        .string_array_type_idx
        .ok_or_else(|| WasmGcError::Validation(format!("getter for {resource} requires String")))?;
    types
        .ty()
        .function([ref_null(resource_idx)], [ref_null(string_idx)]);
    *slot = Some(FactorySlot {
        type_idx: *next_type_idx,
        fn_idx: *next_fn_idx,
    });
    *next_type_idx += 1;
    *next_fn_idx += 1;
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn allocate_resource_result_factories(
    types: &mut TypeSection,
    next_type_idx: &mut u32,
    next_fn_idx: &mut u32,
    registry: &TypeRegistry,
    resource: &str,
    result: &str,
    ok_slot: &mut Option<FactorySlot>,
    err_slot: &mut Option<FactorySlot>,
) -> Result<(), WasmGcError> {
    let resource_idx = registry
        .record_type_idx(resource)
        .ok_or_else(|| WasmGcError::Validation(format!("factory requires {resource}")))?;
    let result_idx = registry
        .result_type_idx(result)
        .ok_or_else(|| WasmGcError::Validation(format!("factory requires {result}")))?;
    let string_idx = registry
        .string_array_type_idx
        .ok_or_else(|| WasmGcError::Validation(format!("factory for {result} requires String")))?;
    let result_ref = ref_null(result_idx);
    // The resource records are one opaque String token. The Ok helper accepts
    // that token and constructs both the resource and its Result wrapper.
    types.ty().function([ref_null(string_idx)], [result_ref]);
    *ok_slot = Some(FactorySlot {
        type_idx: *next_type_idx,
        fn_idx: *next_fn_idx,
    });
    *next_type_idx += 1;
    *next_fn_idx += 1;
    types.ty().function([ref_null(string_idx)], [result_ref]);
    *err_slot = Some(FactorySlot {
        type_idx: *next_type_idx,
        fn_idx: *next_fn_idx,
    });
    *next_type_idx += 1;
    *next_fn_idx += 1;
    let _ = resource_idx;
    Ok(())
}

/// Slot allocation for a `Result<T, String>` ok/err factory pair. Every
/// such pair shares the same allocation shape — one type + fn slot for
/// `Ok(payload) -> Result`, one for `Err(String) -> Result` — even where
/// the emitted body isn't uniform enough to share an emitter (e.g. the
/// `Unit` and `Bytes` Ok arms). Order matches the historical per-pair
/// inline blocks exactly: Ok slot first, then Err slot.
#[allow(clippy::too_many_arguments)]
fn allocate_result_pair(
    types: &mut TypeSection,
    next_type_idx: &mut u32,
    next_fn_idx: &mut u32,
    ok_params: &[ValType],
    err_params: &[ValType],
    result_ref: ValType,
    ok_slot: &mut Option<FactorySlot>,
    err_slot: &mut Option<FactorySlot>,
) {
    types.ty().function(ok_params.iter().copied(), [result_ref]);
    *ok_slot = Some(FactorySlot {
        type_idx: *next_type_idx,
        fn_idx: *next_fn_idx,
    });
    *next_type_idx += 1;
    *next_fn_idx += 1;

    types
        .ty()
        .function(err_params.iter().copied(), [result_ref]);
    *err_slot = Some(FactorySlot {
        type_idx: *next_type_idx,
        fn_idx: *next_fn_idx,
    });
    *next_type_idx += 1;
    *next_fn_idx += 1;
}

/// `external_wait` is true for the target whose host is handed the wait set
/// and builds the answer: it gets the wait's own family of factories, named
/// from the program's key type. On every other target the wait reaches its
/// host another way, and it answers through the socket poll's family exactly
/// as it did before the key was a choice.
fn allocate_factory_exports(
    types: &mut TypeSection,
    next_type_idx: &mut u32,
    next_fn_idx: &mut u32,
    registry: &TypeRegistry,
    effect_registry: &EffectRegistry,
    bytes_pack_fn: Option<u32>,
    external_wait: bool,
) -> Result<FactoryExports, WasmGcError> {
    let mut fx = FactoryExports {
        bytes_pack_fn,
        ..FactoryExports::default()
    };

    let needs_option_string = effect_registry
        .iter()
        .any(|e| matches!(e, EffectName::EnvGet | EffectName::TerminalReadKey));
    let needs_result_option_string = effect_registry
        .iter()
        .any(|e| e == EffectName::TerminalReadKey);

    // Direct Option<String> factories — both Env.get and Terminal.readKey's
    // nested result need the host to materialise the canonical guest wrapper.
    if needs_option_string {
        let opt_idx = registry
            .option_type_idx("Option<String>")
            .ok_or(WasmGcError::Validation(
                "Option<String>-returning effect requires its registry slot".into(),
            ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Option<String>-returning effect requires the String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let opt_ref = ref_null(opt_idx);

        types.ty().function([s_ref], [opt_ref]);
        fx.opt_string_some = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        types.ty().function([], [opt_ref]);
        fx.opt_string_none = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }

    // Only Terminal.readKey wraps Option<String> in Result<_, String>.
    if needs_result_option_string {
        let opt_idx = registry
            .option_type_idx("Option<String>")
            .expect("checked while allocating direct Option<String> factories");
        let s_idx = registry
            .string_array_type_idx
            .expect("checked while allocating direct Option<String> factories");
        let result_idx = registry
            .result_type_idx("Result<Option<String>,String>")
            .ok_or(WasmGcError::Validation(
                "Terminal.readKey factory requires Result<Option<String>,String> slot".into(),
            ))?;
        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[ref_null(opt_idx)],
            &[ref_null(s_idx)],
            ref_null(result_idx),
            &mut fx.result_option_string_string_ok,
            &mut fx.result_option_string_string_err,
        );
    }

    // Terminal.Size record factory — driven by `Terminal.size`.
    if effect_registry
        .iter()
        .any(|e| e == EffectName::TerminalSize)
    {
        let rec_idx = registry
            .record_type_idx("Terminal.Size")
            .ok_or(WasmGcError::Validation(
                "Terminal.size factory requires Terminal.Size record slot".into(),
            ))?;
        let rec_ref = ref_null(rec_idx);
        types.ty().function([ValType::I64, ValType::I64], [rec_ref]);
        fx.terminal_size_make = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        let result_idx = registry
            .result_type_idx("Result<Terminal.Size,String>")
            .ok_or(WasmGcError::Validation(
                "Terminal.size factory requires Result<Terminal.Size,String> slot".into(),
            ))?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Terminal.size Result factory requires String slot".into(),
            ))?;
        let result_ref = ref_null(result_idx);
        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[rec_ref],
            &[ref_null(string_idx)],
            result_ref,
            &mut fx.result_terminal_size_string_ok,
            &mut fx.result_terminal_size_string_err,
        );
    }

    // Result<String,String> factories — driven by any effect whose
    // host impl yields back a `Result<String, String>`.
    let needs_result_string_string = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::ConsoleReadLine
                | EffectName::DiskReadText
                | EffectName::DiskReadBytes
                | EffectName::TcpPeerAddress
                | EffectName::TcpReadLine
                | EffectName::TcpSend
        )
    });
    if needs_result_string_string {
        let res_idx =
            registry
                .result_type_idx("Result<String,String>")
                .ok_or(WasmGcError::Validation(
                    "Result<String,String> factory required but slot not registered".into(),
                ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Result<String,String> factory requires String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let res_ref = ref_null(res_idx);

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[s_ref],
            &[s_ref],
            res_ref,
            &mut fx.result_string_string_ok,
            &mut fx.result_string_string_err,
        );
    }

    if effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::DiskSize | EffectName::RandomInt | EffectName::TcpWriteNow
        )
    }) {
        let result_idx =
            registry
                .result_type_idx("Result<Int,String>")
                .ok_or(WasmGcError::Validation(
                    "Result<Int,String> effect factory requires its registered slot".into(),
                ))?;
        let int_idx = registry.aint_struct_idx.ok_or(WasmGcError::Validation(
            "Result<Int,String> effect factory requires AverInt slot".into(),
        ))?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Result<Int,String> effect factory requires String slot".into(),
            ))?;
        let result_ref = ref_null(result_idx);
        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[ref_null(int_idx)],
            &[ref_null(string_idx)],
            result_ref,
            &mut fx.result_int_string_ok,
            &mut fx.result_int_string_err,
        );
    }

    // Result<Unit, String> factories — Disk.{writeText, appendText,
    // delete, deleteDir, makeDir, sync}, Tcp.{writeLine, writeBytes, close, ping},
    // Env.set, Time.sleep, and the terminal output/control effects all yield
    // this shape.
    // Tcp.send is ephemeral (Phase 4.7+ pass 4) — its body returns
    // Result<String,String> directly and never materialises a
    // Result<Unit,String>, so it's not in the union.
    let needs_result_unit_string = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::DiskWriteText
                | EffectName::DiskAppendText
                | EffectName::DiskWriteBytes
                | EffectName::DiskAppendBytes
                | EffectName::DiskDelete
                | EffectName::DiskDeleteDir
                | EffectName::DiskMakeDir
                | EffectName::DiskSync
                | EffectName::TcpWriteLine
                | EffectName::TcpWriteBytes
                | EffectName::TcpClose
                | EffectName::TcpCloseDial
                | EffectName::TcpCloseListener
                | EffectName::TcpPing
                | EffectName::EnvSet
                | EffectName::TimeSleep
                | EffectName::TerminalEnableRawMode
                | EffectName::TerminalDisableRawMode
                | EffectName::TerminalClear
                | EffectName::TerminalMoveTo
                | EffectName::TerminalPrint
                | EffectName::TerminalSetColor
                | EffectName::TerminalResetColor
                | EffectName::TerminalHideCursor
                | EffectName::TerminalShowCursor
                | EffectName::TerminalFlush
        )
    });
    if needs_result_unit_string {
        let res_idx =
            registry
                .result_type_idx("Result<Unit,String>")
                .ok_or(WasmGcError::Validation(
                    "Result<Unit,String> factory required but slot not registered".into(),
                ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Result<Unit,String> factory requires String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let res_ref = ref_null(res_idx);

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[],
            &[s_ref],
            res_ref,
            &mut fx.result_unit_string_ok,
            &mut fx.result_unit_string_err,
        );
    }

    // Tcp.Connection record + Result<Tcp.Connection, String> — driven
    // by the pool-side Tcp.* effects (connect returns one; writeLine /
    // readLine / close consume one). Tcp.send and Tcp.ping are
    // ephemeral (Phase 4.7+ pass 4 + pass 5): neither materialises a
    // `Tcp.Connection` nor calls `__rt_tcp_connect`, so they don't
    // need the record/result slots.
    let needs_tcp_connection = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::TcpConnect
                | EffectName::TcpDialled
                | EffectName::TcpAccept
                | EffectName::TcpPeerAddress
                | EffectName::TcpWriteLine
                | EffectName::TcpWriteBytes
                | EffectName::TcpWriteNow
                | EffectName::TcpReadLine
                | EffectName::TcpReadBytes
                | EffectName::TcpReadSome
                | EffectName::TcpReadNow
                | EffectName::TcpPoll
                | EffectName::TcpClose
        )
    });
    if needs_tcp_connection {
        let rec_idx = registry
            .record_type_idx("Tcp.Connection")
            .ok_or(WasmGcError::Validation(
                "Tcp.connect factory requires Tcp.Connection record slot".into(),
            ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.connect factory requires String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let rec_ref = ref_null(rec_idx);

        types.ty().function([s_ref, s_ref, ValType::I64], [rec_ref]);
        fx.tcp_connection_make = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        types.ty().function([rec_ref], [s_ref]);
        fx.tcp_connection_id = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }
    let needs_tcp_dial = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::TcpBeginConnect | EffectName::TcpDialled | EffectName::TcpCloseDial
        )
    });
    if needs_tcp_dial {
        allocate_factory_resource_id(
            types,
            next_type_idx,
            next_fn_idx,
            registry,
            "Tcp.Dial",
            &mut fx.tcp_dial_id,
        )?;
    }
    let needs_tcp_listener = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::TcpListen | EffectName::TcpAccept | EffectName::TcpCloseListener
        )
    });
    if needs_tcp_listener {
        allocate_factory_resource_id(
            types,
            next_type_idx,
            next_fn_idx,
            registry,
            "Tcp.Listener",
            &mut fx.tcp_listener_id,
        )?;
    }
    // The one wait of a turn watches the same sockets `Tcp.poll` does, so it
    // needs the same two socket probes. It does not need the `Map<Int,
    // Tcp.Socket>` accessors: its own map is a `Map<Int, Wait.Item>`, and a
    // program that only ever waits has no socket map at all.
    let polls_sockets = effect_registry
        .iter()
        .any(|e| e == EffectName::TcpPoll || e == EffectName::WaitPoll);
    if polls_sockets {
        let root_idx = registry
            .sum_root_type_idx("Tcp.Socket")
            .ok_or(WasmGcError::Validation(
                "Tcp.poll requires the Tcp.Socket sum slot".into(),
            ))?;
        for variant in ["Listening", "Dialing", "Connected", "Sending"] {
            registry
                .variant_in("Tcp.Socket", variant)
                .or_else(|| registry.variant_in("Socket", variant))
                .ok_or_else(|| {
                    WasmGcError::Validation(format!(
                        "Tcp.poll requires the Tcp.Socket.{variant} variant slot"
                    ))
                })?;
        }
        types.ty().function([ref_null(root_idx)], [ValType::I32]);
        fx.tcp_socket_kind = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        if effect_registry.iter().any(|e| e == EffectName::TcpPoll) {
            let map = registry
                .map_slots("Map<Int,Tcp.Socket>")
                .ok_or(WasmGcError::Validation(
                    "Tcp.poll requires the Map<Int, Tcp.Socket> slots".into(),
                ))?;
            // The keys this poll reads are `Int`s, boxed exactly when the
            // registry boxes `Int` keys; the box slot must then be there.
            if registry.int_keys_boxed {
                registry
                    .primitive_key_box
                    .get("Int")
                    .ok_or(WasmGcError::Validation(
                        "Tcp.poll requires the boxed Int map-key slot".into(),
                    ))?;
            }
            let map_ref = ref_null(map.map);
            let int_ref = registry
                .aint_struct_idx
                .map(ref_null)
                .unwrap_or(ValType::I64);

            types.ty().function([map_ref], [ValType::I32]);
            fx.tcp_poll_capacity = Some(FactorySlot {
                type_idx: *next_type_idx,
                fn_idx: *next_fn_idx,
            });
            *next_type_idx += 1;
            *next_fn_idx += 1;

            types.ty().function([map_ref, ValType::I32], [int_ref]);
            fx.tcp_poll_key_at = Some(FactorySlot {
                type_idx: *next_type_idx,
                fn_idx: *next_fn_idx,
            });
            *next_type_idx += 1;
            *next_fn_idx += 1;

            types
                .ty()
                .function([map_ref, ValType::I32], [ref_null(root_idx)]);
            fx.tcp_poll_socket_at = Some(FactorySlot {
                type_idx: *next_type_idx,
                fn_idx: *next_fn_idx,
            });
            *next_type_idx += 1;
            *next_fn_idx += 1;
        }

        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.poll socket IDs require the String slot".into(),
            ))?;
        types
            .ty()
            .function([ref_null(root_idx)], [ref_null(string_idx)]);
        fx.tcp_socket_id = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }
    if effect_registry.iter().any(|e| e == EffectName::WaitPoll) {
        let root_idx = registry
            .sum_root_type_idx("Wait.Item")
            .ok_or(WasmGcError::Validation(
                "Wait.poll requires the Wait.Item sum slot".into(),
            ))?;
        for variant in ["Socket", "Job"] {
            registry
                .variant_in("Wait.Item", variant)
                .or_else(|| registry.variant_in("Item", variant))
                .ok_or_else(|| {
                    WasmGcError::Validation(format!(
                        "Wait.poll requires the Wait.Item.{variant} variant slot"
                    ))
                })?;
        }
        types.ty().function([ref_null(root_idx)], [ValType::I32]);
        fx.wait_item_kind = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }
    if effect_registry
        .iter()
        .any(|e| e == EffectName::TcpBeginConnect)
    {
        allocate_resource_result_factories(
            types,
            next_type_idx,
            next_fn_idx,
            registry,
            "Tcp.Dial",
            "Result<Tcp.Dial,String>",
            &mut fx.result_tcp_dial_string_ok,
            &mut fx.result_tcp_dial_string_err,
        )?;
    }
    if effect_registry.iter().any(|e| e == EffectName::TcpListen) {
        allocate_resource_result_factories(
            types,
            next_type_idx,
            next_fn_idx,
            registry,
            "Tcp.Listener",
            "Result<Tcp.Listener,String>",
            &mut fx.result_tcp_listener_string_ok,
            &mut fx.result_tcp_listener_string_err,
        )?;
    }
    if effect_registry
        .iter()
        .any(|e| matches!(e, EffectName::TcpDialled | EffectName::TcpAccept))
    {
        let conn_idx =
            registry
                .record_type_idx("Tcp.Connection")
                .ok_or(WasmGcError::Validation(
                    "Tcp.dialled/accept factories require Tcp.Connection".into(),
                ))?;
        let option_idx =
            registry
                .option_type_idx("Option<Tcp.Connection>")
                .ok_or(WasmGcError::Validation(
                    "Tcp.dialled/accept factories require Option<Tcp.Connection>".into(),
                ))?;
        let result_idx = registry
            .result_type_idx("Result<Option<Tcp.Connection>,String>")
            .ok_or(WasmGcError::Validation(
                "Tcp.dialled/accept factories require Result<Option<Tcp.Connection>,String>".into(),
            ))?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.dialled/accept factories require String".into(),
            ))?;
        let conn_ref = ref_null(conn_idx);
        let result_ref = ref_null(result_idx);
        types.ty().function([conn_ref], [result_ref]);
        fx.result_option_tcp_connection_string_some = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
        types.ty().function([], [result_ref]);
        fx.result_option_tcp_connection_string_none = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
        let _ = option_idx;
        types.ty().function([ref_null(string_idx)], [result_ref]);
        fx.result_option_tcp_connection_string_err = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }
    if effect_registry.iter().any(|e| e == EffectName::TcpReadNow) {
        let bytes_idx = registry
            .packed_sequence("Bytes")
            .map(|packed| packed.type_idx)
            .or_else(|| registry.record_type_idx("Bytes"))
            .ok_or(WasmGcError::Validation(
                "Tcp.readNow factories require Bytes".into(),
            ))?;
        let result_idx = registry
            .result_type_idx("Result<Option<Bytes>,String>")
            .ok_or(WasmGcError::Validation(
                "Tcp.readNow factories require Result<Option<Bytes>,String>".into(),
            ))?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.readNow factories require String".into(),
            ))?;
        let result_ref = ref_null(result_idx);
        types.ty().function([ref_null(bytes_idx)], [result_ref]);
        fx.result_option_bytes_string_some = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
        types.ty().function([], [result_ref]);
        fx.result_option_bytes_string_none = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
        types.ty().function([ref_null(string_idx)], [result_ref]);
        fx.result_option_bytes_string_err = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }
    // `Result<Tcp.Connection, String>` factories — only Tcp.connect's
    // emit body materialises this shape (the pool-allocate Ok arm + the
    // dial-failure Err arms). Tcp.send / Tcp.ping went ephemeral in
    // Phase 4.7+ (passes 4 / 5) and no longer route through it.
    if effect_registry
        .iter()
        .any(|e| matches!(e, EffectName::TcpConnect))
    {
        let res_idx = registry
            .result_type_idx("Result<Tcp.Connection,String>")
            .ok_or(WasmGcError::Validation(
                "Tcp.connect requires Result<Tcp.Connection,String> slot".into(),
            ))?;
        let rec_idx = registry
            .record_type_idx("Tcp.Connection")
            .ok_or(WasmGcError::Validation(
                "Tcp.connect requires Tcp.Connection record slot".into(),
            ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.connect requires String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let rec_ref = ref_null(rec_idx);
        let res_ref = ref_null(res_idx);

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[rec_ref],
            &[s_ref],
            res_ref,
            &mut fx.result_tcp_connection_string_ok,
            &mut fx.result_tcp_connection_string_err,
        );
    }

    // HTTP response factories — driven by any verb effect.
    let needs_http_response = effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::HttpGet
                | EffectName::HttpHead
                | EffectName::HttpDelete
                | EffectName::HttpPost
                | EffectName::HttpPut
                | EffectName::HttpPatch
        )
    });
    if needs_http_response {
        let res_idx = registry
            .result_type_idx("Result<Http.Response,String>")
            .ok_or(WasmGcError::Validation(
                "Http.* requires Result<Http.Response,String> slot".into(),
            ))?;
        let rec_idx = registry
            .record_type_idx("Http.Response")
            .ok_or(WasmGcError::Validation(
                "Http.* requires Http.Response record slot".into(),
            ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Http.* requires String slot".into(),
            ))?;
        let map_slots =
            registry
                .map_slots("Map<String,List<String>>")
                .ok_or(WasmGcError::Validation(
                    "Http.* requires Map<String,List<String>> slot".into(),
                ))?;
        let s_ref = ref_null(s_idx);
        let rec_ref = ref_null(rec_idx);
        let res_ref = ref_null(res_idx);
        let map_ref = ref_null(map_slots.map);
        let keys_ref = ref_null(map_slots.keys_array);
        let values_ref = ref_null(map_slots.values_array);
        let _ = (keys_ref, values_ref);

        types
            .ty()
            .function([ValType::I64, s_ref, map_ref], [rec_ref]);
        fx.http_response_make = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[rec_ref],
            &[s_ref],
            res_ref,
            &mut fx.result_http_response_string_ok,
            &mut fx.result_http_response_string_err,
        );

        types.ty().function([], [map_ref]);
        fx.map_string_list_string_empty = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }

    // Result<List<String>, String> + List<String> builders — driven by
    // `Disk.listDir`.
    let needs_list_string_pair = effect_registry
        .iter()
        .any(|e| matches!(e, EffectName::DiskListDir));
    if needs_list_string_pair {
        let res_idx = registry
            .result_type_idx("Result<List<String>,String>")
            .ok_or(WasmGcError::Validation(
                "Result<List<String>,String> factory required but slot not registered".into(),
            ))?;
        let list_idx = registry
            .list_type_idx("List<String>")
            .ok_or(WasmGcError::Validation(
                "Result<List<String>,String> factory requires List<String> slot".into(),
            ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Result<List<String>,String> factory requires String slot".into(),
            ))?;
        let s_ref = ref_null(s_idx);
        let list_ref = ref_null(list_idx);
        let res_ref = ref_null(res_idx);

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[list_ref],
            &[s_ref],
            res_ref,
            &mut fx.result_list_string_string_ok,
            &mut fx.result_list_string_string_err,
        );

        types.ty().function([s_ref, list_ref], [list_ref]);
        fx.list_string_cons = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        types.ty().function([], [list_ref]);
        fx.list_string_nil = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }

    // Result<Bytes, String> + Bytes' private List<Int> carrier builders —
    // shared by the byte-clean TCP and Disk effects.
    if effect_registry.iter().any(|e| {
        matches!(
            e,
            EffectName::TcpSendBytes
                | EffectName::TcpReadBytes
                | EffectName::TcpReadSome
                | EffectName::TcpReadNow
                | EffectName::DiskReadBytes
                | EffectName::DiskReadBytesAt
        )
    }) {
        let res_idx =
            registry
                .result_type_idx("Result<Bytes,String>")
                .ok_or(WasmGcError::Validation(
                    "byte-clean TCP factory requires Result<Bytes,String> slot".into(),
                ))?;
        let _bytes_idx = registry
            .packed_sequence("Bytes")
            .map(|packed| packed.type_idx)
            .or_else(|| registry.record_type_idx("Bytes"))
            .ok_or(WasmGcError::Validation(
                "byte-clean TCP factory requires Bytes slot".into(),
            ))?;
        let list_idx = registry
            .list_type_idx("List<Int>")
            .ok_or(WasmGcError::Validation(
                "byte-clean TCP factory requires List<Int> slot".into(),
            ))?;
        let int_idx = registry.aint_struct_idx.ok_or(WasmGcError::Validation(
            "byte-clean TCP factory requires the AverInt slot".into(),
        ))?;
        let s_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "byte-clean TCP factory requires String slot".into(),
            ))?;
        let res_ref = ref_null(res_idx);
        let list_ref = ref_null(list_idx);
        let int_ref = ref_null(int_idx);
        let s_ref = ref_null(s_idx);

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[list_ref],
            &[s_ref],
            res_ref,
            &mut fx.result_bytes_string_ok,
            &mut fx.result_bytes_string_err,
        );

        types.ty().function([int_ref, list_ref], [list_ref]);
        fx.list_int_cons = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        types.ty().function([], [list_ref]);
        fx.list_int_nil = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;
    }

    // The socket poll answers `Result<List<Int>, String>`: its keys are the
    // caller's `Map<Int, Tcp.Socket>` keys and stay whole numbers. A wait no
    // external host walks answers through this same family, which is where it
    // answered before the key was a choice.
    if effect_registry.iter().any(|e| e == EffectName::TcpPoll)
        || (!external_wait && effect_registry.iter().any(|e| e == EffectName::WaitPoll))
    {
        let result_idx =
            registry
                .result_type_idx("Result<List<Int>,String>")
                .ok_or(WasmGcError::Validation(
                    "Tcp.poll factory requires Result<List<Int>,String> slot".into(),
                ))?;
        let list_idx = registry
            .list_type_idx("List<Int>")
            .ok_or(WasmGcError::Validation(
                "Tcp.poll factory requires List<Int> slot".into(),
            ))?;
        let int_idx = registry.aint_struct_idx.ok_or(WasmGcError::Validation(
            "Tcp.poll factory requires the AverInt slot".into(),
        ))?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Tcp.poll factory requires String slot".into(),
            ))?;
        let result_ref = ref_null(result_idx);
        let list_ref = ref_null(list_idx);
        let int_ref = ref_null(int_idx);
        let string_ref = ref_null(string_idx);

        // List<Int> builders are shared with byte-returning effects. Reserve
        // them before the poll Result factories when poll is their sole
        // consumer, matching the common factory body/func-section order.
        if fx.list_int_cons.is_none() {
            types.ty().function([int_ref, list_ref], [list_ref]);
            fx.list_int_cons = Some(FactorySlot {
                type_idx: *next_type_idx,
                fn_idx: *next_fn_idx,
            });
            *next_type_idx += 1;
            *next_fn_idx += 1;

            types.ty().function([], [list_ref]);
            fx.list_int_nil = Some(FactorySlot {
                type_idx: *next_type_idx,
                fn_idx: *next_fn_idx,
            });
            *next_type_idx += 1;
            *next_fn_idx += 1;
        }

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[list_ref],
            &[string_ref],
            result_ref,
            &mut fx.result_list_int_string_ok,
            &mut fx.result_list_int_string_err,
        );
    }

    // The one wait of a turn answers `Result<List<K>, String>` for whatever
    // key this program keys its waits by. `Int` is one such K, so a program
    // that never chose another gets a family whose bodies match the socket
    // poll's and whose names say which door they belong to.
    if external_wait && effect_registry.iter().any(|e| e == EffectName::WaitPoll) {
        let names = registry
            .wait_set_type_names()
            .ok_or(WasmGcError::Validation(
                "Wait.poll factory requires a Map<K,Wait.Item> slot".into(),
            ))?;
        let result_idx = registry.result_type_idx(&names.result).ok_or_else(|| {
            WasmGcError::Validation(format!("Wait.poll factory requires {} slot", names.result))
        })?;
        let list_idx = registry.list_type_idx(&names.list).ok_or_else(|| {
            WasmGcError::Validation(format!("Wait.poll factory requires {} slot", names.list))
        })?;
        let string_idx = registry
            .string_array_type_idx
            .ok_or(WasmGcError::Validation(
                "Wait.poll factory requires String slot".into(),
            ))?;
        let result_ref = ref_null(result_idx);
        let list_ref = ref_null(list_idx);
        let string_ref = ref_null(string_idx);
        // The host puts back exactly the reference the guest handed it and
        // never looks inside, so a key crosses this door as a bare reference
        // whatever its type is. The cons body casts it back to the type its
        // own cell holds, which is a check the engine makes for free on a
        // reference that came out of that very map.
        let key_ref = ValType::Ref(wasm_encoder::RefType::ANYREF);

        types.ty().function([key_ref, list_ref], [list_ref]);
        fx.wait_keys_cons = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        types.ty().function([], [list_ref]);
        fx.wait_keys_nil = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        let map = registry.map_slots(&names.set).ok_or_else(|| {
            WasmGcError::Validation(format!("Wait.poll factory requires {} slot", names.set))
        })?;
        let map_ref = ref_null(map.map);
        // Both accessors answer a bare reference. The host reads a key not at
        // all and an item only through the same shape probes every other door
        // uses, so naming a concrete type here would buy nothing and would
        // bind this door to how one sum happens to be laid out.
        let any_ref = ValType::Ref(wasm_encoder::RefType::ANYREF);

        types.ty().function([map_ref, ValType::I32], [any_ref]);
        fx.wait_set_key_at = Some(FactorySlot {
            type_idx: *next_type_idx,
            fn_idx: *next_fn_idx,
        });
        *next_type_idx += 1;
        *next_fn_idx += 1;

        allocate_result_pair(
            types,
            next_type_idx,
            next_fn_idx,
            &[list_ref],
            &[string_ref],
            result_ref,
            &mut fx.result_wait_keys_string_ok,
            &mut fx.result_wait_keys_string_err,
        );
    }

    Ok(fx)
}

/// The packed `Bytes` array a disk read builds its `Result<Bytes, String>`
/// from directly, with that result struct; `None` when `Bytes` stays the
/// boxed list, which the read hands to the Ok factory instead.
fn packed_bytes_for_reads(registry: &TypeRegistry, result_idx: u32) -> Option<(u32, u32)> {
    registry
        .packed_sequence("Bytes")
        .filter(|packed| packed.layout.element == crate::codegen::proof_lower::PackedIntElement::U8)
        .map(|packed| (packed.type_idx, result_idx))
}

fn ref_null(type_idx: u32) -> ValType {
    ValType::Ref(wasm_encoder::RefType {
        nullable: true,
        heap_type: wasm_encoder::HeapType::Concrete(type_idx),
    })
}

impl FactoryExports {
    fn emit_function_entries(&self, funcs: &mut FunctionSection) {
        for slot in self.iter_slots() {
            funcs.function(slot.type_idx);
        }
    }

    fn emit_exports(&self, exports: &mut ExportSection) {
        if let Some(s) = self.opt_string_some {
            exports.export("__rt_option_string_some", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.opt_string_none {
            exports.export("__rt_option_string_none", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_option_string_string_ok {
            exports.export(
                "__rt_result_option_string_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_string_string_err {
            exports.export(
                "__rt_result_option_string_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.terminal_size_make {
            exports.export("__rt_record_terminal_size_make", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_terminal_size_string_ok {
            exports.export(
                "__rt_result_terminal_size_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_terminal_size_string_err {
            exports.export(
                "__rt_result_terminal_size_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_string_string_ok {
            exports.export("__rt_result_string_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_string_string_err {
            exports.export("__rt_result_string_string_err", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_int_string_ok {
            exports.export("__rt_result_int_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_int_string_err {
            exports.export("__rt_result_int_string_err", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_unit_string_ok {
            exports.export("__rt_result_unit_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_unit_string_err {
            exports.export("__rt_result_unit_string_err", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_list_string_string_ok {
            exports.export(
                "__rt_result_list_string_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_list_string_string_err {
            exports.export(
                "__rt_result_list_string_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_list_int_string_ok {
            exports.export("__rt_result_list_int_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_list_int_string_err {
            exports.export(
                "__rt_result_list_int_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.list_string_cons {
            exports.export("__rt_list_string_cons", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.list_string_nil {
            exports.export("__rt_list_string_nil", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_bytes_string_ok {
            exports.export("__rt_result_bytes_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_bytes_string_err {
            exports.export("__rt_result_bytes_string_err", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.list_int_cons {
            exports.export("__rt_list_int_cons", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.list_int_nil {
            exports.export("__rt_list_int_nil", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.wait_keys_cons {
            exports.export("__rt_wait_keys_cons", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.wait_keys_nil {
            exports.export("__rt_wait_keys_nil", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.wait_set_key_at {
            exports.export("__rt_wait_set_key_at", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_wait_keys_string_ok {
            exports.export("__rt_result_wait_keys_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_wait_keys_string_err {
            exports.export("__rt_result_wait_keys_err", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_connection_make {
            exports.export(
                "__rt_record_tcp_connection_make",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.tcp_connection_id {
            exports.export("__rt_tcp_connection_id", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_dial_id {
            exports.export("__rt_tcp_dial_id", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_listener_id {
            exports.export("__rt_tcp_listener_id", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_socket_kind {
            exports.export("__rt_tcp_socket_kind", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_poll_capacity {
            exports.export("__rt_tcp_poll_capacity", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_poll_key_at {
            exports.export("__rt_tcp_poll_key_at", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_poll_socket_at {
            exports.export("__rt_tcp_poll_socket_at", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.wait_item_kind {
            exports.export("__rt_wait_item_kind", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.tcp_socket_id {
            exports.export("__rt_tcp_socket_id", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_tcp_dial_string_ok {
            exports.export("__rt_result_tcp_dial_string_ok", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_tcp_dial_string_err {
            exports.export(
                "__rt_result_tcp_dial_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_tcp_listener_string_ok {
            exports.export(
                "__rt_result_tcp_listener_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_tcp_listener_string_err {
            exports.export(
                "__rt_result_tcp_listener_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_tcp_connection_string_some {
            exports.export(
                "__rt_result_option_tcp_connection_string_some",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_tcp_connection_string_none {
            exports.export(
                "__rt_result_option_tcp_connection_string_none",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_tcp_connection_string_err {
            exports.export(
                "__rt_result_option_tcp_connection_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_bytes_string_some {
            exports.export(
                "__rt_result_option_bytes_string_some",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_bytes_string_none {
            exports.export(
                "__rt_result_option_bytes_string_none",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_option_bytes_string_err {
            exports.export(
                "__rt_result_option_bytes_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_tcp_connection_string_ok {
            exports.export(
                "__rt_result_tcp_connection_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_tcp_connection_string_err {
            exports.export(
                "__rt_result_tcp_connection_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.http_response_make {
            exports.export("__rt_record_http_response_make", ExportKind::Func, s.fn_idx);
        }
        if let Some(s) = self.result_http_response_string_ok {
            exports.export(
                "__rt_result_http_response_string_ok",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.result_http_response_string_err {
            exports.export(
                "__rt_result_http_response_string_err",
                ExportKind::Func,
                s.fn_idx,
            );
        }
        if let Some(s) = self.map_string_list_string_empty {
            exports.export(
                "__rt_map_string_list_string_empty",
                ExportKind::Func,
                s.fn_idx,
            );
        }
    }

    fn emit_bodies(
        &self,
        codes: &mut CodeSection,
        registry: &TypeRegistry,
        headers_empty: Option<u32>,
    ) -> Result<(), WasmGcError> {
        if self.opt_string_some.is_some() {
            codes.function(&emit_factory_option_string_some(registry)?);
        }
        if self.opt_string_none.is_some() {
            codes.function(&emit_factory_option_string_none(registry)?);
        }
        if self.result_option_string_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<Option<String>,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_option_string_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Option<String>,String>",
                registry
                    .option_type_idx("Option<String>")
                    .expect("checked at allocation"),
            )?);
        }
        if self.terminal_size_make.is_some() {
            codes.function(&emit_factory_terminal_size_make(registry)?);
        }
        if self.result_terminal_size_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<Terminal.Size,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_terminal_size_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Terminal.Size,String>",
                registry
                    .record_type_idx("Terminal.Size")
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_string_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<String,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_string_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<String,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_int_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<Int,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_int_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Int,String>",
                registry.aint_struct_idx.expect("checked at allocation"),
            )?);
        }
        if self.result_unit_string_ok.is_some() {
            codes.function(&emit_factory_result_unit_string_ok(registry)?);
        }
        if self.result_unit_string_err.is_some() {
            codes.function(&emit_factory_result_unit_string_err(registry)?);
        }
        if self.tcp_connection_make.is_some() {
            codes.function(&emit_factory_tcp_connection_make(registry)?);
        }
        if self.tcp_connection_id.is_some() {
            codes.function(&emit_factory_tcp_connection_id(registry)?);
        }
        if self.tcp_dial_id.is_some() {
            codes.function(&emit_factory_tcp_resource_id(registry, "Tcp.Dial")?);
        }
        if self.tcp_listener_id.is_some() {
            codes.function(&emit_factory_tcp_resource_id(registry, "Tcp.Listener")?);
        }
        if self.tcp_socket_kind.is_some() {
            codes.function(&emit_factory_tcp_socket_kind(registry)?);
        }
        if self.tcp_poll_capacity.is_some() {
            codes.function(&emit_factory_tcp_poll_capacity(registry)?);
        }
        if self.tcp_poll_key_at.is_some() {
            codes.function(&emit_factory_tcp_poll_key_at(registry)?);
        }
        if self.tcp_poll_socket_at.is_some() {
            codes.function(&emit_factory_tcp_poll_socket_at(registry)?);
        }
        if self.tcp_socket_id.is_some() {
            codes.function(&emit_factory_tcp_socket_id(registry)?);
        }
        if self.wait_item_kind.is_some() {
            codes.function(&emit_factory_wait_item_kind(registry)?);
        }
        if self.result_tcp_dial_string_ok.is_some() {
            codes.function(&emit_factory_result_resource_string_ok(
                registry,
                "Tcp.Dial",
                "Result<Tcp.Dial,String>",
            )?);
        }
        if self.result_tcp_dial_string_err.is_some() {
            codes.function(&emit_factory_result_resource_string_err(
                registry,
                "Tcp.Dial",
                "Result<Tcp.Dial,String>",
            )?);
        }
        if self.result_tcp_listener_string_ok.is_some() {
            codes.function(&emit_factory_result_resource_string_ok(
                registry,
                "Tcp.Listener",
                "Result<Tcp.Listener,String>",
            )?);
        }
        if self.result_tcp_listener_string_err.is_some() {
            codes.function(&emit_factory_result_resource_string_err(
                registry,
                "Tcp.Listener",
                "Result<Tcp.Listener,String>",
            )?);
        }
        if self.result_option_tcp_connection_string_some.is_some() {
            codes.function(&emit_factory_result_option_tcp_connection_string_some(
                registry,
            )?);
        }
        if self.result_option_tcp_connection_string_none.is_some() {
            codes.function(&emit_factory_result_option_tcp_connection_string_none(
                registry,
            )?);
        }
        if self.result_option_tcp_connection_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Option<Tcp.Connection>,String>",
                registry
                    .option_type_idx("Option<Tcp.Connection>")
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_option_bytes_string_some.is_some() {
            codes.function(&emit_factory_result_option_bytes_string_some(registry)?);
        }
        if self.result_option_bytes_string_none.is_some() {
            codes.function(&emit_factory_result_option_bytes_string_none(registry)?);
        }
        if self.result_option_bytes_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Option<Bytes>,String>",
                registry
                    .option_type_idx("Option<Bytes>")
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_tcp_connection_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<Tcp.Connection,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_tcp_connection_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Tcp.Connection,String>",
                registry
                    .record_type_idx("Tcp.Connection")
                    .expect("checked at allocation"),
            )?);
        }
        if self.http_response_make.is_some() {
            codes.function(&emit_factory_http_response_make(registry)?);
        }
        if self.result_http_response_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<Http.Response,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_http_response_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Http.Response,String>",
                registry
                    .record_type_idx("Http.Response")
                    .expect("checked at allocation"),
            )?);
        }
        if self.map_string_list_string_empty.is_some() {
            codes.function(&emit_factory_map_string_list_string_empty(headers_empty)?);
        }
        if self.result_list_string_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<List<String>,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_list_string_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<List<String>,String>",
                registry
                    .list_type_idx("List<String>")
                    .expect("checked at allocation"),
            )?);
        }
        if self.list_string_cons.is_some() {
            codes.function(&emit_factory_list_string_cons(registry)?);
        }
        if self.list_string_nil.is_some() {
            codes.function(&emit_factory_list_string_nil(registry)?);
        }
        if self.result_bytes_string_ok.is_some() {
            codes.function(&emit_factory_result_bytes_string_ok(
                registry,
                self.bytes_pack_fn,
            )?);
        }
        if self.result_bytes_string_err.is_some() {
            let bytes_idx = registry
                .packed_sequence("Bytes")
                .map(|packed| packed.type_idx)
                .or_else(|| registry.record_type_idx("Bytes"))
                .expect("checked at allocation");
            codes.function(&emit_factory_result_err(
                registry,
                "Result<Bytes,String>",
                bytes_idx,
            )?);
        }
        if self.list_int_cons.is_some() {
            codes.function(&emit_factory_list_int_cons(registry)?);
        }
        if self.list_int_nil.is_some() {
            codes.function(&emit_factory_list_int_nil(registry)?);
        }
        if self.result_list_int_string_ok.is_some() {
            codes.function(&emit_factory_result_ok(
                registry,
                "Result<List<Int>,String>",
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_list_int_string_err.is_some() {
            codes.function(&emit_factory_result_err(
                registry,
                "Result<List<Int>,String>",
                registry
                    .list_type_idx("List<Int>")
                    .expect("checked at allocation"),
            )?);
        }
        if self.wait_keys_cons.is_some() {
            let names = registry
                .wait_set_type_names()
                .expect("checked at allocation");
            codes.function(&emit_factory_list_cons_any(registry, &names.list)?);
        }
        if self.wait_keys_nil.is_some() {
            let names = registry
                .wait_set_type_names()
                .expect("checked at allocation");
            codes.function(&emit_factory_list_nil(registry, &names.list)?);
        }
        if self.wait_set_key_at.is_some() {
            let names = registry
                .wait_set_type_names()
                .expect("checked at allocation");
            codes.function(&emit_factory_wait_set_key_at(registry, &names)?);
        }
        if self.result_wait_keys_string_ok.is_some() {
            let names = registry
                .wait_set_type_names()
                .expect("checked at allocation");
            codes.function(&emit_factory_result_ok(
                registry,
                &names.result,
                registry
                    .string_array_type_idx
                    .expect("checked at allocation"),
            )?);
        }
        if self.result_wait_keys_string_err.is_some() {
            let names = registry
                .wait_set_type_names()
                .expect("checked at allocation");
            codes.function(&emit_factory_result_err(
                registry,
                &names.result,
                registry
                    .list_type_idx(&names.list)
                    .expect("checked at allocation"),
            )?);
        }
        Ok(())
    }

    fn iter_slots(&self) -> impl Iterator<Item = FactorySlot> + '_ {
        [
            self.opt_string_some,
            self.opt_string_none,
            self.result_option_string_string_ok,
            self.result_option_string_string_err,
            self.terminal_size_make,
            self.result_terminal_size_string_ok,
            self.result_terminal_size_string_err,
            self.result_string_string_ok,
            self.result_string_string_err,
            self.result_int_string_ok,
            self.result_int_string_err,
            self.result_unit_string_ok,
            self.result_unit_string_err,
            self.tcp_connection_make,
            self.tcp_connection_id,
            self.tcp_dial_id,
            self.tcp_listener_id,
            self.tcp_socket_kind,
            self.tcp_poll_capacity,
            self.tcp_poll_key_at,
            self.tcp_poll_socket_at,
            self.tcp_socket_id,
            self.wait_item_kind,
            self.result_tcp_dial_string_ok,
            self.result_tcp_dial_string_err,
            self.result_tcp_listener_string_ok,
            self.result_tcp_listener_string_err,
            self.result_option_tcp_connection_string_some,
            self.result_option_tcp_connection_string_none,
            self.result_option_tcp_connection_string_err,
            self.result_option_bytes_string_some,
            self.result_option_bytes_string_none,
            self.result_option_bytes_string_err,
            self.result_tcp_connection_string_ok,
            self.result_tcp_connection_string_err,
            self.http_response_make,
            self.result_http_response_string_ok,
            self.result_http_response_string_err,
            self.map_string_list_string_empty,
            self.result_list_string_string_ok,
            self.result_list_string_string_err,
            self.list_string_cons,
            self.list_string_nil,
            self.result_bytes_string_ok,
            self.result_bytes_string_err,
            self.list_int_cons,
            self.list_int_nil,
            self.result_list_int_string_ok,
            self.result_list_int_string_err,
            self.wait_keys_cons,
            self.wait_keys_nil,
            self.wait_set_key_at,
            self.result_wait_keys_string_ok,
            self.result_wait_keys_string_err,
        ]
        .into_iter()
        .flatten()
    }
}

/// `Result<T, String>::Ok(payload)` body for the family of factories whose
/// Ok arm is exactly `tag=1, payload=arg0, E=null(err_null_idx)` — the
/// shape shared by every uniform Result pair (see `allocate_result_pair`).
/// Bespoke Ok arms (Unit's i32 placeholder, Bytes' pack call, the
/// resource/Option wrappers) stay as their own `emit_factory_*` fns.
fn emit_factory_result_ok(
    registry: &TypeRegistry,
    result: &str,
    err_null_idx: u32,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let result_idx = registry
        .result_type_idx(result)
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        err_null_idx,
    )));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `Result<T, String>::Err(msg)` body for the family of factories whose
/// Err arm is exactly `tag=0, T=null(ok_null_idx), payload=arg0` — see
/// `emit_factory_result_ok` above.
fn emit_factory_result_err(
    registry: &TypeRegistry,
    result: &str,
    ok_null_idx: u32,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let result_idx = registry
        .result_type_idx(result)
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        ok_null_idx,
    )));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_option_string_some(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let opt_idx = registry
        .option_type_idx("Option<String>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(opt_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_option_string_none(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let opt_idx = registry
        .option_type_idx("Option<String>")
        .expect("checked at allocation");
    let s_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        s_idx,
    )));
    f.instruction(&Instruction::StructNew(opt_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_terminal_size_make(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let rec_idx = registry
        .record_type_idx("Terminal.Size")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    // params (width: i64, height: i64) → struct in declaration order.
    // `Int = ℤ`: the host passes width/height as i64, but both
    // `Terminal.Size` fields are the `$AverInt` carrier — lift each.
    let lift = |f: &mut Function| -> Result<(), WasmGcError> {
        if registry.bignum {
            let from_i64 = registry
                .aint_from_i64_fn_idx
                .ok_or(WasmGcError::Validation(
                    "bignum Terminal.Size factory needs the __aint_from_i64 fn idx".into(),
                ))?;
            f.instruction(&Instruction::Call(from_i64));
        }
        Ok(())
    };
    f.instruction(&Instruction::LocalGet(0));
    lift(&mut f)?;
    f.instruction(&Instruction::LocalGet(1));
    lift(&mut f)?;
    f.instruction(&Instruction::StructNew(rec_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `Result<Unit, String>::Ok(())` factory — Unit lowers to the i32
/// placeholder slot in the Result struct.
fn emit_factory_result_unit_string_ok(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let res_idx = registry
        .result_type_idx("Result<Unit,String>")
        .expect("checked at allocation");
    let s_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    // tag=1, T=i32 placeholder, E=null
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        s_idx,
    )));
    f.instruction(&Instruction::StructNew(res_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_unit_string_err(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let res_idx = registry
        .result_type_idx("Result<Unit,String>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    // tag=0, T=i32 placeholder, E=arg
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(res_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `__rt_list_string_cons(head, tail) -> List<String>`. Same struct
/// shape as user-emitted Cons cells (head field, tail ref).
fn emit_factory_list_string_cons(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let list_idx = registry
        .list_type_idx("List<String>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::LocalGet(1));
    crate::codegen::wasm_gc::lists::push_len_unknown(&mut f);
    f.instruction(&Instruction::StructNew(list_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_list_string_nil(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let list_idx = registry
        .list_type_idx("List<String>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        list_idx,
    )));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_bytes_string_ok(
    registry: &TypeRegistry,
    bytes_pack_fn: Option<u32>,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let res_idx = registry
        .result_type_idx("Result<Bytes,String>")
        .expect("checked at allocation");
    let s_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    if let Some(pack_fn) = bytes_pack_fn {
        f.instruction(&Instruction::Call(pack_fn));
    } else {
        let bytes_idx = registry
            .record_type_idx("Bytes")
            .expect("checked at allocation");
        f.instruction(&Instruction::StructNew(bytes_idx));
    }
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        s_idx,
    )));
    f.instruction(&Instruction::StructNew(res_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_list_int_cons(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    emit_factory_list_cons(registry, "List<Int>")
}

fn emit_factory_list_int_nil(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    emit_factory_list_nil(registry, "List<Int>")
}

/// `cons(head, tail) -> List<T>` for one instantiation: a cons cell is a
/// struct of head and tail, so the body is one `struct.new`.
fn emit_factory_list_cons(
    registry: &TypeRegistry,
    list: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    emit_factory_list_cons_from(registry, list, false)
}

/// The same, for a head that arrives as a bare reference.
///
/// The one wait of a turn answers with keys the host was handed and never
/// read, so they arrive back here untyped and are cast to the cell's own
/// element type on the way in.
fn emit_factory_list_cons_any(
    registry: &TypeRegistry,
    list: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    emit_factory_list_cons_from(registry, list, true)
}

fn emit_factory_list_cons_from(
    registry: &TypeRegistry,
    list: &str,
    cast_head: bool,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let list_idx = registry.list_type_idx(list).expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    if cast_head {
        let element = TypeRegistry::list_element_type(list).ok_or(WasmGcError::Validation(
            format!("list `{list}` has no parsable element type"),
        ))?;
        if let Some(ValType::Ref(wasm_encoder::RefType {
            heap_type: heap_type @ wasm_encoder::HeapType::Concrete(_),
            ..
        })) = super::types::aver_to_wasm(element, Some(registry))?
        {
            f.instruction(&Instruction::RefCastNullable(heap_type));
        }
    }
    f.instruction(&Instruction::LocalGet(1));
    crate::codegen::wasm_gc::lists::push_len_unknown(&mut f);
    f.instruction(&Instruction::StructNew(list_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `nil() -> List<T>`: the empty list is the null reference of its own type.
fn emit_factory_list_nil(
    registry: &TypeRegistry,
    list: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let list_idx = registry.list_type_idx(list).expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::RefNull(wasm_encoder::HeapType::Concrete(
        list_idx,
    )));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `Tcp.Connection { id, host, port }` factory. Field order must
/// match the declaration in `builtin_records::TCP_CONNECTION`.
fn emit_factory_tcp_connection_make(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let rec_idx = registry
        .record_type_idx("Tcp.Connection")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::LocalGet(1));
    // `Int = ℤ`: the host passes `port` as i64 (machine-range), but the
    // `Tcp.Connection.port` field is the `$AverInt` carrier — lift it.
    f.instruction(&Instruction::LocalGet(2));
    if registry.bignum {
        let from_i64 = registry
            .aint_from_i64_fn_idx
            .ok_or(WasmGcError::Validation(
                "bignum Tcp.Connection factory needs the __aint_from_i64 fn idx".into(),
            ))?;
        f.instruction(&Instruction::Call(from_i64));
    }
    f.instruction(&Instruction::StructNew(rec_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `__rt_tcp_connection_id(c)` — read field 0 of the record.
fn emit_factory_tcp_connection_id(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let rec_idx = registry
        .record_type_idx("Tcp.Connection")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefCastNonNull(
        wasm_encoder::HeapType::Concrete(rec_idx),
    ));
    f.instruction(&Instruction::StructGet {
        struct_type_index: rec_idx,
        field_index: 0,
    });
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Recover field 0, the stable provider token, from an opaque Tcp resource.
fn emit_factory_tcp_resource_id(
    registry: &TypeRegistry,
    resource: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let rec_idx = registry
        .record_type_idx(resource)
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructGet {
        struct_type_index: rec_idx,
        field_index: 0,
    });
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Return the nominal `Tcp.Socket` variant tag used by the host boundary:
/// Listening=0, Dialing=1, Connected=2, Sending=3, and -1 for null/invalid
/// input.
fn emit_factory_tcp_socket_kind(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    use wasm_encoder::{BlockType, HeapType};

    let variant_idx = |name: &str| {
        registry
            .variant_in("Tcp.Socket", name)
            .or_else(|| registry.variant_in("Socket", name))
            .map(|info| info.type_idx)
            .expect("checked at allocation")
    };
    let listening = variant_idx("Listening");
    let dialing = variant_idx("Dialing");
    let connected = variant_idx("Connected");
    let sending = variant_idx("Sending");

    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(listening)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(dialing)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(connected)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(2));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(sending)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(3));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::I32Const(-1));
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Number of backing slots the JavaScript `Tcp.poll` host must inspect.
/// Occupancy is determined by `__rt_tcp_poll_socket_at`: an empty bucket is
/// null, while every live bucket carries a nominal `Tcp.Socket` reference.
fn emit_factory_tcp_poll_capacity(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let map = registry
        .map_slots("Map<Int,Tcp.Socket>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map.map,
        field_index: 1,
    });
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Read one occupied `Int` key from the native poll map. The host calls this
/// only after `__rt_tcp_poll_socket_at(map, index)` returned non-null.
fn emit_factory_tcp_poll_key_at(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let map = registry
        .map_slots("Map<Int,Tcp.Socket>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map.map,
        field_index: 2,
    });
    f.instruction(&Instruction::LocalGet(1));
    f.instruction(&Instruction::ArrayGet(map.keys_array));
    if let Some(key_box) = registry.primitive_key_box_idx("Int") {
        f.instruction(&Instruction::StructGet {
            struct_type_index: key_box,
            field_index: 0,
        });
    }
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Read the key in one bucket of the wait set.
///
/// A primitive key is held boxed inside the map and a key of the program's
/// own type is held directly, so the unboxing belongs here rather than in a
/// host that would have to know which it was looking at.
fn emit_factory_wait_set_key_at(
    registry: &TypeRegistry,
    names: &super::types::WaitSetTypeNames,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let map = registry
        .map_slots(&names.set)
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map.map,
        field_index: 2,
    });
    f.instruction(&Instruction::LocalGet(1));
    f.instruction(&Instruction::ArrayGet(map.keys_array));
    if let Some(key_box) = registry.primitive_key_box_idx(&names.key) {
        f.instruction(&Instruction::StructGet {
            struct_type_index: key_box,
            field_index: 0,
        });
    }
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Read the nullable socket value in one native poll-map bucket.
fn emit_factory_tcp_poll_socket_at(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let map = registry
        .map_slots("Map<Int,Tcp.Socket>")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map.map,
        field_index: 3,
    });
    f.instruction(&Instruction::LocalGet(1));
    f.instruction(&Instruction::ArrayGet(map.values_array));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Tell the two `Wait.Item` variants apart: `0` is `Socket`, `1` is `Job`.
///
/// The host splits one wait set into sockets it polls and job keys that are
/// ready the moment their job began, and both variants carry exactly one
/// reference, so nothing structural distinguishes them.
fn emit_factory_wait_item_kind(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    use wasm_encoder::{BlockType, HeapType};

    let variant_idx = |name: &str| {
        registry
            .variant_in("Wait.Item", name)
            .or_else(|| registry.variant_in("Item", name))
            .map(|info| info.type_idx)
            .expect("checked at allocation")
    };
    let socket = variant_idx("Socket");
    let job = variant_idx("Job");
    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(socket)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(job)));
    f.instruction(&Instruction::If(BlockType::Result(ValType::I32)));
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::I32Const(-1));
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Recover the provider token carried by any `Tcp.Socket` variant.
fn emit_factory_tcp_socket_id(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    use wasm_encoder::{BlockType, HeapType};

    let variant_idx = |name: &str| {
        registry
            .variant_in("Tcp.Socket", name)
            .or_else(|| registry.variant_in("Socket", name))
            .map(|info| info.type_idx)
            .expect("checked at allocation")
    };
    let listening = variant_idx("Listening");
    let dialing = variant_idx("Dialing");
    let connected = variant_idx("Connected");
    let sending = variant_idx("Sending");
    let listener = registry
        .record_type_idx("Tcp.Listener")
        .expect("checked at allocation");
    let dial = registry
        .record_type_idx("Tcp.Dial")
        .expect("checked at allocation");
    let connection = registry
        .record_type_idx("Tcp.Connection")
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let string_result = BlockType::Result(ref_null(string_idx));

    let mut f = Function::new([]);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(listening)));
    f.instruction(&Instruction::If(string_result));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefCastNonNull(HeapType::Concrete(listening)));
    f.instruction(&Instruction::StructGet {
        struct_type_index: listening,
        field_index: 0,
    });
    f.instruction(&Instruction::StructGet {
        struct_type_index: listener,
        field_index: 0,
    });
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(dialing)));
    f.instruction(&Instruction::If(string_result));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefCastNonNull(HeapType::Concrete(dialing)));
    f.instruction(&Instruction::StructGet {
        struct_type_index: dialing,
        field_index: 0,
    });
    f.instruction(&Instruction::StructGet {
        struct_type_index: dial,
        field_index: 0,
    });
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefTestNonNull(HeapType::Concrete(connected)));
    f.instruction(&Instruction::If(string_result));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefCastNonNull(HeapType::Concrete(connected)));
    f.instruction(&Instruction::StructGet {
        struct_type_index: connected,
        field_index: 0,
    });
    f.instruction(&Instruction::StructGet {
        struct_type_index: connection,
        field_index: 0,
    });
    f.instruction(&Instruction::Else);
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::RefCastNonNull(HeapType::Concrete(sending)));
    f.instruction(&Instruction::StructGet {
        struct_type_index: sending,
        field_index: 0,
    });
    f.instruction(&Instruction::StructGet {
        struct_type_index: connection,
        field_index: 0,
    });
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_resource_string_ok(
    registry: &TypeRegistry,
    resource: &str,
    result: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let resource_idx = registry
        .record_type_idx(resource)
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx(result)
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(resource_idx));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(string_idx)));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_resource_string_err(
    registry: &TypeRegistry,
    resource: &str,
    result: &str,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let resource_idx = registry
        .record_type_idx(resource)
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx(result)
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(resource_idx)));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_option_tcp_connection_string_some(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let option_idx = registry
        .option_type_idx("Option<Tcp.Connection>")
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx("Result<Option<Tcp.Connection>,String>")
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(option_idx));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(string_idx)));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn emit_factory_result_option_tcp_connection_string_none(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let conn_idx = registry
        .record_type_idx("Tcp.Connection")
        .expect("checked at allocation");
    let option_idx = registry
        .option_type_idx("Option<Tcp.Connection>")
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx("Result<Option<Tcp.Connection>,String>")
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(conn_idx)));
    f.instruction(&Instruction::StructNew(option_idx));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(string_idx)));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

fn bytes_payload_type_idx(registry: &TypeRegistry) -> u32 {
    registry
        .packed_sequence("Bytes")
        .map(|packed| packed.type_idx)
        .or_else(|| registry.record_type_idx("Bytes"))
        .expect("checked at allocation")
}

/// `Result<Option<Bytes>, String>::Ok(Some(bytes))` from a `Bytes` ref the
/// host already materialised through the `Result<Bytes, String>` factory.
fn emit_factory_result_option_bytes_string_some(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let option_idx = registry
        .option_type_idx("Option<Bytes>")
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx("Result<Option<Bytes>,String>")
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::StructNew(option_idx));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(string_idx)));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `Result<Option<Bytes>, String>::Ok(None)` — `Tcp.readNow` would block.
fn emit_factory_result_option_bytes_string_none(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let bytes_idx = bytes_payload_type_idx(registry);
    let option_idx = registry
        .option_type_idx("Option<Bytes>")
        .expect("checked at allocation");
    let result_idx = registry
        .result_type_idx("Result<Option<Bytes>,String>")
        .expect("checked at allocation");
    let string_idx = registry
        .string_array_type_idx
        .expect("checked at allocation");
    let mut f = Function::new([]);
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(bytes_idx)));
    f.instruction(&Instruction::StructNew(option_idx));
    f.instruction(&Instruction::RefNull(HeapType::Concrete(string_idx)));
    f.instruction(&Instruction::StructNew(result_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// `Http.Response { status, body, headers }` factory.
fn emit_factory_http_response_make(
    registry: &TypeRegistry,
) -> Result<wasm_encoder::Function, WasmGcError> {
    let rec_idx = registry
        .record_type_idx("Http.Response")
        .expect("checked at allocation");
    let mut f = Function::new([]);
    // `Int = ℤ`: the host passes the HTTP `status` as i64 (the ABI stays
    // i64), but the `Http.Response.status` field is the `$AverInt` carrier
    // under bignum — lift it to a Small before `struct.new`.
    f.instruction(&Instruction::LocalGet(0));
    if registry.bignum {
        let from_i64 = registry
            .aint_from_i64_fn_idx
            .ok_or(WasmGcError::Validation(
                "bignum Http.Response factory needs the __aint_from_i64 fn idx".into(),
            ))?;
        f.instruction(&Instruction::Call(from_i64));
    }
    f.instruction(&Instruction::LocalGet(1));
    f.instruction(&Instruction::LocalGet(2));
    f.instruction(&Instruction::StructNew(rec_idx));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Empty `Map<String, List<String>>`, the headers of a response the host
/// makes: the map's own `empty` helper, so the program reads and extends
/// it like any map it made itself.
fn emit_factory_map_string_list_string_empty(
    map_empty: Option<u32>,
) -> Result<Function, WasmGcError> {
    let empty = map_empty.ok_or_else(|| {
        WasmGcError::Validation("the empty headers map needs the Map.empty helper".into())
    })?;
    let mut f = Function::new([]);
    f.instruction(&Instruction::Call(empty));
    f.instruction(&Instruction::End);
    Ok(f)
}

/// Slots reserved for the synthesised `aver_http_handle` wrapper.
struct HandlerWrapper {
    /// Position of the user's `(HttpRequest) -> Http.Response` fn in
    /// `fn_defs`.
    user_handler_idx: usize,
    wrapper_type: u32,
    wrapper_fn: u32,
    /// Type + fn indices for `__rt_list_string_cons(head, tail) ->
    /// List<String>`. Lets the JS host build a `List<String>` from
    /// the outside (e.g. for the request-headers map's value lists).
    list_cons_type: u32,
    list_cons_fn: u32,
}

/// Synthesise the body of `aver_http_handle()`. Reads the request
/// fields via `Request.*` imports, allocates an `HttpRequest`,
/// invokes the user handler, walks the resulting `Http.Response`'s
/// headers Map and dispatches one `Response.setHeader(name, value)`
/// per (key, value) pair before finalising via `Response.text(status,
/// body)`. Mirrors the `--bridge fetch` shape from the legacy
/// backend (`src/codegen/wasm/expr/emit.rs::emit_record_create`).
fn emit_handler_wrapper(
    registry: &TypeRegistry,
    fn_map: &super::body::FnMap,
    user_handler_wasm_idx: u32,
    caller_fn_idx: u32,
) -> Result<wasm_encoder::Function, WasmGcError> {
    use wasm_encoder::{BlockType, Function, HeapType, Instruction, RefType};

    let s_idx = registry
        .string_array_type_idx
        .ok_or(WasmGcError::Validation(
            "aver_http_handle wrapper requires String slot".into(),
        ))?;
    let req_idx = registry
        .records
        .get("HttpRequest")
        .copied()
        .ok_or(WasmGcError::Validation(
            "aver_http_handle wrapper requires HttpRequest record slot".into(),
        ))?;
    let resp_idx =
        registry
            .records
            .get("Http.Response")
            .copied()
            .ok_or(WasmGcError::Validation(
                "aver_http_handle wrapper requires Http.Response record slot".into(),
            ))?;
    let map_slots =
        registry
            .map_slots("Map<String,List<String>>")
            .ok_or(WasmGcError::Validation(
                "aver_http_handle wrapper requires `Map<String, List<String>>` slot".into(),
            ))?;
    let list_idx = registry
        .list_type_idx("List<String>")
        .ok_or(WasmGcError::Validation(
            "aver_http_handle wrapper requires `List<String>` slot".into(),
        ))?;

    let request_method_fn =
        fn_map
            .effects
            .get("Request.method")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Request.method effect not registered".into(),
            ))?;
    let request_url_fn =
        fn_map
            .effects
            .get("Request.url")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Request.url effect not registered".into(),
            ))?;
    let request_query_fn =
        fn_map
            .effects
            .get("Request.query")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Request.query effect not registered".into(),
            ))?;
    let request_body_fn =
        fn_map
            .effects
            .get("Request.body")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Request.body effect not registered".into(),
            ))?;
    let request_headers_load_fn =
        fn_map
            .effects
            .get("Request.headersLoad")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Request.headersLoad effect not registered".into(),
            ))?;
    let response_text_fn =
        fn_map
            .effects
            .get("Response.text")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Response.text effect not registered".into(),
            ))?;
    let response_set_header_fn =
        fn_map
            .effects
            .get("Response.setHeader")
            .copied()
            .ok_or(WasmGcError::Validation(
                "Response.setHeader effect not registered".into(),
            ))?;

    let s_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(s_idx),
    });
    let req_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(req_idx),
    });
    let resp_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(resp_idx),
    });
    let map_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(map_slots.map),
    });
    let keys_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(map_slots.keys_array),
    });
    let values_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(map_slots.values_array),
    });
    let list_ref = ValType::Ref(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(list_idx),
    });

    // Locals layout (after the empty params):
    //  0=method, 1=url, 2=query, 3=body, 4=req_headers, 5=req,
    //  6=resp, 7=status, 8=resp_body, 9=resp_headers,
    // 10=keys_arr, 11=values_arr, 12=cap, 13=i,
    // 14=key, 15=values_list.
    let mut f = Function::new([
        (4, s_ref),
        (1, map_ref),
        (1, req_ref),
        (1, resp_ref),
        (1, ValType::I64),
        (1, s_ref),
        (1, map_ref),
        (1, keys_ref),
        (1, values_ref),
        (2, ValType::I32),
        (1, s_ref),
        (1, list_ref),
    ]);

    // Build HttpRequest from host effects. Each effect import has a
    // trailing `caller_fn_idx: i32` per the wasm-gc ABI (every host
    // import gained this in 0.16 for record/replay attribution); push
    // the wrapper's reserved idx as that arg.
    let push_caller = |f: &mut Function| {
        f.instruction(&Instruction::I32Const(caller_fn_idx as i32));
    };
    push_caller(&mut f);
    f.instruction(&Instruction::Call(request_method_fn));
    f.instruction(&Instruction::RefCastNullable(HeapType::Concrete(s_idx)));
    f.instruction(&Instruction::LocalSet(0));
    push_caller(&mut f);
    f.instruction(&Instruction::Call(request_url_fn));
    f.instruction(&Instruction::RefCastNullable(HeapType::Concrete(s_idx)));
    f.instruction(&Instruction::LocalSet(1));
    push_caller(&mut f);
    f.instruction(&Instruction::Call(request_query_fn));
    f.instruction(&Instruction::RefCastNullable(HeapType::Concrete(s_idx)));
    f.instruction(&Instruction::LocalSet(2));
    push_caller(&mut f);
    f.instruction(&Instruction::Call(request_body_fn));
    f.instruction(&Instruction::RefCastNullable(HeapType::Concrete(s_idx)));
    f.instruction(&Instruction::LocalSet(3));
    push_caller(&mut f);
    f.instruction(&Instruction::Call(request_headers_load_fn));
    f.instruction(&Instruction::LocalSet(4));

    // struct.new $http_request method url query body headers
    f.instruction(&Instruction::LocalGet(0));
    f.instruction(&Instruction::LocalGet(1));
    f.instruction(&Instruction::LocalGet(2));
    f.instruction(&Instruction::LocalGet(3));
    f.instruction(&Instruction::LocalGet(4));
    f.instruction(&Instruction::StructNew(req_idx));
    f.instruction(&Instruction::LocalSet(5));

    // resp = handler(req)
    f.instruction(&Instruction::LocalGet(5));
    f.instruction(&Instruction::Call(user_handler_wasm_idx));
    f.instruction(&Instruction::LocalSet(6));

    // status = resp.status — under `Int = ℤ` the `Http.Response.status` field is
    // the `$AverInt` carrier (the factory lifts the host's i64 to a Small via
    // `__aint_from_i64`), so lower it back to i64 before storing into the i64
    // local the `Response.text` host import consumes. Mirror of
    // `emit_factory_http_response_make`; saturating is safe — a status code
    // always fits i64. Without this the wrapper stores a `(ref null $aint)` into
    // an i64 local and the module fails wasm validation.
    f.instruction(&Instruction::LocalGet(6));
    f.instruction(&Instruction::StructGet {
        struct_type_index: resp_idx,
        field_index: 0,
    });
    if registry.bignum {
        let to_i64 =
            fn_map
                .builtins
                .get("__aint_to_i64_sat")
                .copied()
                .ok_or(WasmGcError::Validation(
                    "bignum aver_http_handle wrapper needs the __aint_to_i64_sat helper".into(),
                ))?;
        f.instruction(&Instruction::Call(to_i64));
    }
    f.instruction(&Instruction::LocalSet(7));
    // resp_body = resp.body
    f.instruction(&Instruction::LocalGet(6));
    f.instruction(&Instruction::StructGet {
        struct_type_index: resp_idx,
        field_index: 1,
    });
    f.instruction(&Instruction::LocalSet(8));
    // resp_headers = resp.headers (Map ref)
    f.instruction(&Instruction::LocalGet(6));
    f.instruction(&Instruction::StructGet {
        struct_type_index: resp_idx,
        field_index: 2,
    });
    f.instruction(&Instruction::LocalSet(9));
    let headers_reroot = fn_map
        .map_helpers_lookup("Map<String,List<String>>")
        .ok_or(WasmGcError::Validation(
            "aver_http_handle wrapper requires the Map<String,List<String>> helpers".into(),
        ))?
        .reroot;
    super::maps::emit_reroot_local(&mut f, map_slots.map, headers_reroot, 9);

    // Read map cap + arrays into iteration slots.
    f.instruction(&Instruction::LocalGet(9));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map_slots.map,
        field_index: 1,
    });
    f.instruction(&Instruction::LocalSet(12));
    f.instruction(&Instruction::LocalGet(9));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map_slots.map,
        field_index: 2,
    });
    f.instruction(&Instruction::LocalSet(10));
    f.instruction(&Instruction::LocalGet(9));
    f.instruction(&Instruction::StructGet {
        struct_type_index: map_slots.map,
        field_index: 3,
    });
    f.instruction(&Instruction::LocalSet(11));

    // i = 0
    f.instruction(&Instruction::I32Const(0));
    f.instruction(&Instruction::LocalSet(13));
    // outer block / loop over the keys array
    f.instruction(&Instruction::Block(BlockType::Empty));
    f.instruction(&Instruction::Loop(BlockType::Empty));
    // if i >= cap break
    f.instruction(&Instruction::LocalGet(13));
    f.instruction(&Instruction::LocalGet(12));
    f.instruction(&Instruction::I32GeU);
    f.instruction(&Instruction::BrIf(1));

    // key = keys_arr[i]
    f.instruction(&Instruction::LocalGet(10));
    f.instruction(&Instruction::LocalGet(13));
    f.instruction(&Instruction::ArrayGet(map_slots.keys_array));
    f.instruction(&Instruction::LocalSet(14));

    // if key non-null, walk values list
    f.instruction(&Instruction::LocalGet(14));
    f.instruction(&Instruction::RefIsNull);
    f.instruction(&Instruction::I32Eqz);
    f.instruction(&Instruction::If(BlockType::Empty));
    // values_list = values_arr[i]
    f.instruction(&Instruction::LocalGet(11));
    f.instruction(&Instruction::LocalGet(13));
    f.instruction(&Instruction::ArrayGet(map_slots.values_array));
    f.instruction(&Instruction::LocalSet(15));
    // Walk list: while not null: response_set_header(key, head); cur = tail.
    f.instruction(&Instruction::Block(BlockType::Empty));
    f.instruction(&Instruction::Loop(BlockType::Empty));
    f.instruction(&Instruction::LocalGet(15));
    f.instruction(&Instruction::RefIsNull);
    f.instruction(&Instruction::BrIf(1));
    // response_set_header(key, list.head, caller_fn_idx)
    f.instruction(&Instruction::LocalGet(14));
    f.instruction(&Instruction::LocalGet(15));
    f.instruction(&Instruction::StructGet {
        struct_type_index: list_idx,
        field_index: 0,
    });
    push_caller(&mut f);
    f.instruction(&Instruction::Call(response_set_header_fn));
    // cur = cur.tail
    f.instruction(&Instruction::LocalGet(15));
    f.instruction(&Instruction::StructGet {
        struct_type_index: list_idx,
        field_index: 1,
    });
    f.instruction(&Instruction::LocalSet(15));
    f.instruction(&Instruction::Br(0));
    f.instruction(&Instruction::End); // list loop
    f.instruction(&Instruction::End); // list block
    f.instruction(&Instruction::End); // if key non-null

    // i++
    f.instruction(&Instruction::LocalGet(13));
    f.instruction(&Instruction::I32Const(1));
    f.instruction(&Instruction::I32Add);
    f.instruction(&Instruction::LocalSet(13));
    f.instruction(&Instruction::Br(0));
    f.instruction(&Instruction::End); // outer loop
    f.instruction(&Instruction::End); // outer block

    // response_text(status, body, caller_fn_idx)
    f.instruction(&Instruction::LocalGet(7));
    f.instruction(&Instruction::LocalGet(8));
    push_caller(&mut f);
    f.instruction(&Instruction::Call(response_text_fn));

    f.instruction(&Instruction::End);
    Ok(f)
}

/// Wasm fn-type and fn-idx slots for the two `__rt_string_*` host
/// bridge exports plus the linear-memory transport buffer.
///
/// Why this exists: a JS host (e.g. Cloudflare Workers via
/// `tools/edge/`) can't directly allocate or read engine-managed
/// `(array i8)` refs without JS String Builtins (stage-4 standard,
/// not yet enabled on every host). Per-byte exports (one JS↔wasm
/// boundary crossing per byte) would dominate the workload — ~100 ns
/// per crossing × 50 KB body = 10 ms just for I/O, eclipsing the
/// actual fractal render. So we expose a tiny linear memory as a
/// bulk transport buffer and two bulk-copy helpers. JS writes a
/// UTF-8 buffer into the LM with `TextEncoder.encodeInto`, calls
/// `__rt_string_from_lm(len)` once to materialise it as a guest
/// `(array i8)`. For the return path, `__rt_string_to_lm(s)` copies
/// `s.len` bytes back to LM and returns the count; JS reads them
/// with `TextDecoder.decode(memory.subarray(0, len))`. One boundary
/// crossing per direction; the inner copy loop runs at native speed
/// inside wasm.
struct BridgeIndices {
    from_lm_type: u32,
    to_lm_type: u32,
    pages_type: u32,
    grow_type: u32,
    from_lm_fn: u32,
    to_lm_fn: u32,
    println_to_lm_fn: u32,
    pages_fn: u32,
    grow_fn: u32,
}

struct BridgeTypeSlots {
    from_lm_type: u32,
    to_lm_type: u32,
    pages_type: u32,
    grow_type: u32,
}

fn emit_bridge_types(
    types: &mut TypeSection,
    registry: &TypeRegistry,
    next_type_idx: &mut u32,
) -> Result<BridgeTypeSlots, WasmGcError> {
    let s_idx = registry
        .string_array_type_idx
        .ok_or(WasmGcError::Validation(
            "bridge helpers require String slot to be allocated".into(),
        ))?;
    let s_ref = ValType::Ref(wasm_encoder::RefType {
        nullable: true,
        heap_type: wasm_encoder::HeapType::Concrete(s_idx),
    });
    // from_lm : (len: i32) -> string  (reads bytes from LM[0..len])
    types.ty().function([ValType::I32], [s_ref]);
    let from_lm = *next_type_idx;
    *next_type_idx += 1;
    // to_lm : (s: string) -> i32      (writes s into LM[0..s.len], returns s.len)
    types.ty().function([s_ref], [ValType::I32]);
    let to_lm = *next_type_idx;
    *next_type_idx += 1;
    // pages : () -> i32  (= memory.size, in 64 KiB pages)
    types.ty().function([], [ValType::I32]);
    let pages = *next_type_idx;
    *next_type_idx += 1;
    // grow : (pages: i32) -> i32  (= memory.grow result; -1 on fail)
    types.ty().function([ValType::I32], [ValType::I32]);
    let grow = *next_type_idx;
    *next_type_idx += 1;
    Ok(BridgeTypeSlots {
        from_lm_type: from_lm,
        to_lm_type: to_lm,
        pages_type: pages,
        grow_type: grow,
    })
}

fn emit_bridge_bodies(codes: &mut CodeSection, registry: &TypeRegistry) -> Result<(), WasmGcError> {
    let s_idx = registry
        .string_array_type_idx
        .expect("bridge bodies emitted only when string slot exists");
    let padding = wat_helper::padding_types(s_idx);

    // from_lm(len) → string. Allocate `(array i8)` of `len`, then
    // copy LM[0..len] byte-by-byte. Loop over `i32.load8_u` + `array.set`.
    let from_lm_wat = format!(
        r#"
        (module
          {padding}
          (type $string (array (mut i8)))
          (memory 1)
          (func (export "helper") (param $len i32) (result (ref null $string))
            (local $arr (ref null $string))
            (local $i i32)
            local.get $len
            array.new_default $string
            local.set $arr
            i32.const 0
            local.set $i
            (block $break
              (loop $next
                local.get $i
                local.get $len
                i32.ge_u
                br_if $break

                local.get $arr
                local.get $i
                local.get $i
                i32.load8_u
                array.set $string

                local.get $i
                i32.const 1
                i32.add
                local.set $i
                br $next))
            local.get $arr)
        )
    "#
    );
    codes.function(&wat_helper::compile_wat_helper(&from_lm_wat)?);

    // to_lm(s) → i32 (= s.len). Auto-grow memory if `s.len` exceeds
    // current LM capacity, then loop-write bytes to LM[0..s.len].
    let to_lm_wat = format!(
        r#"
        (module
          {padding}
          (type $string (array (mut i8)))
          (memory 1)
          (func (export "helper") (param $s (ref null $string)) (result i32)
            (local $len i32)
            (local $i i32)
            (local $needed i32)
            (local $current i32)
            local.get $s
            array.len
            local.set $len

            ;; needed = (len + 65535) >> 16
            local.get $len
            i32.const 65535
            i32.add
            i32.const 16
            i32.shr_u
            local.set $needed

            memory.size
            local.set $current

            local.get $needed
            local.get $current
            i32.gt_u
            (if
              (then
                local.get $needed
                local.get $current
                i32.sub
                memory.grow
                drop))

            i32.const 0
            local.set $i
            (block $break
              (loop $next
                local.get $i
                local.get $len
                i32.ge_u
                br_if $break

                local.get $i
                local.get $s
                local.get $i
                array.get_u $string
                i32.store8

                local.get $i
                i32.const 1
                i32.add
                local.set $i
                br $next))
            local.get $len)
        )
    "#
    );
    codes.function(&wat_helper::compile_wat_helper(&to_lm_wat)?);

    // println_to_lm(s) → i32 (= s.len + 1). Same shape as `to_lm`
    // plus a `'\n'` (0x0A) byte at LM[len] before returning. Used
    // by `Console.print` / `Console.error` / `Console.warn` on
    // `--target wasip2` so the `Console.* == println!` semantic
    // VM and AverBridge ship lives at the bridge layer instead of
    // every call site appending the newline by hand. Body is a
    // textual edit of `to_lm` with the trailing `local.get $len`
    // swapped for "store '\n' at LM[len]; return len + 1".
    let println_to_lm_wat = format!(
        r#"
        (module
          {padding}
          (type $string (array (mut i8)))
          (memory 1)
          (func (export "helper") (param $s (ref null $string)) (result i32)
            (local $len i32)
            (local $i i32)
            (local $needed i32)
            (local $current i32)
            local.get $s
            array.len
            local.set $len

            ;; needed = (len + 1 + 65535) >> 16
            local.get $len
            i32.const 1
            i32.add
            i32.const 65535
            i32.add
            i32.const 16
            i32.shr_u
            local.set $needed

            memory.size
            local.set $current

            local.get $needed
            local.get $current
            i32.gt_u
            (if
              (then
                local.get $needed
                local.get $current
                i32.sub
                memory.grow
                drop))

            i32.const 0
            local.set $i
            (block $break
              (loop $next
                local.get $i
                local.get $len
                i32.ge_u
                br_if $break

                local.get $i
                local.get $s
                local.get $i
                array.get_u $string
                i32.store8

                local.get $i
                i32.const 1
                i32.add
                local.set $i
                br $next))

            ;; LM[len] = '\n' (0x0A)
            local.get $len
            i32.const 10
            i32.store8

            ;; return len + 1
            local.get $len
            i32.const 1
            i32.add)
        )
    "#
    );
    codes.function(&wat_helper::compile_wat_helper(&println_to_lm_wat)?);

    // pages() -> i32 (= memory.size). Trivially small; wasm-encoder.
    let mut pages = wasm_encoder::Function::new([]);
    pages.instruction(&Instruction::MemorySize(0));
    pages.instruction(&Instruction::End);
    codes.function(&pages);

    // grow(pages) -> i32 (= memory.grow result; -1 on fail).
    let mut grow = wasm_encoder::Function::new([]);
    grow.instruction(&Instruction::LocalGet(0));
    grow.instruction(&Instruction::MemoryGrow(0));
    grow.instruction(&Instruction::End);
    codes.function(&grow);
    Ok(())
}

fn validate(bytes: &[u8]) -> Result<(), wasmparser::BinaryReaderError> {
    use wasmparser::{Validator, WasmFeatures};

    let features = WasmFeatures::default()
        | WasmFeatures::GC
        | WasmFeatures::REFERENCE_TYPES
        | WasmFeatures::FUNCTION_REFERENCES
        | WasmFeatures::TAIL_CALL;
    Validator::new_with_features(features).validate_all(bytes)?;
    Ok(())
}

/// The position in the code section of the body that holds `offset`.
fn code_entry_at(bytes: &[u8], offset: usize) -> Option<u32> {
    let mut k = 0;
    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        if let wasmparser::Payload::CodeSectionEntry(body) = payload.ok()? {
            if body.range().contains(&offset) {
                return Some(k);
            }
            k += 1;
        }
    }
    None
}

/// The export section's payload with its entries sorted by the certificate
/// wall's name key (`WasmSlice.seqKey` of the name's bytes): a longer name is
/// larger, and between two names of one length the last byte is the most
/// significant. Export order carries no meaning in WebAssembly; a certificate
/// reads the section in blocks and has the names distinct from their order
/// alone, without sorting them in the kernel.
fn sorted_export_payload(exports: &ExportSection) -> Vec<u8> {
    use wasm_encoder::Encode;
    fn uleb(bytes: &[u8], at: &mut usize) -> usize {
        let (mut value, mut shift) = (0usize, 0u32);
        loop {
            let byte = bytes[*at];
            *at += 1;
            value |= usize::from(byte & 0x7f) << shift;
            shift += 7;
            if byte < 0x80 {
                return value;
            }
        }
    }
    let mut encoded = Vec::new();
    exports.encode(&mut encoded);
    let mut at = 0;
    uleb(&encoded, &mut at);
    let count = uleb(&encoded, &mut at);
    let mut entries: Vec<(&[u8], &[u8])> = Vec::with_capacity(count);
    for _ in 0..count {
        let start = at;
        let len = uleb(&encoded, &mut at);
        let name = &encoded[at..at + len];
        at += len + 1;
        uleb(&encoded, &mut at);
        entries.push((name, &encoded[start..at]));
    }
    entries.sort_by(|(a, _), (b, _)| {
        a.len()
            .cmp(&b.len())
            .then_with(|| a.iter().rev().cmp(b.iter().rev()))
    });
    let mut payload = Vec::new();
    (count as u32).encode(&mut payload);
    for (_, entry) in entries {
        payload.extend_from_slice(entry);
    }
    payload
}

/// Whether `e` calls `Int.min` or `Int.max`, or negates an `Int`, outside
/// an `Int` tree computed on the machine word.
fn plain_pick(e: &crate::ir::mir::MirExpr, builtins: &[String]) -> bool {
    use crate::ir::mir::{MirCallee, MirExpr};
    match e {
        MirExpr::IntWord(_) => false,
        MirExpr::Neg(x) if crate::ir::mir::int_tree::is_int(x) => true,
        MirExpr::Call(c)
            if matches!(&c.node.callee, MirCallee::Builtin(b)
                if builtins.get(b.0 as usize).is_some_and(|n| n == "Int.min" || n == "Int.max")) =>
        {
            true
        }
        _ => {
            let mut found = false;
            crate::ir::mir::expr::walk_children(e, &mut |c| {
                found = found || plain_pick(c, builtins)
            });
            found
        }
    }
}
