/// Rust backend for the Aver transpiler.
///
/// Transforms Aver AST -> valid Rust source code.
mod arg_order;
mod builtins;
pub(crate) mod carrier;
pub(crate) mod composition;
mod counted_records;
pub mod emit_ctx;
mod expr;
mod field_layout;
mod forced_inline;
mod free_calls;
mod from_mir;
mod knowing;
mod lent_option;
mod lent_result;
pub use carrier::check_findings as carrier_check_findings;
pub use from_mir::{CoverageReport, MirEmitCtx, coverage_report, coverage_report_with_blockers};
mod ownership;
mod pattern;
pub(crate) mod perf_notes;
mod policy;
mod project;
mod provider;
mod replay;
mod representation;
mod runtime;
mod self_host;
mod speculation;
mod syntax;
mod toplevel;
mod types;

use std::collections::{BTreeMap, BTreeSet, HashSet};

use crate::ast::{FnDef, TopLevel, TypeDef};
use crate::codegen::common::module_prefix_to_rust_segments;
use crate::codegen::{CodegenContext, ProjectOutput};
use crate::types::Type;

/// Whether the shared proof analysis selected a byte-wide physical carrier
/// for this nominal refinement. Rust intentionally consumes only `U8` in the
/// first slice; every other proven width keeps the established representation.
pub(super) fn uses_packed_u8(ctx: &CodegenContext, type_name: &str) -> bool {
    packed_element(ctx, type_name) == Some(crate::codegen::proof_lower::PackedIntElement::U8)
}

/// The width the elements of the `List<Int>` refinement `type_name` are
/// packed as (`aver_rt::AverPacked<E>`), or `None` when it is not packed.
pub(super) fn packed_element(
    ctx: &CodegenContext,
    type_name: &str,
) -> Option<crate::codegen::proof_lower::PackedIntElement> {
    ctx.packed_sequence_layouts
        .get(type_name)
        .map(|layout| layout.element)
}

/// Whether the `List<Int>` refinement `type_name` is packed, at any width.
pub(super) fn uses_packed(ctx: &CodegenContext, type_name: &str) -> bool {
    packed_element(ctx, type_name).is_some()
}

/// Synthesize Rust's `mod.rs` cascade from a flat list of (segments, body)
/// modules. Every parent directory along each module's path gets a
/// `mod.rs` that declares `pub mod {child};` for each immediate child;
/// the leaf node's `mod.rs` carries the body. Backend-local because the
/// cascade is a Rust/Cargo-specific filesystem convention — Lean just
/// writes the leaf path directly.
fn synthesize_rust_module_cascade(
    rel_dir: &str,
    modules: &[(Vec<String>, String)],
) -> Vec<(String, String)> {
    let mut by_dir: BTreeMap<Vec<String>, (Option<String>, BTreeSet<String>)> = BTreeMap::new();
    for (segments, content) in modules {
        by_dir.entry(segments.clone()).or_default().0 = Some(content.clone());
        for i in 0..segments.len() {
            let parent: Vec<String> = segments[..i].to_vec();
            by_dir
                .entry(parent)
                .or_default()
                .1
                .insert(segments[i].clone());
        }
    }
    let mut files = Vec::new();
    for (dir_segs, (content, children)) in by_dir {
        let dir_path = if dir_segs.is_empty() {
            rel_dir.to_string()
        } else {
            format!("{}/{}", rel_dir, dir_segs.join("/"))
        };
        let mut parts: Vec<String> = Vec::new();
        if let Some(c) = content
            && !c.trim().is_empty()
        {
            parts.push(c.trim_end().to_string());
        }
        for child in children {
            parts.push(format!("pub mod {};", child));
        }
        let mut mod_rs = parts.join("\n\n");
        if !mod_rs.is_empty() {
            mod_rs.push('\n');
        }
        files.push((format!("{}/mod.rs", dir_path), mod_rs));
    }
    files
}

/// Transpile an Aver program to a Rust project.
pub fn transpile(ctx: &mut CodegenContext) -> ProjectOutput {
    let required = provider::required_operations(ctx);
    transpile_project(
        ctx,
        required,
        composition::ProviderComposition::default(),
        None,
        crate::config::RustOptions::default(),
    )
}

/// Transpile one entry program using a provider manifest owned by its whole
/// project. Bindings known to the project but unreachable from this program
/// remain inactive and are not emitted as Cargo dependencies.
#[cfg(feature = "runtime")]
pub fn transpile_with_provider_manifest_for_project(
    ctx: &mut CodegenContext,
    manifest: Option<&crate::config::ProviderPackageManifest>,
    known_capabilities: &BTreeSet<String>,
    work_max_jobs: Option<usize>,
    rust: crate::config::RustOptions,
) -> Result<ProjectOutput, String> {
    if rust.panic == crate::config::RustPanic::Abort {
        let cancel = ctx.policy.as_ref().is_some_and(|config| {
            config.independence_mode == crate::config::IndependenceMode::Cancel
        });
        let why = if cancel {
            Some(
                "[independence] mode = \"cancel\": a cancelled branch stops by unwinding its stack",
            )
        } else if ctx.emit_replay_runtime {
            Some(
                "--with-replay or --policy runtime: the program then reads its independence mode when it starts, and a cancelled branch stops by unwinding its stack",
            )
        } else {
            None
        };
        if let Some(why) = why {
            return Err(format!(
                "aver.toml: [rust] panic = \"abort\" cannot be used with {why}"
            ));
        }
    }
    if rust.threads == crate::config::RustThreads::One {
        if let Some(why) = single_thread_refusal(ctx, &detect_used_services(ctx)) {
            return Err(format!(
                "[rust] threads = \"one\" (--single-thread) cannot be used: {why}"
            ));
        }
        ctx.single_thread = true;
    }
    let required = provider::required_operations(ctx);
    let composition =
        composition::plan_for_project(&ctx.capabilities, &required, manifest, known_capabilities)?;
    Ok(transpile_project(
        ctx,
        required,
        composition,
        work_max_jobs,
        rust,
    ))
}

fn transpile_project(
    ctx: &mut CodegenContext,
    required_provider_operations: BTreeSet<String>,
    provider_composition: composition::ProviderComposition,
    work_max_jobs: Option<usize>,
    rust: crate::config::RustOptions,
) -> ProjectOutput {
    // A program that never names `Run.Turn` carries no struct for it.
    if let Some(modules) = crate::codegen::without_unread_run_turn(
        || {
            ctx.fn_defs.iter().any(|fd| {
                crate::codegen::names_run_turn(&[crate::ast::TopLevel::FnDef(fd.clone())])
            }) || ctx.type_defs.iter().any(|td| {
                crate::codegen::names_run_turn(&[crate::ast::TopLevel::TypeDef(td.clone())])
            })
        },
        &ctx.modules,
    ) {
        ctx.modules = modules;
    }
    ctx.rust_equality_classes = rust.equality_classes;
    // Set by the emitter of a recursive sum's `==` when it calls
    // `node_classed`; `Cargo.toml` is written after every module for it.
    ctx.rust_classed_eq.set(false);
    // `[rust] threads = "auto"`: one thread when nothing in the program runs
    // Aver code on a thread of its own, and `aver compile` says why.
    let threads_choice = match rust.threads {
        crate::config::RustThreads::Auto => {
            let why_many = first_threaded_construct(ctx);
            ctx.single_thread = why_many.is_none();
            Some(match why_many {
                None => "threads: one (auto: no independent product, no service that runs Aver code on threads of its own)".to_string(),
                Some(why) => format!("threads: many (auto: {why})"),
            })
        }
        crate::config::RustThreads::Many => {
            ctx.single_thread = false;
            None
        }
        crate::config::RustThreads::One => None,
    };
    // A build with atomic counts whose program has an independent product or
    // a job kind freezes what the product hands to its threads and what a
    // task begun on the native path carries (see `aver_rt::freeze`); only
    // then do its types get a walk for it.
    ctx.rust_freezes = !ctx.single_thread
        && (has_independent_product(ctx)
            || crate::capability::work::job_kinds(&ctx.capabilities)
                .iter()
                .any(|(_, kind)| kind.is_ok()));
    // Every refusal below is recorded on the context as it happens; this
    // transpile reports its own, not a previous one's.
    ctx.substituted_compile_errors.borrow_mut().clear();
    ctx.omitted_verify_cases.borrow_mut().clear();
    ctx.rust_copied_targets.borrow_mut().clear();
    // ETAP-2 SLICE 1: make Int representation EXPLICIT in the MIR the Rust
    // backend codegens from. This runs ONLY here (the Rust entry) — the VM,
    // wasm-gc and Lean proof backends never call `transpile`, so
    // their `ctx.mir_program` keeps the all-`Int` representation and never
    // sees a `Box`/`Unbox` node. The rewrite reuses the (already-computed)
    // `bare_i64` range+escape analysis to tag each fn's `repr` and insert
    // the explicit boundary nodes; the body emitter below then lowers those
    // nodes trivially instead of deciding representation itself.
    let mut carrier_notes = Vec::new();
    let mut boxing_notes = Vec::new();
    if let Some(prog) = ctx.mir_program.take() {
        // Rust consumes and drops returned aggregate wrappers (`Result`,
        // records, tuples) at projection / `?` boundaries. Refine collection
        // ownership once more with that backend-specific fact before the Int
        // representation rewrite. Arena backends deliberately never run this
        // pass: a logically-unwrapped aggregate remains a live holder there.
        let prog = crate::ir::mir::optimize::own_param_refine_for_rust(prog);
        // The functions that run first on machine words, read off the MIR
        // the other targets share, before this backend's own rewrites.
        ctx.rust_word_spec =
            speculation::plan(&prog, ctx, rust.panic == crate::config::RustPanic::Unwind);
        // Mutual-TCO members are emitted with an unconditionally boxed
        // (`AverInt`) trampoline signature regardless of the unboxing
        // analysis, so the rewrite must not tag them bare (it would desync
        // the boxed signature from a bare-rewritten body / caller).
        let boxed = ctx.mutual_tco_members.clone();
        // The refinement carriers this backend holds as a struct over a raw
        // `i64` (see `carrier`). An empty table keeps every carrier's
        // `AverInt` field and the facts the context was built with.
        let (carriers, ctors, notes) = carrier::i64_carriers(ctx, &prog);
        carrier_notes = notes;
        // The calls emitted outside any function body are callers too.
        let free = free_calls::collect(ctx, &prog);
        let (prog, facts) = crate::ir::mir::optimize::bare_i64_rewrite::rewrite_for_rust_with_facts(
            prog,
            &boxed,
            &carriers,
            Some(&free),
        );
        // The emitter reads the facts the rewrite placed its boundaries by,
        // which know the carriers and the ranges callers pass.
        ctx.bare_i64 = facts;
        ctx.rust_i64_carriers = carriers;
        ctx.rust_i64_carrier_ctors = ctors;
        ctx.mir_program = Some(prog);
        boxing_notes = perf_notes::boxing(ctx);
        arg_order::bind_computed_arguments(ctx);
        ctx.rust_replaced_only_fields = ctx
            .mir_program
            .as_ref()
            .map(crate::ir::mir::field_moves::replaced_only_fields)
            .unwrap_or_default();
        // The by-value facts ask which sums have deferred calls: a match
        // never takes the fields out of a node of one.
        ctx.rust_lazy_sums = from_mir::compute_lazy_sums(ctx);
        ctx.rust_lent_strings = from_mir::compute_lent_strings(ctx);
        ctx.rust_lent_spines = from_mir::compute_lent_spines(ctx);
        ctx.rust_owned_record_params = from_mir::compute_owned_record_params(ctx);
        ctx.rust_counted_records = counted_records::compute(ctx);
        ctx.rust_lent_options = lent_option::compute(ctx);
        ctx.rust_forced_inline = forced_inline::compute(ctx);
        ctx.rust_knowing = knowing::compute(ctx);
        ctx.rust_field_layout = field_layout::compute(ctx);
        speculation::choose_wrapped(ctx);
        ctx.rust_dual_fns = from_mir::compute_dual_fns(ctx);
        lent_result::compute_checked(ctx);
    }
    let has_embedded_policy = ctx.policy.is_some();
    let has_runtime_policy = ctx.runtime_policy_from_env;
    let embedded_independence_cancel = ctx
        .policy
        .as_ref()
        .is_some_and(|config| config.independence_mode == crate::config::IndependenceMode::Cancel);
    let used_services = detect_used_services(ctx);
    let has_provider_runtime = !required_provider_operations.is_empty();
    // A program that reaches a capability is emitted as a library crate (the
    // native provider host boundary: a host binary of its own can install
    // bindings and call the generated functions) plus a thin `src/main.rs`
    // that links that library. The program is compiled once, in the library;
    // the binary only adds the entry point. A self-host meta-runtime is the
    // exception: its `src/main.rs` is also built as a binary target of the
    // compiler's own package, which cannot link a second library crate, so it
    // stays one self-contained binary crate.
    let library_crate = (has_provider_runtime && !ctx.emit_self_host_support)
        .then(|| ctx.project_name.replace('-', "_"));
    // The job kinds this program answers itself, resolved against the MIR
    // this transpile is about to emit: the borrow mask of a bound function is
    // a property of the emitted signature, so it is read after the ownership
    // and representation rewrites above have run.
    let work_kinds = provider::plan_work_kinds(ctx, &provider_composition.work_kinds);
    let needs_tcp_types = needs_named_type(ctx, "Tcp.Connection");
    // Oracle-proof stub fns take a leading `BranchPath` param. They are
    // emitted as dead-at-runtime fns (module-level fns emit regardless of
    // reachability), so the type must be in scope to compile.
    let needs_branch_path = needs_named_type(ctx, "BranchPath");

    let has_tcp_runtime = used_services.contains("Tcp");
    let has_tcp_types =
        (has_tcp_runtime || needs_tcp_types) && ctx.capabilities.contract("Tcp").is_none();
    let has_http_request_types = needs_named_type(ctx, "HttpRequest");

    // Root dispatch consumes the canonical resolved declaration. Resolve
    // `main` once by entry-scope identity and keep the AST lookup only for the
    // construction invariant below; no emitter receives the raw declaration.
    let main_fn = ctx.fn_defs.iter().find(|fd| fd.name == "main");
    let resolved_main_fn = ctx
        .symbol_table
        .fn_id_of(&crate::ir::FnKey::entry("main"))
        .and_then(|id| ctx.resolved_program.fn_by_id(id));
    debug_assert_eq!(
        main_fn.is_some(),
        resolved_main_fn.is_some(),
        "ctx.fn_defs and ctx.resolved_program.entry_fns() must agree on \
         main fn presence (epic #170 Phase 1 invariant)"
    );
    let top_level_stmts: Vec<_> = ctx
        .items
        .iter()
        .filter_map(|item| {
            if let TopLevel::Stmt(stmt) = item {
                Some(stmt)
            } else {
                None
            }
        })
        .collect();
    let verify_blocks: Vec<_> = ctx
        .items
        .iter()
        .filter_map(|item| {
            if let TopLevel::Verify(vb) = item {
                Some(&**vb)
            } else {
                None
            }
        })
        .collect();

    let mut files = vec![
        (
            "README.md".to_string(),
            project::generate_readme(&ctx.project_name),
        ),
        (
            "src/main.rs".to_string(),
            render_root_main(
                resolved_main_fn,
                has_embedded_policy,
                ctx.emit_replay_runtime,
                ctx.guest_entry.as_deref(),
                !verify_blocks.is_empty(),
                ctx.emit_self_host_support,
                has_provider_runtime.then_some(&provider_composition),
                library_crate.as_deref(),
            ),
        ),
        (
            "src/runtime_support.rs".to_string(),
            render_runtime_support(
                has_tcp_types,
                has_http_request_types,
                needs_branch_path,
                ctx.emit_replay_runtime,
                embedded_independence_cancel,
                (!ctx.rust_word_spec.twins.is_empty()).then(|| speculation::twin_items(ctx)),
            ),
        ),
    ];
    if let Some((_, root_main)) = files.iter_mut().find(|(path, _)| path == "src/main.rs") {
        project::declare_global_allocator(root_main, rust.allocator);
        project::exit_on_panic(root_main, rust.panic);
    }

    if has_provider_runtime {
        files.push((
            "src/provider_support.rs".to_string(),
            provider::generate_provider_runtime(
                &ctx.capabilities,
                &required_provider_operations,
                ctx.policy.as_ref().map(|config| config.tcp_settings),
                ctx.runtime_policy_from_env,
                &work_kinds,
                work_max_jobs,
                ctx.rust_freezes,
            ),
        ));
    }
    if library_crate.is_some() {
        files.push((
            "src/lib.rs".to_string(),
            render_root_library(has_embedded_policy, ctx.emit_replay_runtime),
        ));
    }

    if ctx.emit_self_host_support {
        files.push((
            "src/self_host_support.rs".to_string(),
            self_host::generate_self_host_support(),
        ));
    }

    if has_embedded_policy && let Some(config) = &ctx.policy {
        files.push((
            "src/policy_support.rs".to_string(),
            format!("{}\n", policy::generate_policy_runtime(config)),
        ));
    }

    if ctx.emit_replay_runtime {
        files.push((
            "src/replay_support.rs".to_string(),
            replay::generate_replay_runtime(replay::ReplayRuntimeOptions {
                has_embedded_policy,
                has_runtime_policy,
                has_tcp_types,
                has_http_request_types,
                embedded_independence_cancel,
                standard_capabilities: ctx
                    .capabilities
                    .contracts()
                    .filter(|contract| crate::stdlib::is_standard_capability(&contract.module))
                    .map(|contract| contract.module.clone())
                    .collect(),
                has_provider_runtime,
                capability_operations: ctx
                    .capabilities
                    .operations()
                    .map(|operation| (operation.canonical_name.clone(), operation.module.clone()))
                    .collect(),
                live_replay_capabilities: {
                    let mut live = std::collections::BTreeSet::new();
                    for name in &required_provider_operations {
                        let Some(operation) = ctx.capabilities.operation(name) else {
                            continue;
                        };
                        let is_pure =
                            ctx.capabilities
                                .contract(&operation.module)
                                .is_some_and(|contract| {
                                    contract.semantics
                                        == crate::capability::CapabilitySemantics::Pure
                                });
                        if is_pure
                            || operation.replay
                                == Some(crate::capability::ReplaySemantics::Reissued)
                        {
                            live.insert(operation.module.clone());
                        }
                    }
                    live.into_iter().collect()
                },
                // A binary with a guest entry runs a program it is handed, not
                // the one it was compiled from; the host names that program
                // through AVER_REPLAY_PROGRAM_FILE / AVER_REPLAY_MODULE_ROOT.
                recorded_source: ctx
                    .recorded_source
                    .clone()
                    .filter(|_| ctx.guest_entry.is_none()),
            }),
        ));
    }

    if !verify_blocks.is_empty() {
        files.push((
            "src/verify.rs".to_string(),
            render_verify_module(&verify_blocks, ctx),
        ));
    }

    let mut rust_modules: Vec<(Vec<String>, String)> = Vec::new();
    rust_modules.push((
        vec!["entry".to_string()],
        render_generated_module(entry_module_sections(
            ctx,
            resolved_main_fn,
            &top_level_stmts,
        )),
    ));

    for i in 0..ctx.modules.len() {
        let module = &ctx.modules[i];
        let segments = module_prefix_to_rust_segments(&module.prefix);
        rust_modules.push((
            segments,
            render_generated_module(module_sections(module, ctx)),
        ));
    }
    files.extend(synthesize_rust_module_cascade(
        "src/aver_generated",
        &rust_modules,
    ));
    // Last, once every `==` the program has is written: the manifest turns
    // on equality classes only for code that calls `node_classed`.
    files.push((
        "Cargo.toml".to_string(),
        project::generate_cargo_toml(
            &ctx.project_name,
            &used_services,
            has_embedded_policy,
            has_runtime_policy,
            ctx.emit_replay_runtime,
            &provider_composition,
            library_crate.is_some(),
            rust,
            ctx.single_thread,
            ctx.rust_classed_eq.get(),
        ),
    ));
    files.sort_by(|left, right| left.0.cmp(&right.0));

    ProjectOutput {
        files,
        substituted_compile_errors: ctx.substituted_compile_errors.borrow().clone(),
        omitted_verify_cases: ctx.omitted_verify_cases.borrow().clone(),
        notes: carrier_notes,
        perf_notes: perf_notes::collect(ctx, boxing_notes),
        law_claims: Vec::new(),
        threads: threads_choice,
    }
}

/// The library crate of a program that reaches a capability: every generated
/// module, plus the provider entry points a native host binary installs
/// bindings through. `src/main.rs` is then a thin binary over it.
fn render_root_library(has_policy: bool, has_replay: bool) -> String {
    let mut sections = vec![
        "#![allow(unused_variables, unused_mut, dead_code, unused_imports, unused_parens, non_snake_case, non_camel_case_types, unreachable_patterns, hidden_glob_reexports)]".to_string(),
        "// Aver Rust library emission — native provider host boundary".to_string(),
        "#[macro_use] extern crate aver_rt;".to_string(),
        "pub use ::aver_rt::AverMap as HashMap;".to_string(),
        "pub use ::aver_rt::AverStr;".to_string(),
        "pub use ::aver_rt::Buffer;".to_string(),
        "pub use ::aver_rt::ByteBuilder;".to_string(),
        String::new(),
        "mod runtime_support;".to_string(),
        "pub use runtime_support::*;".to_string(),
    ];
    if has_policy {
        sections.push(String::new());
        sections.push("mod policy_support;".to_string());
        sections.push("pub use policy_support::*;".to_string());
    }
    if has_replay {
        sections.push(String::new());
        sections.push("mod replay_support;".to_string());
        sections.push("pub use replay_support::*;".to_string());
    }
    sections.push(String::new());
    sections.push("pub mod provider_support;".to_string());
    sections.push(
        "pub use provider_support::{install_provider_bindings, install_provider_bindings_exact, preflight_required_providers};"
            .to_string(),
    );
    sections.push(String::new());
    sections.push("pub mod aver_generated;".to_string());
    sections.push(String::new());
    sections.join("\n")
}

#[allow(clippy::too_many_arguments)]
fn render_root_main(
    main_fn: Option<&crate::ir::hir::ResolvedFnDef>,
    has_policy: bool,
    has_replay: bool,
    guest_entry: Option<&str>,
    has_verify: bool,
    has_self_host_support: bool,
    provider_composition: Option<&composition::ProviderComposition>,
    library_crate: Option<&str>,
) -> String {
    let has_provider_runtime = provider_composition.is_some();
    let mut sections = vec![
        "#![allow(unused_variables, unused_mut, dead_code, unused_imports, unused_parens, non_snake_case, non_camel_case_types, unreachable_patterns, hidden_glob_reexports)]".to_string(),
        "// Aver Rust emission".to_string(),
        "#[macro_use] extern crate aver_rt;".to_string(),
    ];

    if let Some(library_crate) = library_crate {
        // The program lives in the library crate; the binary names it once
        // and reaches every generated module and support item through it.
        sections.push(format!("pub use {library_crate}::*;"));
    } else {
        sections.extend([
            "pub use ::aver_rt::AverMap as HashMap;".to_string(),
            "pub use ::aver_rt::AverStr;".to_string(),
            "pub use ::aver_rt::Buffer;".to_string(),
            "pub use ::aver_rt::ByteBuilder;".to_string(),
            String::new(),
            "mod runtime_support;".to_string(),
            "pub use runtime_support::*;".to_string(),
        ]);

        if has_policy {
            sections.push(String::new());
            sections.push("mod policy_support;".to_string());
            sections.push("pub use policy_support::*;".to_string());
        }

        if has_replay {
            sections.push(String::new());
            sections.push("mod replay_support;".to_string());
            sections.push("pub use replay_support::*;".to_string());
        }

        if has_self_host_support {
            sections.push(String::new());
            sections.push("mod self_host_support;".to_string());
        }

        if provider_composition.is_some() {
            sections.push(String::new());
            sections.push("pub mod provider_support;".to_string());
            sections.push(
                "pub use provider_support::{install_provider_bindings, install_provider_bindings_exact};"
                    .to_string(),
            );
        }
    }

    if let Some(provider_composition) = provider_composition {
        sections.push(String::new());
        sections.extend(provider_composition.render_bootstrap());
    }

    if library_crate.is_none() {
        sections.push(String::new());
        sections.push("pub mod aver_generated;".to_string());
    }

    if has_verify {
        sections.push(String::new());
        sections.push("#[cfg(test)]".to_string());
        sections.push("mod verify;".to_string());
    }

    // Every shape of `main` runs on a thread with `aver_rt::THREAD_STACK_BYTES`
    // of stack, so deep recursion has the same room whatever `main` returns.
    sections.push(String::new());
    let returns_result = main_fn.is_some_and(|fd| matches!(&fd.return_type, Type::Result(_, _)));
    let result_unit_string = main_fn.is_some_and(|fd| {
        matches!(
            &fd.return_type,
            Type::Result(ok, err)
                if matches!(ok.as_ref(), Type::Unit) && matches!(err.as_ref(), Type::Str)
        )
    });
    // `aver bench --target rust` sets `AVER_BENCH_ITER` (and optionally
    // `AVER_BENCH_WARMUP`) to drive an in-process benchmark loop that
    // calls `aver_generated::entry::main` N times under one process.
    // Spawning the binary per-iter from the host harness floors at
    // ~2–3 ms macOS process-spawn cost and reports pure noise on any
    // workload below ~1 ms (`fib`, `factorial`, `record`). One env-var
    // read on process start when unset; zero generated complexity in
    // the user's main body.
    //
    // Past that loop `main` runs once, so its tail may end the process
    // (`aver_rt::exit_after_main`) instead of freeing what it holds. A
    // recording run keeps the normal return: the recording is written after.
    let bench_dispatch_lines = |replay_scope: bool| -> Vec<String> {
        let user_call = if replay_scope {
            "aver_replay::with_guest_scope(\"main\", serde_json::Value::Null, aver_generated::entry::main)"
        } else {
            "aver_generated::entry::main()"
        };
        let mut lines = vec![
            "    if let Ok(n_str) = std::env::var(\"AVER_BENCH_ITER\") {".to_string(),
            "        let n: usize = n_str.parse().unwrap_or(0);".to_string(),
            "        let warmup: usize = std::env::var(\"AVER_BENCH_WARMUP\").ok().and_then(|s| s.parse().ok()).unwrap_or(0);".to_string(),
            "        for _ in 0..warmup {".to_string(),
            format!("            let _ = std::hint::black_box({});", user_call),
            "        }".to_string(),
            "        for _ in 0..n {".to_string(),
            "            let t = std::time::Instant::now();".to_string(),
            format!("            let _ = std::hint::black_box({});", user_call),
            "            eprintln!(\"__bench_iter_ms__: {}\", t.elapsed().as_secs_f64() * 1000.0);".to_string(),
            "        }".to_string(),
            "        std::process::exit(0);".to_string(),
            "    }".to_string(),
        ];
        if !has_replay {
            lines.push("    aver_rt::allow_exit_after_main();".to_string());
        }
        lines
    };
    if returns_result {
        if result_unit_string {
            let result = syntax::generated_ident("result");
            sections.push("fn main() {".to_string());
            if has_provider_runtime {
                sections.push("    if let Err(error) = bootstrap_provider_bindings() { eprintln!(\"{}\", error); std::process::exit(1); }".to_string());
            }
            sections.extend(bench_dispatch_lines(has_replay && guest_entry.is_none()));
            sections.push("    let child = std::thread::Builder::new()".to_string());
            sections.push("        .stack_size(aver_rt::THREAD_STACK_BYTES)".to_string());
            if has_replay && guest_entry.is_none() {
                sections.push("        .spawn(|| {".to_string());
                sections.push(format!("            let {result} = aver_replay::with_guest_scope(\"main\", serde_json::Value::Null, aver_generated::entry::main);"));
                sections.push(format!("            {result}.map_err(|e| e.to_string())"));
                sections.push("        })".to_string());
            } else {
                sections.push("        .spawn(|| {".to_string());
                sections.push(format!(
                    "            let {result} = aver_generated::entry::main();"
                ));
                sections.push(format!("            {result}.map_err(|e| e.to_string())"));
                sections.push("        })".to_string());
            }
            sections.push("        .expect(\"thread spawn\");".to_string());
            sections.push("    match child.join().expect(\"thread join\") {".to_string());
            sections.push("        Ok(()) => {}".to_string());
            sections.push("        Err(e) => {".to_string());
            sections.push("            eprintln!(\"{}\", e);".to_string());
            sections.push("            std::process::exit(1);".to_string());
            sections.push("        }".to_string());
            sections.push("    }".to_string());
        } else {
            let ret_type = types::type_to_rust(&main_fn.unwrap().return_type);
            sections.push(format!("fn main() -> {} {{", ret_type));
            if has_provider_runtime {
                sections.push("    bootstrap_provider_bindings().unwrap_or_else(|error| panic!(\"{}\", error));".to_string());
            }
            sections.extend(bench_dispatch_lines(has_replay && guest_entry.is_none()));
            // The same big-stack thread as every other `main`; the result
            // crosses back and is returned as before.
            sections.push("    std::thread::Builder::new()".to_string());
            sections.push("        .stack_size(aver_rt::THREAD_STACK_BYTES)".to_string());
            if has_replay && guest_entry.is_none() {
                sections.push("        .spawn(|| aver_replay::with_guest_scope(\"main\", serde_json::Value::Null, aver_generated::entry::main))".to_string());
            } else {
                sections.push("        .spawn(aver_generated::entry::main)".to_string());
            }
            sections.push("        .expect(\"thread spawn\")".to_string());
            sections.push("        .join()".to_string());
            sections.push("        .expect(\"thread join\")".to_string());
        }
    } else {
        sections.push("fn main() {".to_string());
        if has_provider_runtime {
            sections.push("    if let Err(error) = bootstrap_provider_bindings() { eprintln!(\"{}\", error); std::process::exit(1); }".to_string());
        }
        if main_fn.is_some() {
            sections.extend(bench_dispatch_lines(has_replay && guest_entry.is_none()));
            sections.push("    let child = std::thread::Builder::new()".to_string());
            sections.push("        .stack_size(aver_rt::THREAD_STACK_BYTES)".to_string());
            if has_replay && guest_entry.is_none() {
                sections.push("        .spawn(|| aver_replay::with_guest_scope(\"main\", serde_json::Value::Null, || aver_generated::entry::main()))".to_string());
            } else {
                sections.push("        .spawn(|| aver_generated::entry::main())".to_string());
            }
            sections.push("        .expect(\"thread spawn\");".to_string());
            if main_fn.is_some_and(|fd| fd.return_type == Type::Int) {
                // `main -> Int` names the process exit status.
                sections.push("    let code = child.join().expect(\"thread join\");".to_string());
                sections
                    .push("    std::process::exit(aver_rt::main_exit_status(&code));".to_string());
            } else {
                sections.push("    child.join().expect(\"thread join\");".to_string());
            }
        }
    }
    sections.push("}".to_string());
    sections.push(String::new());

    sections.join("\n")
}

fn render_runtime_support(
    has_tcp_types: bool,
    has_http_request_types: bool,
    needs_branch_path: bool,
    has_replay: bool,
    embedded_independence_cancel: bool,
    word_twins: Option<String>,
) -> String {
    let mut sections = vec![runtime::generate_runtime(
        has_replay,
        embedded_independence_cancel,
    )];
    if has_tcp_types {
        sections.push(runtime::generate_tcp_types());
    }
    if has_http_request_types {
        sections.push(runtime::generate_http_request_types());
    }
    if needs_branch_path {
        sections.push(runtime::generate_branch_path_types());
    }
    if let Some(twins) = word_twins {
        sections.push(twins);
    }
    format!("{}\n", sections.join("\n\n"))
}

fn render_verify_module(
    verify_blocks: &[&crate::ast::VerifyBlock],
    ctx: &CodegenContext,
) -> String {
    [
        "#[allow(unused_imports)]".to_string(),
        "use crate::*;".to_string(),
        "#[allow(unused_imports)]".to_string(),
        "use crate::aver_generated::entry::*;".to_string(),
        String::new(),
        toplevel::emit_verify_blocks(verify_blocks, ctx),
        String::new(),
    ]
    .join("\n")
}

/// Render one generated Aver module.
///
/// Dependency symbols are deliberately absent from this module's lexical
/// scope. Calls and types cross a module boundary only through paths rendered
/// from `FnId` / `TypeId`; importing dependency contents here would recreate a
/// second, bare-name lookup mechanism beside the resolved symbol table.
fn render_generated_module(sections: Vec<String>) -> String {
    if sections.is_empty() {
        String::new()
    } else {
        let mut lines = vec![
            "#[allow(unused_imports)]".to_string(),
            "use crate::*;".to_string(),
        ];
        lines.push(String::new());
        lines.push(sections.join("\n\n"));
        lines.push(String::new());
        lines.join("\n")
    }
}

/// Emit one mutual-TCO block (enum + trampoline + wrappers) via the MIR
/// walker. The HIR emitter is gone (rust-on-MIR W6/Stage-3): every
/// member resolves to a `(MirFn, ResolvedFnDef)` pair and the trampoline
/// is synthesized all-or-nothing from MIR. A member missing a `MirFn` /
/// `ResolvedFnDef`, or a `None` from the walker, is a hard codegen error
/// (`compile_error!` in the wrapper) — never a panic and never a silent
/// drop. TCO is verified behaviorally (build + run vs VM + self-host
/// regen), not by byte-parity.
fn emit_mutual_tco_block_routed(
    group_id: usize,
    group_fns: &[&crate::ir::hir::ResolvedFnDef],
    ctx: &CodegenContext,
    scope: Option<&str>,
    visibility: &str,
) -> String {
    // Every member already carries its canonical FnId. MIR lookup is the
    // only remaining join and cannot accidentally cross a same-name scope.
    let mir_fns: Option<Vec<&crate::ir::mir::MirFn>> =
        ctx.mir_program.as_ref().and_then(|program| {
            group_fns
                .iter()
                .map(|fd| program.fn_by_id(fd.fn_id))
                .collect()
        });
    let code = mir_fns.and_then(|mir_fns| {
        from_mir::emit_mir_mutual_tco_block(group_id, group_fns, &mir_fns, ctx, scope, visibility)
    });
    code.unwrap_or_else(|| {
        let names = group_fns
            .iter()
            .map(|fd| fd.name.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        // A trampoline is all-or-nothing, so one member's unclassified name
        // takes the whole group with it. Report that name rather than the
        // roster: the roster is what the reporter of #1076 was handed, and
        // it points at every function except the one at fault.
        let diagnostic = group_fns
            .iter()
            .filter_map(|fd| toplevel::unresolved_name_reason(fd, scope))
            .next();
        // Same classification rule as `emit_codegen_error_expr`: an
        // unresolved name is the program's problem, anything else is this
        // backend's.
        let (cause, message) = match diagnostic {
            Some(message) => (crate::codegen::CompileErrorCause::Program, message),
            None => (
                crate::codegen::CompileErrorCause::BackendGap,
                format!("MIR walker could not render mutual-TCO block [{names}]"),
            ),
        };
        ctx.substituted_compile_errors
            .borrow_mut()
            .push(crate::codegen::SubstitutedCompileError {
                cause,
                message: message.clone(),
            });
        let helper = syntax::generated_ident(&format!("mutual_tco_block_{group_id}_render_error"));
        format!(
            "{}fn {}() {{ compile_error!({:?}); }}",
            visibility, helper, message
        )
    })
}

fn missing_resolved_fn_error(fd: &FnDef, scope: Option<&str>, ctx: &CodegenContext) -> String {
    let qualified = scope
        .map(|prefix| format!("{prefix}.{}", fd.name))
        .unwrap_or_else(|| fd.name.clone());
    let message = format!(
        "Rust codegen requires resolved HIR for function `{qualified}`; \
         all synthesis and rewriting must finish before CodegenContext is built"
    );
    // A pipeline invariant this backend depends on and did not get — the
    // program is not at fault.
    ctx.substituted_compile_errors
        .borrow_mut()
        .push(crate::codegen::SubstitutedCompileError {
            cause: crate::codegen::CompileErrorCause::BackendGap,
            message: message.clone(),
        });
    format!("compile_error!({message:?});")
}

fn entry_module_sections(
    ctx: &CodegenContext,
    main_fn: Option<&crate::ir::hir::ResolvedFnDef>,
    top_level_stmts: &[&crate::ast::Stmt],
) -> Vec<String> {
    let mut sections = Vec::new();

    let wait_key = wait_key_type(ctx);
    for td in &ctx.type_defs {
        if is_shared_runtime_type(td) {
            continue;
        }
        sections.push(toplevel::emit_public_type_def(td, ctx));
        // A wait set's key crosses to the provider, so the program's own key
        // type needs the same boundary codec a capability's boundary type
        // gets. The provider never reads a key; the codec is what carries it
        // out and back.
        if is_wait_key_type_def(wait_key.as_ref(), td, None) {
            sections.push(provider::emit_represented_type_codec("", td, ctx));
        }
        if ctx.emit_replay_runtime {
            sections.push(replay::emit_replay_value_impl(
                td,
                uses_packed(ctx, crate::codegen::common::type_def_name(td)),
                ctx,
                None,
            ));
        }
    }

    let process_drivers: std::collections::HashSet<&str> = ctx
        .items
        .iter()
        .filter_map(|item| match item {
            TopLevel::Verify(block) => Some(&**block),
            _ => None,
        })
        .flat_map(|block| block.process_driver_names())
        .collect();
    // Detect mutual TCO groups directly from resolved tail-call identities.
    let non_main_fns: Vec<&crate::ir::hir::ResolvedFnDef> = ctx
        .resolved_program
        .entry_fns()
        .filter(|fd| fd.name != "main" && !process_drivers.contains(fd.name.as_str()))
        .collect();
    let mutual_groups = toplevel::find_mutual_tco_groups(&non_main_fns);

    for (group_id, group_indices) in mutual_groups.iter().enumerate() {
        let group_fns: Vec<&crate::ir::hir::ResolvedFnDef> =
            group_indices.iter().map(|&idx| non_main_fns[idx]).collect();
        sections.push(emit_mutual_tco_block_routed(
            group_id + 1,
            &group_fns,
            ctx,
            None,
            "pub ",
        ));
    }

    // Epic #170 Phase 4: emit each entry fn from a paired
    // (`&FnDef`, `&ResolvedFnDef`) input. The AST view carries
    // source-shape metadata the emitter still reads (param
    // annotations, effects), the resolved view carries the body the
    // expr emitter walks. `ctx.resolved_program.fn_by_id(fn_id)`
    // is the identity-keyed lookup — no bare-name walk over the
    // resolved list.
    for fd in &ctx.fn_defs {
        if fd.name == "main" || process_drivers.contains(fd.name.as_str()) {
            continue;
        }
        let Some(fn_id) = crate::codegen::common::fn_id_for_decl(ctx, fd) else {
            sections.push(missing_resolved_fn_error(fd, None, ctx));
            continue;
        };
        let is_mutual = ctx.mutual_tco_members.contains(&fn_id);
        if is_mutual {
            continue;
        }
        let Some(resolved_fd) = ctx.resolved_program.fn_by_id(fn_id) else {
            sections.push(missing_resolved_fn_error(fd, None, ctx));
            continue;
        };
        sections.push(toplevel::emit_public_fn_def(fd, resolved_fd, ctx, None));
    }
    sections.extend(knowing::emit_helpers(None, ctx));
    sections.extend(knowing::trusted_mark(ctx));

    let binding_getters = from_mir::emit_module_binding_getters(None, ctx);
    if !binding_getters.is_empty() {
        sections.push(binding_getters);
    }

    if main_fn.is_some() || !top_level_stmts.is_empty() {
        sections.push(toplevel::emit_public_main(main_fn, top_level_stmts, ctx));
    }

    sections
}

fn module_sections(module: &crate::codegen::ModuleInfo, ctx: &CodegenContext) -> Vec<String> {
    let mut sections = Vec::new();
    // One reading for the whole module: the answer is a property of the
    // program, not of the type definition being emitted.
    let wait_key = wait_key_type(ctx);

    if let Some(resource_types) =
        provider::resource_types_by_module(&ctx.capabilities).get(&module.prefix)
    {
        for name in resource_types {
            sections.push(provider::emit_resource_type(
                &module.prefix,
                name,
                ctx.emit_replay_runtime,
            ));
        }
    }

    for td in &module.type_defs {
        if is_shared_runtime_type(td) {
            continue;
        }
        sections.push(toplevel::emit_public_type_def(td, ctx));
        let canonical = format!(
            "{}.{}",
            module.prefix,
            crate::codegen::common::type_def_name(td)
        );
        if canonical == "Bytes.Bytes" && ctx.capabilities.uses_standard_bytes() {
            sections.push(provider::emit_standard_bytes_codec(uses_packed_u8(
                ctx, "Bytes",
            )));
        }
        if ctx.capabilities.boundary_type(&canonical).is_some()
            || is_wait_key_type_def(wait_key.as_ref(), td, Some(&module.prefix))
        {
            sections.push(provider::emit_represented_type_codec(
                &module.prefix,
                td,
                ctx,
            ));
        }
        if ctx.emit_replay_runtime {
            sections.push(replay::emit_replay_value_impl(
                td,
                uses_packed(ctx, crate::codegen::common::type_def_name(td)),
                ctx,
                Some(&module.prefix),
            ));
        }
    }

    // Capability hostile profiles are executable specifications, not runtime
    // implementation.  Drop their full model-only closure here, at the
    // runtime-backend boundary.  The capability registry preserves helpers
    // that are also reachable from an exported ordinary function.
    let mut verification_only_fns = ctx.capabilities.verification_only_function_names(
        &module.prefix,
        &module.fn_defs,
        &module.exposes,
    );
    verification_only_fns.extend(
        module
            .verify_blocks
            .iter()
            .flat_map(|block| block.process_driver_names().map(str::to_owned)),
    );
    let fn_refs: Vec<&crate::ir::hir::ResolvedFnDef> = ctx
        .resolved_program
        .module_fns(&module.prefix)
        .filter(|fd| !verification_only_fns.contains(&fd.name))
        .collect();
    let mutual_groups = toplevel::find_mutual_tco_groups(&fn_refs);

    for (group_id, group_indices) in mutual_groups.iter().enumerate() {
        let group_fns: Vec<&crate::ir::hir::ResolvedFnDef> =
            group_indices.iter().map(|&idx| fn_refs[idx]).collect();
        sections.push(emit_mutual_tco_block_routed(
            group_id + 1,
            &group_fns,
            ctx,
            Some(&module.prefix),
            "pub ",
        ));
    }

    for fd in &module.fn_defs {
        if verification_only_fns.contains(&fd.name) {
            continue;
        }
        let Some(fn_id) = crate::codegen::common::fn_id_for_decl(ctx, fd) else {
            sections.push(missing_resolved_fn_error(fd, Some(&module.prefix), ctx));
            continue;
        };
        if ctx.mutual_tco_members.contains(&fn_id) {
            continue;
        }
        let Some(resolved_fd) = ctx.resolved_program.fn_by_id(fn_id) else {
            sections.push(missing_resolved_fn_error(fd, Some(&module.prefix), ctx));
            continue;
        };
        sections.push(toplevel::emit_public_fn_def(
            fd,
            resolved_fd,
            ctx,
            Some(&module.prefix),
        ));
    }
    sections.extend(knowing::emit_helpers(Some(&module.prefix), ctx));

    let binding_getters = from_mir::emit_module_binding_getters(Some(&module.prefix), ctx);
    if !binding_getters.is_empty() {
        sections.push(binding_getters);
    }

    sections
}

/// Services whose operations run no Aver code on a thread of their own,
/// the only ones a single-thread build (`[rust] threads = "one"`) may use.
const SINGLE_THREAD_SERVICES: &[&str] = &[
    "Args", "Console", "Disk", "Env", "Random", "Terminal", "Time",
];

/// Why a program cannot be built to run on one thread, if it cannot: it
/// records or replays its effects, loads its policy when it starts, or uses
/// a service that may run Aver code on threads of its own.
fn single_thread_refusal(ctx: &CodegenContext, services: &HashSet<String>) -> Option<String> {
    if ctx.emit_replay_runtime || ctx.runtime_policy_from_env {
        return Some("--with-replay and --policy runtime keep scoped state per thread".to_string());
    }
    let mut others: Vec<&str> = services
        .iter()
        .map(|service| service.split_once('.').map_or(service.as_str(), |(s, _)| s))
        .filter(|name| !SINGLE_THREAD_SERVICES.contains(name))
        .collect();
    others.sort_unstable();
    others.dedup();
    if others.is_empty() {
        None
    } else {
        Some(format!(
            "the program uses {}, which may run Aver code on threads of its own; one thread allows only {}",
            others.join(", "),
            SINGLE_THREAD_SERVICES.join(", ")
        ))
    }
}

/// What makes a build for `[rust] threads = "auto"` run on many threads: the
/// first construct of the program, entry first and then its modules in
/// order, that runs Aver code on a thread other than `main`'s and the one
/// `main` joins. `None` when there is none, and the program is built for one
/// thread.
///
/// - `--with-replay` / `--policy runtime`, and a service other than
///   [`SINGLE_THREAD_SERVICES`]: what a one-thread build refuses
///   ([`single_thread_refusal`]).
/// - An independent product `(a, b)!` / `(a, b)?!`. A one-thread build runs
///   it in sequence, so this is for speed, not soundness: the program asked
///   for its branches to be able to run at once.
///
/// Verify cases are not among them. `cargo test` runs them on threads of
/// their own, but in a one-thread build each case holds
/// `aver_rt::one_case_at_a_time` while it runs, so they run one after
/// another, ordered as the program's threads are by `join`.
fn first_threaded_construct(ctx: &CodegenContext) -> Option<String> {
    use crate::ast::{Expr, Stmt};
    if ctx.emit_replay_runtime || ctx.runtime_policy_from_env {
        return Some("--with-replay or --policy runtime keeps scoped state per thread".to_string());
    }
    let place = |module: Option<&str>, line: usize| match module {
        None => format!("line {line}"),
        Some(module) => format!("module {module}, line {line}"),
    };
    let product_line = |expr: &crate::ast::Spanned<Expr>| {
        let mut line = None;
        crate::codegen::expr_walk::any(expr, &mut |e| {
            let found = matches!(e.node, Expr::IndependentProduct(..));
            if found {
                line = Some(e.line);
            }
            found
        });
        line
    };
    let product = |expr: &crate::ast::Spanned<Expr>, owner: &str, module: Option<&str>| {
        product_line(expr).map(|line| {
            format!(
                "the independent product in {owner} ({})",
                place(module, line)
            )
        })
    };
    let in_fn = |fd: &FnDef, module: Option<&str>| -> Option<String> {
        for effect in &fd.effects {
            let service = effect
                .node
                .split_once('.')
                .map_or(effect.node.as_str(), |(service, _)| service);
            if !SINGLE_THREAD_SERVICES.contains(&service) {
                return Some(format!(
                    "fn {} uses {} ({}), which may run Aver code on threads of its own",
                    fd.name,
                    effect.node,
                    place(module, effect.line)
                ));
            }
        }
        fd.body.stmts().iter().find_map(|stmt| match stmt {
            Stmt::Binding(_, _, expr) | Stmt::Expr(expr) => {
                product(expr, &format!("fn {}", fd.name), module)
            }
        })
    };
    for item in &ctx.items {
        let found = match item {
            TopLevel::FnDef(fd) => in_fn(fd, None),
            TopLevel::Stmt(Stmt::Binding(name, _, expr)) => {
                product(expr, &format!("the binding `{name}`"), None)
            }
            TopLevel::Stmt(Stmt::Expr(expr)) => product(expr, "a top-level statement", None),
            _ => None,
        };
        if found.is_some() {
            return found;
        }
    }
    for module in &ctx.modules {
        let prefix = Some(module.prefix.as_str());
        for fd in &module.fn_defs {
            if let Some(found) = in_fn(fd, prefix) {
                return Some(found);
            }
        }
        for binding in &module.bindings {
            if let Some(found) = product(
                &binding.value,
                &format!("the binding `{}`", binding.name),
                prefix,
            ) {
                return Some(found);
            }
        }
    }
    None
}

/// Whether some function or binding of the program, or of a module it
/// uses, holds an independent product.
fn has_independent_product(ctx: &CodegenContext) -> bool {
    use crate::ast::{Expr, Stmt};
    let holds = |expr: &crate::ast::Spanned<Expr>| {
        crate::codegen::expr_walk::any(expr, &mut |e| {
            matches!(e.node, Expr::IndependentProduct(..))
        })
    };
    let in_fn = |fd: &FnDef| {
        fd.body.stmts().iter().any(|stmt| match stmt {
            Stmt::Binding(_, _, expr) | Stmt::Expr(expr) => holds(expr),
        })
    };
    ctx.items.iter().any(|item| match item {
        TopLevel::FnDef(fd) => in_fn(fd),
        TopLevel::Stmt(Stmt::Binding(_, _, expr)) | TopLevel::Stmt(Stmt::Expr(expr)) => holds(expr),
        _ => false,
    }) || ctx.modules.iter().any(|module| {
        module.fn_defs.iter().any(in_fn) || module.bindings.iter().any(|b| holds(&b.value))
    })
}

/// Detect which effectful services are used in the program (including modules).
fn detect_used_services(ctx: &CodegenContext) -> HashSet<String> {
    let mut services = HashSet::new();
    for item in &ctx.items {
        if let TopLevel::FnDef(fd) = item {
            for eff in &fd.effects {
                services.insert(eff.node.clone());
                if let Some((service, _)) = eff.node.split_once('.') {
                    services.insert(service.to_string());
                }
            }
        }
    }
    for module in &ctx.modules {
        for fd in &module.fn_defs {
            for eff in &fd.effects {
                services.insert(eff.node.clone());
                if let Some((service, _)) = eff.node.split_once('.') {
                    services.insert(service.to_string());
                }
            }
        }
    }
    services
}

fn is_shared_runtime_type(td: &TypeDef) -> bool {
    matches!(
        td,
        TypeDef::Product { name, .. }
            if name == "HttpRequest"
    )
}

fn needs_named_type(ctx: &CodegenContext, wanted: &str) -> bool {
    // Walks resolved fn defs (entry + every dep module). The wasm-gc
    // counterpart `items_reference_name` uses the same shape — a
    // substring scan over signature surface — so the discovery
    // semantics stay identical post #180 Phase 7 fn_sigs drop.
    let scan = |params: &[(String, Type)], ret: &Type| -> bool {
        params.iter().any(|(_, p)| type_contains_named(p, wanted))
            || type_contains_named(ret, wanted)
    };
    if ctx
        .resolved_program
        .entry_fns()
        .any(|rfd| scan(&rfd.params, &rfd.return_type))
    {
        return true;
    }
    ctx.resolved_program.modules.iter().any(|m| {
        m.fn_defs
            .iter()
            .any(|rfd| scan(&rfd.params, &rfd.return_type))
    })
}

// syntax-discovery-only: walks ALL fn signatures asking "does
// any param / return type contain a Named ref with this exact
// bare-string name?" Callers pass builtin record names
// (`"Http.Response"`, `"Tcp.Connection"`, `"Terminal.Size"`)
// whose typed registration carries no `id` — those refs are
// matched by the name surface they were declared with. The
// query is a discovery walk, not an identity decision.
fn type_contains_named(ty: &Type, wanted: &str) -> bool {
    match ty {
        Type::Named { name, .. } => name == wanted,
        Type::Result(ok, err) => {
            type_contains_named(ok, wanted) || type_contains_named(err, wanted)
        }
        Type::Option(inner) | Type::List(inner) | Type::Vector(inner) => {
            type_contains_named(inner, wanted)
        }
        Type::Tuple(items) => items.iter().any(|t| type_contains_named(t, wanted)),
        Type::Map(k, v) => type_contains_named(k, wanted) || type_contains_named(v, wanted),
        Type::Fn(params, ret, _effects) => {
            params.iter().any(|t| type_contains_named(t, wanted))
                || type_contains_named(ret, wanted)
        }
        Type::Int
        | Type::Float
        | Type::Str
        | Type::Bool
        | Type::Unit
        | Type::Invalid
        | Type::Var(_) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::from_mir::{MirEmitCtx, MirFnEmitPolicy};
    use super::ownership::{
        PROVIDER_RESOURCE_POLICY, ProviderResourcePolicy, RustValueMode, value_facts,
    };
    use super::{render_generated_module, synthesize_rust_module_cascade, transpile};
    use crate::ast::Spanned;
    use crate::codegen::build_context;
    use crate::ir::mir::{LocalId, MirExpr, MirLocal};
    use crate::source::parse_source;

    pub(super) fn ctx_from_source(
        source: &str,
        project_name: &str,
    ) -> crate::codegen::CodegenContext {
        let mut items = parse_source(source).expect("source should parse");
        // Run the canonical compiler pipeline exactly as the CLI
        // (`main::commands::compile`) does, so the in-process
        // `resolved_items` / `symbol_table` / `analysis` — and the MIR
        // `build_context` lowers from them — match the real pipeline.
        // The previous hand-rolled tco + typecheck + `resolve_program`
        // skipped the `last_use` and `analyze` stages, so its resolved
        // AST carried no `last_use` stamps; the per-fn MIR then diverged
        // from the CLI's (e.g. the `Option.withDefault(Vector.set(v, …),
        // v)` fusion's same-vector reads lost their last-use ownership),
        // silently testing a different MIR shape than production emits.
        let pipeline_result = crate::ir::pipeline::run(
            &mut items,
            crate::ir::PipelineConfig {
                typecheck: Some(crate::ir::TypecheckMode::Full { base_dir: None }),
                run_build_symbols: true,
                ..Default::default()
            },
        );
        let tc = pipeline_result.typecheck.expect("typecheck was requested");
        assert!(
            tc.errors.is_empty(),
            "source should typecheck without errors: {:?}",
            tc.errors
        );
        build_context(
            items,
            &tc,
            pipeline_result.analysis.as_ref(),
            project_name.to_string(),
            vec![],
            pipeline_result.symbol_table,
            pipeline_result.resolved_items,
        )
    }

    /// Multi-module ctx builder for cross-scope regression tests.
    /// `entry_src` is the entry-module source; `dep_sources` is a
    /// list of `(prefix, source)` for dep modules. The entry's
    /// `depends [...]` list must mention every dep prefix.
    fn ctx_from_multi(
        entry_src: &str,
        dep_sources: &[(&str, &str)],
        project_name: &str,
    ) -> crate::codegen::CodegenContext {
        let mut entry_items = parse_source(entry_src).expect("entry source should parse");
        crate::ir::pipeline::tco(&mut entry_items);

        // Build `LoadedModule` views for the typechecker (`WithLoaded`
        // mode walks the same shape an on-disk multi-file compile
        // produces, so the typechecker sees dep symbols without
        // touching the filesystem).
        let loaded: Vec<crate::source::LoadedModule> = dep_sources
            .iter()
            .map(|(prefix, src)| {
                let items = parse_source(src).expect("dep source should parse");
                crate::source::LoadedModule {
                    dep_name: prefix.to_string(),
                    items,
                    path: std::path::PathBuf::from(format!("{}.av", prefix)),
                    check_errors: Vec::new(),
                }
            })
            .collect();

        let modules: Vec<crate::codegen::ModuleInfo> = loaded
            .iter()
            .map(|lm| {
                let depends = lm
                    .items
                    .iter()
                    .find_map(|i| match i {
                        crate::ast::TopLevel::Module(m) => Some(m.depends.clone()),
                        _ => None,
                    })
                    .unwrap_or_default();
                let type_defs = lm
                    .items
                    .iter()
                    .filter_map(|i| match i {
                        crate::ast::TopLevel::TypeDef(td) => Some(td.clone()),
                        _ => None,
                    })
                    .collect();
                let fn_defs = lm
                    .items
                    .iter()
                    .filter_map(|i| match i {
                        crate::ast::TopLevel::FnDef(fd) => Some(fd.clone()),
                        _ => None,
                    })
                    .collect();
                let (capability_items, capability_semantics) =
                    crate::codegen::capability_metadata(&lm.items);
                let decl = crate::visibility::module_decl(&lm.items);
                crate::codegen::ModuleInfo {
                    bindings: crate::codegen::collect_module_bindings(&lm.items),
                    prefix: lm.dep_name.clone(),
                    depends,
                    exposes: decl.map(|d| d.exposes.clone()).unwrap_or_default(),
                    exposes_opaque: decl.map(|d| d.exposes_opaque.clone()).unwrap_or_default(),
                    type_defs,
                    fn_defs,
                    capability_items,
                    capability_semantics,
                    verify_blocks: crate::codegen::collect_verify_blocks(&lm.items),
                    verify_laws: crate::codegen::collect_verify_laws(&lm.items),
                    analysis: None,
                }
            })
            .collect();

        let tc = crate::ir::pipeline::typecheck(
            &entry_items,
            &crate::ir::TypecheckMode::WithLoaded(&loaded),
        );
        assert!(
            tc.errors.is_empty(),
            "entry+dep source should typecheck without errors: {:?}",
            tc.errors
        );
        let symbol_table = crate::ir::SymbolTable::build(&entry_items, &modules);
        let resolved_items = crate::ir::hir::resolve_program(&symbol_table, &entry_items);
        build_context(
            entry_items,
            &tc,
            None,
            project_name.to_string(),
            modules,
            symbol_table,
            resolved_items,
        )
    }

    fn generated_rust_entry_file(out: &crate::codegen::ProjectOutput) -> &str {
        out.files
            .iter()
            .find_map(|(name, content)| {
                (name == "src/aver_generated/entry/mod.rs").then_some(content.as_str())
            })
            .expect("expected generated Rust entry module")
    }

    pub(super) fn generated_file<'a>(
        out: &'a crate::codegen::ProjectOutput,
        path: &str,
    ) -> &'a str {
        out.files
            .iter()
            .find_map(|(name, content)| (name == path).then_some(content.as_str()))
            .unwrap_or_else(|| panic!("expected generated file '{}'", path))
    }

    #[test]
    fn capability_model_closure_is_omitted_from_runtime_rust() {
        let mut ctx = ctx_from_multi(
            r#"
module Entry
    depends [Clock]

fn main() -> Int
    Clock.visible()

verify main
    main() => 2
"#,
            &[(
                "Clock",
                r#"
module Clock
    kind = capability
    semantics = effectful
    exposes [now, visible]

operation now() -> Int
    oracle = generative
    replay = recorded
    hostile = [normal]

fn modelOnly() -> Int
    40

fn shared() -> Int
    2

fn normal(branch: BranchPath, call: Int) -> Int
    modelOnly() + shared()

fn visible() -> Int
    shared()
"#,
            )],
            "capability-model-runtime-boundary",
        );

        let out = transpile(&mut ctx);
        let clock = generated_file(&out, "src/aver_generated/clock/mod.rs");
        let verify = generated_file(&out, "src/verify.rs");

        assert!(clock.contains("pub fn visible("), "{clock}");
        assert!(clock.contains("pub fn shared("), "{clock}");
        assert!(!clock.contains("fn normal("), "{clock}");
        assert!(!clock.contains("fn modelOnly("), "{clock}");
        assert!(verify.contains("fn test_main_case_1()"), "{verify}");
    }

    #[test]
    fn cross_module_same_bare_name_fns_resolve_via_qualified_path() {
        // Epic #170 Phase 3: pins the architectural invariant that
        // Rust codegen distinguishes same-bare-name fns across the
        // entry module and a dep module by using the fully-qualified
        // path for cross-module calls. The entry's `helper(n)` body
        // is `n + 1`; the dep `Worker.helper(n)` body is `n + 100`.
        // The emitted Rust must:
        //   1. emit BOTH fn defs (one per module file)
        //   2. emit `Worker.walk` body as a fully-qualified call to
        //      `crate::aver_generated::worker::helper` — NOT a bare
        //      `helper(n)` that an in-scope item could silently
        //      mis-resolve.
        //   3. emit `main`'s `Worker.walk(20)` as a fully-qualified
        //      call too — same anti-shadow rule.
        let mut ctx = ctx_from_multi(
            r#"
module Entry
    depends [Worker]
    intent = "Entry with own same-bare 'helper'."
    effects []

fn helper(n: Int) -> Int
    n + 1

fn main() -> Int
    helper(10) + Worker.walk(20)
"#,
            &[(
                "Worker",
                r#"
module Worker
    exposes [walk]
    intent = "Worker module with same-bare 'helper'."
    effects []

fn helper(n: Int) -> Int
    n + 100

fn walk(n: Int) -> Int
    helper(n)
"#,
            )],
            "cross_module_helper",
        );

        let out = transpile(&mut ctx);

        let worker = generated_file(&out, "src/aver_generated/worker/mod.rs");
        assert!(
            worker.contains("pub fn helper"),
            "Worker module must emit its OWN helper:\n{worker}"
        );
        assert!(
            worker.contains("n.add_owned(&aver_rt::AverInt::from_i64(100))"),
            "Worker.helper body must keep its OWN literal (100):\n{worker}"
        );
        // Critical anti-shadow check: Worker.walk calls Worker.helper
        // through the canonical crate path, never bare `helper(n)`
        // (which could resolve to another item in scope).
        assert!(
            worker.contains("crate::aver_generated::worker::helper"),
            "Worker.walk must call its own helper via the canonical \
             crate path (not bare-name `helper(n)`):\n{worker}"
        );

        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("pub fn helper"),
            "Entry module must emit its OWN helper:\n{entry}"
        );
        assert!(
            entry.contains("n.add_owned(&aver_rt::AverInt::from_i64(1))"),
            "Entry.helper body must keep its OWN literal (1):\n{entry}"
        );
        // Entry's `Worker.walk(20)` must qualify through the crate
        // path too — bare `walk(20)` would also be ambiguous against
        // a hypothetical entry `walk`.
        assert!(
            entry.contains("crate::aver_generated::worker::walk"),
            "main()'s Worker.walk(20) must qualify through the \
             canonical crate path:\n{entry}"
        );
    }

    #[test]
    fn cross_module_same_bare_name_types_keep_distinct_rust_records() {
        let mut ctx = ctx_from_multi(
            r#"
module Entry
    depends [Worker]
    intent = "Entry and dependency own distinct Packet records."
    effects []

record Packet
    value: Int

fn entryValue(packet: Packet) -> Int
    packet.value

fn main() -> Int
    entryValue(Packet(value = 7)) + Worker.read(Worker.Packet(label = "abcd"))
"#,
            &[(
                "Worker",
                r#"
module Worker
    exposes [Packet, read]
    intent = "Dependency Packet deliberately shares the entry bare name."
    effects []

record Packet
    label: String

fn read(packet: Packet) -> Int
    String.len(packet.label)
"#,
            )],
            "cross_module_packet",
        );

        let out = transpile(&mut ctx);
        let worker = generated_file(&out, "src/aver_generated/worker/mod.rs");
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("struct Packet"), "{entry}");
        assert!(entry.contains("value:"), "{entry}");
        assert!(!entry.contains("pub label:"), "{entry}");
        assert!(worker.contains("struct Packet"), "{worker}");
        assert!(worker.contains("label:"), "{worker}");
        assert!(!worker.contains("pub value:"), "{worker}");
        assert!(
            entry.contains("crate::aver_generated::worker::Packet"),
            "dependency Packet construction must use its TypeId-owned module path:\n{entry}"
        );
    }

    #[test]
    fn emission_banner_appears_in_root_main() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Int
    1
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let root_main = generated_file(&out, "src/main.rs");

        assert!(root_main.contains("// Aver Rust emission"));
    }

    #[test]
    fn generated_module_does_not_open_dependency_namespaces() {
        let rendered = render_generated_module(vec!["pub fn demo() {}".to_string()]);

        assert!(!rendered.contains("use crate::aver_generated::"));
        assert!(rendered.contains("pub fn demo() {}"));
    }

    #[test]
    fn module_tree_files_do_not_reexport_children() {
        let modules = vec![(
            vec!["app".to_string(), "cli".to_string()],
            "pub fn run() {}".to_string(),
        )];
        let files = synthesize_rust_module_cascade("src/aver_generated", &modules);

        let root_mod = files
            .iter()
            .find(|(path, _)| path == "src/aver_generated/mod.rs")
            .map(|(_, content)| content)
            .expect("root mod.rs should exist");

        assert!(root_mod.contains("pub mod app;"));
        assert!(!root_mod.contains("pub use app::*;"));
    }

    #[test]
    fn list_cons_match_uses_cloned_uncons_fast_path_when_optimized() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn headPlusTailLen(xs: List<Int>) -> Int
    match xs
        [] -> 0
        [h, ..t] -> h + List.len(t)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // A borrowed list is matched through its borrow, without the
        // by-value macro and without cloning the list first, and the uncons
        // is the only look at it: no `is_empty` before, no panic after.
        assert!(
            entry.contains("match aver_rt::list_uncons_cloned(__list_subject) { Some((h, t)) =>")
        );
        assert!(!entry.contains("is_empty()"), "{entry}");
        assert!(!entry.contains("non-exhaustive list match"), "{entry}");
        assert!(!entry.contains("xs.clone()"));
    }

    #[test]
    fn a_lent_loop_param_walks_its_list_through_the_lent_rest() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn total(xs: List<Int>, acc: Int) -> Int
    match xs
        [] -> acc
        [x, ..rest] -> match x == 0
            true -> acc
            false -> total(rest, acc + x)

fn keep(xs: List<Int>, acc: Int) -> Int
    match xs
        [] -> acc
        [x, ..rest] -> keep(rest, acc + List.len(rest))

fn both(xs: List<Int>) -> Int
    total(xs, 0) + keep(xs, 0)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The rest the loop only rebinds its param to is lent by the node
        // that holds it: the param takes the borrow, and only an owned rest
        // (another shape of node) goes through the param's slot. (The list
        // is lent because a caller keeps it and the arm that stops reads no
        // rest: a loop that consumes its list on every path takes it apart
        // by value instead.)
        assert!(
            entry.contains("match aver_rt::list_uncons_lent(__list_subject) { Some((x, rest)) =>"),
            "{entry}"
        );
        assert!(
            entry.contains("match __tco0 { aver_rt::ListRest::Lent(__rest) => { xs = __rest; } aver_rt::ListRest::Owned(__rest) => { __hold0 = __rest; xs = &__hold0; } aver_rt::ListRest::Next => { if ::core::ptr::eq(xs, &__hold0) { aver_rt::list_step_rest(&mut __hold0); } else { __hold0 = aver_rt::list_rest(xs); } xs = &__hold0; } }"),
            "{entry}"
        );
        // A rest the arm reads elsewhere is a list value, as before.
        assert!(
            entry
                .contains("match aver_rt::list_uncons_cloned(__list_subject) { Some((x, rest)) =>"),
            "{entry}"
        );
        assert!(entry.contains("__hold0 = __tco0;"), "{entry}");
    }

    #[test]
    fn a_string_a_loop_only_reads_is_lent_along_the_calls_that_hand_it_on() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn digits(s: String, i: Int, acc: Int) -> Int
    match String.charAt(s, i)
        Option.Some("1") -> digits(s, i + 1, acc * 10 + 1)
        Option.Some("2") -> digits(s, i + 1, acc * 10 + 2)
        Option.Some(_) -> acc
        Option.None -> acc

fn after(s: String, i: Int) -> Int
    match String.startsWith(s, "x")
        true -> digits(s, i + 1, 0)
        false -> digits(s, i, 0)

fn keep(s: String) -> String
    s
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The loop reads its text and hands it on unchanged, so it borrows
        // it, and so does the function that only passes it to the loop.
        assert!(
            entry.contains("fn digits__indexed(s @ _: &AverStr"),
            "{entry}"
        );
        assert!(entry.contains("fn after(s @ _: &AverStr"), "{entry}");
        assert!(!entry.contains("s.clone()"), "{entry}");
        // A string returned is taken by value.
        assert!(entry.contains("fn keep(s @ _: AverStr"), "{entry}");
    }

    #[test]
    fn a_lookup_lends_what_it_found_to_a_caller_that_only_reads_it() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Expr
    Var(Int)
    App(Expr, Expr)

type Bucket
    NoEntry
    OneEntry(Tuple<Expr, Expr>)
    Entries(List<Tuple<Expr, Expr>>)

record St
    inferCache: Map<Int, Bucket>
    checkCache: Map<Int, Bucket>

fn cacheFor(st: St, only: Bool) -> Map<Int, Bucket>
    match only
        true -> st.inferCache
        false -> st.checkCache

fn findInList(es: List<Tuple<Expr, Expr>>, e: Expr) -> Option<Expr>
    match es
        [] -> Option.None
        [(k, v), ..rest] -> match k == e
            true -> Option.Some(v)
            false -> findInList(rest, e)

fn findIn(bucket: Bucket, e: Expr) -> Option<Expr>
    match bucket
        Bucket.NoEntry -> Option.None
        Bucket.OneEntry((k, v)) -> match k == e
            true -> Option.Some(v)
            false -> Option.None
        Bucket.Entries(es) -> findInList(es, e)

fn find(m: Map<Int, Bucket>, key: Int, e: Expr) -> Option<Expr>
    match Map.get(m, key)
        Option.Some(b) -> findIn(b, e)
        Option.None -> Option.None

fn hashOf(e: Expr) -> Int
    match e
        Expr.Var(n) -> n
        Expr.App(_, _) -> 7

fn cacheGet(cache: Map<Int, Bucket>, key: Expr) -> Option<Expr>
    find(cache, hashOf(key), key)

fn sizeOf(e: Expr) -> Int
    match e
        Expr.Var(_) -> 1
        Expr.App(a, b) -> sizeOf(a) + sizeOf(b)

fn orCached(hit: Option<Expr>, e: Expr) -> Int
    match hit
        Option.Some(h) -> sizeOf(h)
        Option.None -> sizeOf(e)

fn cachedType(st: St, only: Bool, e: Expr) -> Int
    orCached(cacheGet(cacheFor(st, only), e), e)

fn cachedApplied(st: St, e: Expr) -> Int
    orCached(cacheGet(st.inferCache, Expr.App(e, e)), e)

record Head
    name: String
    ty: Expr

record Table
    main: Head
    other: Head

fn headIn(t: Table, first: Bool) -> Head
    match first
        true -> t.main
        false -> t.other

fn nameLen(t: Table) -> Int
    h = headIn(t, true)
    String.len(h.name)

fn headTySize(t: Table) -> Int
    sizeOf(headIn(t, false).ty)

record Shelf
    table: Table

fn tableOf(s: Shelf) -> Table
    s.table

fn firstNameLen(s: Shelf) -> Int
    String.len(tableOf(s).main.name)

record Tx
    id: Int
    payload: List<Int>

record Commitment
    transaction: Tx

record SpendCtx
    spend: Option<Commitment>

fn transactionOf(context: SpendCtx) -> Option<Tx>
    match context.spend
        Option.None -> Option.None
        Option.Some(commitment) -> Option.Some(commitment.transaction)

fn txId(t: Option<Tx>) -> Int
    match t
        Option.Some(x) -> x.id
        Option.None -> 0

fn spentTxId(context: SpendCtx) -> Int
    txId(transactionOf(context))

fn fresh(st: St) -> Option<Expr>
    match Map.len(st.inferCache) == 0
        true -> Option.Some(Expr.Var(1))
        false -> Option.None

fn freshSize(st: St) -> Int
    orCached(fresh(st), Expr.Var(0))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The chain down to the list walk returns borrows of the cache.
        assert!(
            entry.contains("fn __ret_cacheFor<'a>(st @ _: &'a St, only @ _: bool) -> &'a"),
            "{entry}"
        );
        assert!(
            entry.contains("if only { &st.inferCache } else { &st.checkCache }"),
            "{entry}"
        );
        assert!(
            entry.contains("fn __ret_findInList<'a>(es @ _: &'a aver_rt::AverList<(Expr, Expr)>, e @ _: &Expr) -> Option<&'a Expr>"),
            "{entry}"
        );
        assert!(entry.contains("let mut __walk = es.iter();"), "{entry}");
        assert!(entry.contains("return Some(v);"), "{entry}");
        assert!(entry.contains("__ret_findIn(b, e)"), "{entry}");
        // A key the call builds is not a source: only the cache is `'a`.
        assert!(
            entry.contains("fn __ret_cacheGet<'a>(cache @ _: &'a aver_rt::AverMap<aver_rt::AverInt, Bucket>, key @ _: &Expr)"),
            "{entry}"
        );
        // The callers that only read the result call the borrowing versions.
        assert!(entry.contains("__ret_cacheGet(__arg"), "{entry}");
        assert!(entry.contains("= __ret_cacheFor(st, only);"), "{entry}");
        assert!(
            entry.contains("__ret_cacheGet(&st.inferCache, &__arg"),
            "{entry}"
        );
        // A record read for one field is borrowed, not cloned whole.
        assert!(
            entry.contains("let h @ _ = __ret_headIn(t, true);"),
            "{entry}"
        );
        // A field read straight out of a call reads it through the borrow:
        // an owner clones the field, not the record; a field of a field too.
        assert!(
            entry.contains("__ret_headIn(t, false).ty.clone()"),
            "{entry}"
        );
        assert!(entry.contains("(__ret_tableOf(s).main.name)"), "{entry}");
        // A value built in the function is never lent.
        assert!(!entry.contains("__ret_fresh"), "{entry}");
        // A match that clones its subject (an `Option` field) binds owned
        // locals: a borrow of one would not outlive the function, so the
        // function keeps one version.
        assert!(!entry.contains("__ret_transactionOf"), "{entry}");
    }

    #[test]
    fn a_loop_that_returns_a_part_of_its_param_walks_it_from_a_root() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Expr
    Var(Int)
    App(Expr, Expr, Expr)

fn fnOf(e: Expr) -> Expr
    match e
        Expr.App(_, f, _) -> fnOf(f)
        _ -> e

fn rebuilt(e: Expr) -> Expr
    match e
        Expr.App(a, f, x) -> rebuilt(Expr.App(f, a, x))
        _ -> e
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The step borrows the part instead of copying it, and the result is
        // the root itself when the loop never stepped, a copy otherwise.
        assert!(
            entry.contains("fn fnOf(mut e @ _: Expr) -> Expr"),
            "{entry}"
        );
        assert!(entry.contains("let __root0: Expr = e;"), "{entry}");
        assert!(
            entry.contains("let mut e @ _: &Expr = &__root0;"),
            "{entry}"
        );
        let fn_of = &entry[entry.find("fn fnOf").unwrap()..entry.find("fn rebuilt").unwrap()];
        assert!(!fn_of.contains("f.clone()"), "{entry}");
        assert!(
            entry.contains("if ::core::ptr::eq(e, &__root0) { return __root0; } return e.clone();"),
            "{entry}"
        );
        // A step that builds a new value moves on by value.
        assert_eq!(entry.matches("__root0").count(), 4, "{entry}");
    }

    #[test]
    fn a_traversal_lends_the_tree_down_its_recursion() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Tree
    Leaf(Int)
    Node(Tree, Tree)

fn bump(t: Tree, k: Int) -> Tree
    match t
        Tree.Leaf(n) -> match n < k
            true -> t
            false -> Tree.Leaf(n + 1)
        Tree.Node(l, r) -> Tree.Node(bump(l, k), bump(r, k))

fn bumpAll(t: Tree) -> Tree
    bump(t, 0)

fn grow(t: Tree, n: Int) -> Tree
    match n == 0
        true -> t
        false -> Tree.Node(grow(Tree.Node(t, t), n - 1), Tree.Leaf(n))

fn keep(t: Tree) -> Tree
    t
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Each recursive call of bump passes a part of the node it was lent,
        // so its lent version borrows the tree and copies it only where it
        // returns it. Its by-value version takes no node apart: it only
        // lends its params to the lent one.
        assert!(entry.contains("fn __lent_bump(t @ _: &Tree"), "{entry}");
        assert!(entry.contains("__lent_bump(&t, k)"), "{entry}");
        assert!(!entry.contains("l.clone()"), "{entry}");
        assert!(entry.contains("t.clone()"), "{entry}");
        // Its caller, off the recursion, calls the by-value version.
        assert!(entry.contains("fn bumpAll(mut t @ _: Tree"), "{entry}");
        // A recursion that passes a value it builds, and a function that
        // returns its param, take the tree by value.
        assert!(entry.contains("fn grow(mut t @ _: Tree"), "{entry}");
        assert!(entry.contains("fn keep(mut t @ _: Tree"), "{entry}");
    }

    #[test]
    fn a_map_over_a_tree_reuses_owned_nodes_and_lends_shared_ones() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Tree
    Leaf
    Node(Tree, Int, Tree)

fn incr(t: Tree) -> Tree
    match t
        Tree.Leaf -> Tree.Leaf
        Tree.Node(l, v, r) -> Tree.Node(incr(l), v + 1, incr(r))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The by-value version takes a node it owns alone apart and builds
        // in its memory; a shared node goes to the lent version, which
        // borrows the children instead of copying them out.
        assert!(
            entry.contains("pub fn incr(mut t @ _: Tree) -> Tree"),
            "{entry}"
        );
        assert!(
            entry.contains("try_take_reusing::<Tree__Node>()"),
            "{entry}"
        );
        assert!(
            entry.contains("Err(__t) => return __lent_incr(&__t)"),
            "{entry}"
        );
        assert!(
            entry.contains("pub fn __lent_incr(t @ _: &Tree) -> Tree"),
            "{entry}"
        );
        assert!(entry.contains("__lent_incr(l)"), "{entry}");
    }

    #[test]
    fn a_lent_fallback_is_copied_only_when_it_is_the_result() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Tree
    Leaf(Int)
    Node(Tree, Tree)

fn small(n: Int, k: Int) -> Option<Tree>
    match n < k
        true -> Option.Some(Tree.Leaf(n + 1))
        false -> Option.None

fn bump(t: Tree, k: Int) -> Tree
    match t
        Tree.Leaf(n) -> Option.withDefault(small(n, k), t)
        Tree.Node(l, r) -> Tree.Node(bump(l, k), bump(r, k))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // bump borrows the tree; the fallback copies it, so the copy waits
        // until the value is missing.
        assert!(entry.contains("fn bump(t @ _: &Tree"), "{entry}");
        assert!(entry.contains(".unwrap_or_else(|| t.clone())"), "{entry}");
        assert!(!entry.contains(".unwrap_or(t.clone())"), "{entry}");
    }

    #[test]
    fn a_lent_loop_param_takes_a_part_of_its_own_value_as_the_borrow() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Peano
    Zero
    Succ(Peano)

fn depth(n: Peano, acc: Int) -> Int
    match n
        Peano.Zero -> acc
        Peano.Succ(m) -> depth(m, acc + 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The part the arm borrows out of the param's value becomes the
        // param: nothing is copied, and the loop needs no slot of its own.
        assert!(entry.contains("let __tco0 = m;"), "{entry}");
        assert!(entry.contains("n = __tco0;"), "{entry}");
        assert!(!entry.contains("__hold0"), "{entry}");
    }

    #[test]
    fn a_self_tail_call_under_a_binding_in_an_arm_is_a_loop_step() {
        // A match on a constructor written in place folds to the bindings
        // of its arm (`const_fold`), so the tail call sits under a `let`
        // inside the outer arm. It stays a step of the loop there.
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Node
    Leaf
    Cell(Int, Node)

fn walk(t: Node, acc: Int) -> Int
    match t
        Node.Leaf -> acc
        Node.Cell(_, rest) -> match Option.Some(rest)
            Option.Some(r) -> walk(r, acc + 1)
            Option.None -> acc
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("let r @ _ = "), "{entry}");
        assert!(entry.contains("continue;"), "{entry}");
        assert!(!entry.contains("return { let r @ _ = "), "{entry}");
        assert!(!entry.contains("walk(&r"), "{entry}");
    }

    #[test]
    fn a_literal_count_is_emitted_as_the_usize_it_clamps_to() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn rest(xs: List<String>) -> List<String>
    List.drop(xs, 1)

fn none(xs: List<String>) -> List<String>
    List.take(xs, 0)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("let __n = 1usize;"), "{entry}");
        assert!(entry.contains("let __n = 0usize;"), "{entry}");
        assert!(!entry.contains("clamp_list_count"), "{entry}");
    }

    /// A count param read only as the count of `List.drop` or `List.take`
    /// is a raw `i64`, clamped as one; a caller with a boxed count
    /// saturates it, as for a string position.
    #[test]
    fn a_count_param_read_only_as_a_count_is_a_raw_i64() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn nth(xs: List<String>, k: Int) -> Option<String>
    match List.drop(xs, k)
        [x, .._] -> Option.Some(x)
        [] -> Option.None

fn front(xs: List<String>, k: Int) -> List<String>
    List.take(xs, k)

fn second(xs: List<String>, k: Int) -> Option<String>
    nth(front(xs, k * k), k * k)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("k @ _: i64"), "{entry}");
        assert!(
            entry.contains("aver_rt::clamp_list_count_i64(k)"),
            "{entry}"
        );
        assert!(!entry.contains("aver_rt::clamp_list_count(&"), "{entry}");
    }

    #[test]
    fn list_cons_match_stays_structured_in_semantic_mode() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn headPlusTailLen(xs: List<Int>) -> Int
    match xs
        [] -> 0
        [h, ..t] -> h + List.len(t)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Both modes match a borrowed list through its borrow.
        assert!(entry.contains("aver_rt::list_uncons_cloned(__list_subject)"));
    }

    #[test]
    fn list_literal_clones_ident_when_used_afterward() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record Audit
    message: String

fn useTwice(audit: Audit) -> List<Audit>
    first = [audit]
    List.concat(first, [audit])
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // `first` is consumed by `List.concat` so it stays live (an unused
        // binding is correctly dead-code-eliminated); both `[audit]` literals
        // then clone the borrowed `audit` because it is used more than once.
        assert!(entry.contains(
            "let first @ _ = aver_rt::AverList::prepend_owned(audit.clone(), aver_rt::AverList::empty());"
        ));
        // Borrowed param always needs .clone() when consumed
        assert!(entry.contains(
            "aver_rt::AverList::prepend_owned(audit.clone(), aver_rt::AverList::empty())"
        ));
    }

    #[test]
    fn record_update_clones_base_when_value_is_used_afterward() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record PaymentState
    paymentId: String
    currency: String

fn touch(state: PaymentState) -> String
    updated = PaymentState.update(state, currency = "EUR")
    "{updated.currency}-{state.paymentId}"
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // `updated` is consumed by the interpolation so it stays live; the
        // record update then clones the borrowed `state` because `state` is
        // used again afterward (`state.paymentId`).
        assert!(entry.contains("..state.clone()"));
    }

    #[test]
    fn record_update_moves_a_base_last_read_in_its_values() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record Small
    a: Int
    b: Int
    name: String

record Big
    a: Int
    b: Int
    c: Int
    d: Int
    e: Int
    f: Int
    g: Int
    h: Int
    name: String

fn small(s: Small) -> Small
    Small.update(s, b = s.b + s.a)

fn big(s: Big) -> Big
    Big.update(s, b = s.b + 1, c = s.c + s.a)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // `s.a` is the last read of `s`, in the new values: they run before
        // the base moves, so neither record is copied.
        assert!(!entry.contains("s.clone()"), "{entry}");
        assert!(entry.contains(", ..s }"), "{entry}");
        assert!(
            entry.contains("s.b = __field0; s.c = __field1; s }"),
            "{entry}"
        );
    }

    #[test]
    fn a_record_past_128_bytes_is_boxed() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record Eight
    a: Int
    b: Int
    c: Int
    d: Int
    e: Int
    f: Int
    g: Int
    h: Int

record Nine
    a: Int
    b: Int
    c: Int
    d: Int
    e: Int
    f: Int
    g: Int
    h: Int
    i: Int

fn make(n: Int) -> Nine
    Nine(a = n, b = n, c = n, d = n, e = n, f = n, g = n, h = n, i = n)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("pub struct Eight {"));
        assert!(entry.contains("pub type Nine = Box<Nine__Fields>;"));
        assert!(entry.contains("pub struct Nine__Fields {"));
        assert!(entry.contains("Box::new(Nine__Fields { a: n.clone(),"));
        assert!(entry.contains("format!(\"Nine({})\""));
    }

    #[test]
    fn an_int_operand_at_its_last_use_is_given_up_to_the_operation() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn xorAll(xs: List<Int>, acc: Int) -> Int
    match xs
        [] -> acc
        [x, ..rest] -> xorAll(rest, Bits.xor(acc, x))

fn scaled(k: Int, acc: Int) -> Int
    match k
        0 -> acc
        _ -> scaled(k - 1, 3 * acc)

fn twice(x: Int) -> Int
    Bits.and(x, x) + x

fn kept(x: Int, y: Int) -> List<Int>
    [Bits.or(x, y), x - y, y]

fn first(xs: List<Int>) -> Int
    match xs
        [] -> 0
        [x, .._] -> x

fn fits(n: Int, xs: List<Int>) -> Bool
    List.len(xs) * 2 == n + first(xs)
"#,
            "demo",
        );
        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        // The accumulator is moved into the step that replaces it.
        assert!(entry.contains("(acc).bit_xor_owned(&(x))"), "{entry}");
        // The right operand is the one moved when the left one is a literal.
        assert!(entry.contains(".mul_owned_rhs(acc)"), "{entry}");
        // `x op x` borrows `x` twice; the sum's left operand is a temporary
        // (this is its exact path, past the machine-word one).
        assert!(entry.contains("(x).bit_and(&(x))"), "{entry}");
        assert!(entry.contains("(x).bit_and(&(x)).add_owned(&x)"), "{entry}");
        // An operand read again later is borrowed; one read last is moved.
        assert!(
            entry.contains("(x).bit_or(&(y)), x.sub_owned(&y), y]"),
            "{entry}"
        );
    }

    #[test]
    fn a_large_record_the_program_copies_is_counted() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record Nine
    a: Int
    b: Int
    c: Int
    d: Int
    e: Int
    f: Int
    g: Int
    h: Int
    i: Int

record Ten
    a: Int
    b: Int
    c: Int
    d: Int
    e: Int
    f: Int
    g: Int
    h: Int
    i: Int
    j: Int

fn bump(r: Nine) -> Nine
    Nine.update(r, a = r.a + 1)

fn both(r: Nine) -> List<Nine>
    [r, bump(r)]

fn step(t: Ten) -> Ten
    Ten.update(t, a = t.a + 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // `both` keeps `r` and hands it on: a copy.
        assert!(entry.contains("pub type Nine = aver_rt::Counted<Nine__Fields>;"));
        assert!(entry.contains("pub __count: aver_rt::Count,"));
        assert!(entry.contains("unsafe impl aver_rt::Counts for Nine__Fields {"));
        assert!(entry.contains(
            "{ let mut __record0 = aver_rt::Counted::into_box(r); __record0.a = __record0.a.add_owned(&aver_rt::AverInt::from_i64(1)); aver_rt::Counted::from_box(__record0) }"
        ));
        // Nothing copies a `Ten`.
        assert!(entry.contains("pub type Ten = Box<Ten__Fields>;"));
        assert!(!entry.contains("Counts for Ten__Fields"));
    }

    #[test]
    fn mutual_tco_generates_trampoline_instead_of_regular_calls() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn isEven(n: Int) -> Bool
    match n == 0
        true -> true
        false -> isOdd(n - 1)

fn isOdd(n: Int) -> Bool
    match n == 0
        true -> false
        false -> isEven(n - 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Should generate trampoline enum and dispatch
        assert!(entry.contains("enum __MutualTco1"));
        assert!(entry.contains("fn __mutual_tco_trampoline_1"));
        assert!(entry.contains("loop {"));

        // Wrapper functions delegate to trampoline
        assert!(entry.contains("pub fn isEven"));
        assert!(entry.contains("pub fn isOdd"));
        assert!(entry.contains("__mutual_tco_trampoline_1("));

        // Should NOT contain direct recursive calls between the two
        assert!(!entry.contains("isOdd((n - 1i64))"));
        // Small states stay in the enum.
        assert!(!entry.contains("Side"));
    }

    /// A record that holds itself with no sum on the way (`Option` of
    /// itself, or two records through each other) has no fixed size in Rust:
    /// the backend refuses it by name, so `compile` reports it before rustc
    /// does. A record on the cycle of a sum is laid out as before.
    #[test]
    fn a_record_holding_itself_with_no_sum_on_the_way_is_refused() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record Chain
    v: Int
    next: Option<Chain>

record Pa
    b: Option<Pb>

record Pb
    a: Pa

record Node
    v: Int
    kids: Kids

type Kids
    NoKids
    Two(Node, Node)
"#,
            "record-only-cycle",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        let refused: Vec<&str> = out
            .generated_compile_errors()
            .iter()
            .map(|error| error.message.as_str())
            .collect();
        assert_eq!(refused.len(), 3, "{refused:?}");
        for name in ["Chain", "Pa", "Pb"] {
            assert!(
                refused
                    .iter()
                    .any(|m| m.starts_with(&format!("record `{name}` holds a value of itself"))),
                "{refused:?}"
            );
        }
        assert!(entry.contains("pub struct Node {"), "{entry}");
    }

    #[test]
    fn missing_resolved_function_is_a_hard_codegen_error() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn helper(n: Int) -> Int
    n + 1
"#,
            "missing-resolved-fn",
        );
        ctx.resolved_program = crate::codegen::program_view::ResolvedProgramView::default();

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("compile_error!"), "{entry}");
        assert!(
            out.generated_compile_errors()
                .iter()
                .any(|error| error.message.contains("resolved HIR for function `helper`")),
            "{:?}",
            out.generated_compile_errors()
        );
    }

    /// A value of a recursive sum used as both fields of a new node is one
    /// allocation: the value is one pointer to a node holding the
    /// constructor's tag and fields (`aver_rt::thin_sum!`), and copying the
    /// value copies the pointer, so the node holds two pointers to the one
    /// `x` instead of two fresh copies of it. A match reads the value's view.
    /// A record on the cycle (`E`
    /// holds `Node`, `Node` holds `E`) gets its fixed size from the same
    /// pointer, and a sum that recurses only through a list keeps its fields
    /// inline.
    #[test]
    fn recursive_sum_fields_share_one_node() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type T
    Leaf(Int)
    Pair(T, T)

record E
    node: Node
    hash: Int

type Node
    Atom(Int)
    App(E, E)

type Rose
    Rose(Int, List<Rose>)

fn twice(x: T) -> T
    T.Pair(x, x)

fn left(t: T) -> T
    match t
        T.Pair(a, _) -> a
        T.Leaf(_) -> t
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        for expected in [
            "    pub T / T__view / T__pair {\n        0 Leaf(T__Leaf),\n        1 Pair(T__Pair),\n    }",
            "pub struct T__Pair(pub T, pub T);",
            "T::Pair(T__Pair(x.clone(), x))",
            "T__view::Pair(__a_fields) => {",
            "let a = &__a_fields.0;",
            "pub node: Node,",
            "1 App(Node__App),",
            "pub struct Node__App(pub E, pub E);",
            "Rose(aver_rt::AverInt, aver_rt::AverList<Rose>),",
        ] {
            assert!(entry.contains(expected), "missing `{expected}`:\n{entry}");
        }
        assert!(
            !entry.contains("Shared::new(x.clone())") && !entry.contains("aver_rt::Shared<T__"),
            "a recursive sum keeps its fields in a node of its own, not a Shared:\n{entry}"
        );
    }

    /// A sum with a constructor of 64 bytes of fields or more is one pointer
    /// per value like a recursive one, so a copy does not carry the room of
    /// that constructor; a sum of small constructors keeps them all inline.
    /// `==` compares the fields that answer at once (scalars, strings,
    /// field-less sums) before a subtree or a list, whatever order they are
    /// declared in, and is derived where the declared order already is that.
    /// The struct of a thin constructor keeps the scalars `==` decides by
    /// their bytes first, in one block (see `field_layout`), built and
    /// printed in declared order.
    #[test]
    fn large_constructor_boxed_and_cheap_fields_compared_first() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Shape
    Dot(Int)
    Label(String, String, String, Int, Int, Int)
    Blank

type Pair
    One(Int)
    Two(Int, Int)

type Tree
    Leaf(Int)
    Node(Tree, Tree, Int)

type Mark
    Plain
    Bold

type Cell
    Cell(List<Int>, Float, Mark)
    Empty

record Item
    parts: List<Int>
    weight: Float

record Point
    x: Int
    tags: List<Int>

fn label(n: Int) -> Shape
    Shape.Label("a", "b", "c", n, n, n)

fn width(s: Shape) -> Int
    match s
        Shape.Label(_, _, _, w, _, _) -> w
        Shape.Dot(n) -> n
        Shape.Blank -> 0
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        for expected in [
            "        0 Dot(Shape__Dot),\n        1 Label(Shape__Label),\n        2 Blank,",
            "#[derive(Clone, Eq, Hash)]\n#[repr(C)]\npub struct Shape__Label(pub aver_rt::AverInt, pub aver_rt::AverInt, pub aver_rt::AverInt, pub AverStr, pub AverStr, pub AverStr);",
            "std::ptr::eq(self, other) || ((aver_rt::AverInt::same_word(&self.0, &other.0) & aver_rt::AverInt::same_word(&self.1, &other.1) & aver_rt::AverInt::same_word(&self.2, &other.2)) || (self.0 == other.0 && self.1 == other.1 && self.2 == other.2)) && self.3 == other.3 && self.4 == other.4 && self.5 == other.5",
            "f.debug_tuple(\"Shape__Label\").field(&self.3).field(&self.4).field(&self.5).field(&self.0).field(&self.1).field(&self.2).finish()",
            "Shape::Label({ let __field0 = ::aver_rt::str_lit!(\"a\"); let __field1 = ::aver_rt::str_lit!(\"b\"); let __field2 = ::aver_rt::str_lit!(\"c\"); let __field3 = n.clone(); let __field4 = n.clone(); let __field5 = n; Shape__Label(__field3, __field4, __field5, __field0, __field1, __field2) })",
            "Shape__view::Label(__w_fields) => {\n            let w = __w_fields.0.clone();",
            "    One(aver_rt::AverInt),\n    Two(aver_rt::AverInt, aver_rt::AverInt),",
            "#[derive(Clone, Eq, Hash)]\n#[repr(C)]\npub struct Tree__Node(pub aver_rt::AverInt, pub Tree, pub Tree);",
            "impl PartialEq for Tree__Node {\n    fn eq(&self, other: &Self) -> bool {\n        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1 && self.2 == other.2\n    }\n}",
            "Tree::ptr_eq(self, other) || self.aver_walk_eq_nodes(other, walk)",
            // `[rust] equality_classes` is on by default (12 pairs). The
            // scalar field tells two nodes apart before the class lookup.
            // The class bits come with the pair, read with the tags.
            "match Tree::view_pair_classed(self, other) {",
            "Some((Tree__pair::Node(a0, b0), bits_a, bits_b)) => a0.0 == b0.0 && walk.node_classed::<12, _>(self, other, (bits_a, bits_b), false, |walk| a0.walk_eq(b0, walk)),",
            "Some((Tree__pair::Leaf(a0, b0), _, _)) => a0 == b0,",
            "impl aver_rt::WalkEq for Tree__Node {\n    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {\n        self.0 == other.0 && self.1.walk_eq(&other.1, walk) && self.2.walk_eq(&other.2, walk)\n    }\n}",
            "(Cell::Cell(a0, a1, a2), Cell::Cell(b0, b1, b2)) => a1 == b1 && a2 == b2 && a0 == b0,",
            "(Cell::Empty, Cell::Empty) => true,",
            "self.weight == other.weight && self.parts == other.parts",
            "#[derive(Clone, Debug, PartialEq, Eq, Hash)]\npub struct Point {",
        ] {
            assert!(entry.contains(expected), "missing `{expected}`:\n{entry}");
        }
        assert!(
            !entry.contains("impl PartialEq for Point"),
            "an equality already in cheap-first order is not hand-written:\n{entry}"
        );
    }

    /// The struct of a thin constructor keeps a field read in one role in
    /// several constructors at one position in each, whatever position it
    /// is declared at (see `field_layout`): the word every reader of
    /// `wordOf` takes, declared last in three constructors and first in one,
    /// is first in all; the body `bodyOf` takes from `Lam`, `Pi` and `Let`
    /// is at one position in each, and in `size`, whose arms over `App`
    /// and `Lam` are alike, their fields pair the same way. A constructor
    /// is built with its arguments evaluated in declared order and bound
    /// first; a match reads the fields where they sit; `==`, ordering,
    /// printing and hashing go by the declared order.
    #[test]
    fn thin_fields_read_in_one_role_share_a_position() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Expr
    Leaf(Int)
    App(Expr, Expr, Int)
    Lam(Expr, Expr, Int)
    Pi(Int, Expr, Expr)
    Let(Expr, Expr, Expr, Int)

fn wordOf(e: Expr) -> Int
    match e
        Expr.App(_, _, w) -> w
        Expr.Lam(_, _, w) -> w
        Expr.Pi(w, _, _) -> w
        Expr.Let(_, _, _, w) -> w
        Expr.Leaf(n) -> n

fn bodyOf(e: Expr) -> Expr
    match e
        Expr.Lam(_, b, _) -> b
        Expr.Pi(_, _, b) -> b
        Expr.Let(_, _, b, _) -> b
        _ -> e

fn size(e: Expr) -> Int
    match e
        Expr.App(f, a, _) -> 1 + size(f) + size(a)
        Expr.Lam(t, b, _) -> 1 + size(t) + size(b)
        Expr.Pi(_, t, b) -> 1 + size(t) + size(b)
        Expr.Let(t, v, b, _) -> 1 + size(t) + size(v) + size(b)
        Expr.Leaf(_) -> 1

fn build(n: Int) -> Expr
    Expr.App(Expr.Leaf(n), Expr.Lam(Expr.Leaf(1), Expr.Pi(n, Expr.Leaf(2), Expr.Leaf(3)), n), n)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        for expected in [
            "pub struct Expr__App(pub aver_rt::AverInt, pub Expr, pub Expr);",
            "pub struct Expr__Lam(pub aver_rt::AverInt, pub Expr, pub Expr);",
            "pub struct Expr__Pi(pub aver_rt::AverInt, pub Expr, pub Expr);",
            "pub struct Expr__Let(pub aver_rt::AverInt, pub Expr, pub Expr, pub Expr);",
            // `Lam(t, b, w)` sits as `(w, b, t)`, `Pi(w, t, b)` as `(w, b, t)`,
            // `Let(t, v, b, w)` as `(w, b, t, v)`: the arguments are bound
            // in declared order and placed where the fields sit.
            "Expr::Lam({ let __field0 = Expr::Leaf(Expr__Leaf(aver_rt::AverInt::from_i64(1))); let __field1 = Expr::Pi({ let __field0 = n.clone(); let __field1 = Expr::Leaf(Expr__Leaf(aver_rt::AverInt::from_i64(2))); let __field2 = Expr::Leaf(Expr__Leaf(aver_rt::AverInt::from_i64(3))); Expr__Pi(__field0, __field2, __field1) }); let __field2 = n.clone(); Expr__Lam(__field2, __field1, __field0) })",
            "Expr__view::Let(__b_fields) => {\n            let b = &__b_fields.1;",
            "Expr__view::Lam(__w_fields) => {\n            let w = __w_fields.0.clone();",
            "Expr__view::Let(__w_fields) => {\n            let w = __w_fields.0.clone();",
            "Expr__view::App(__f_fields) => {\n            let f = &__f_fields.2;\n            let a = &__f_fields.1;",
            "Expr__view::Let(__t_fields) => {\n            let t = &__t_fields.2;\n            let v = &__t_fields.3;\n            let b = &__t_fields.1;",
            "std::ptr::eq(self, other) || self.0 == other.0 && self.2 == other.2 && self.3 == other.3 && self.1 == other.1",
            "self.0 == other.0 && self.2.walk_eq(&other.2, walk) && self.3.walk_eq(&other.3, walk) && self.1.walk_eq(&other.1, walk)",
            "f.debug_tuple(\"Expr__Let\").field(&self.2).field(&self.3).field(&self.1).field(&self.0).finish()",
            ".then_with(|| (&a.2).cmp((&b.2)))\n                .then_with(|| (&a.3).cmp((&b.3)))\n                .then_with(|| (&a.1).cmp((&b.1)))\n                .then_with(|| (&a.0).cmp((&b.0))),",
            "Expr__view::Let(f) => format!(\"Let({})\", vec![(&f.2).aver_display_inner(), (&f.3).aver_display_inner(), (&f.1).aver_display_inner(), (&f.0).aver_display_inner()].join(\", \")),",
            "let left = aver_rt::WalkHash::stream(&f.2, state, left); let left = aver_rt::WalkHash::stream(&f.3, state, left); let left = aver_rt::WalkHash::stream(&f.1, state, left); std::hash::Hash::hash(&f.0, state); left }",
        ] {
            assert!(entry.contains(expected), "missing `{expected}`:\n{entry}");
        }
        let positions = ctx
            .rust_field_layout
            .values()
            .next()
            .expect("Expr is laid out");
        // Leaf: as declared; App (f, a, w) -> (w, a, f); Lam (t, b, w) -> (w, b, t); Pi (w, t, b) -> (w, b, t); Let (t, v, b, w) -> (w, b, t, v).
        assert_eq!(
            positions,
            &vec![
                None,
                Some(vec![2, 1, 0]),
                Some(vec![2, 1, 0]),
                Some(vec![0, 2, 1]),
                Some(vec![2, 3, 1, 0]),
            ]
        );
    }

    #[test]
    fn mutual_tco_keeps_a_large_state_off_the_loop_on_the_side() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn spin(n: Int, acc: Int) -> Int
    match n <= 0
        true -> acc
        false -> match n == 7
            true -> hop(n - 1, acc)
            false -> spin(n - 1, acc + 1)

fn hop(n: Int, acc: Int) -> Int
    wide(n, acc, [n], [acc], [], "w", n, 1)

fn wide(n: Int, acc: Int, xs: List<Int>, ys: List<Int>, zs: List<Int>, label: String, k: Int, m: Int) -> Int
    match n <= 0
        true -> acc + k + m
        false -> spin(n - 1, acc + List.len(xs) + List.len(ys) + List.len(zs) + String.len(label))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // `spin` loops on itself and hands over to `hop`, so both stay in the
        // enum; `wide` is large and further off, so its params go aside.
        assert!(entry.contains("struct __MutualTco1Side {"));
        assert!(entry.contains("    Wide,\n"));
        assert!(entry.contains("    Spin("));
        assert!(entry.contains("__mutual_tco_side_1(&mut __side).Wide = Some(("));
        assert!(!entry.contains("Hop: Option<"));
    }

    #[test]
    fn mutual_tco_member_takes_a_bounded_counter_boxed_from_outside() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn spin(n: Int, phase: Int) -> Int
    match n <= 0
        true -> phase
        false -> match phase == 0
            true -> hop(n - 1)
            false -> spin(n - 1, phase - 1)

fn hop(n: Int) -> Int
    spin(n, 3)

fn main() -> Int
    spin(10, 2)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // The analysis finds `phase` bounded, but the trampoline's wrapper
        // takes it as an `AverInt`, so the call from outside gives one.
        assert!(
            entry.contains("spin(aver_rt::AverInt::from_i64(10), aver_rt::AverInt::from_i64(2))")
        );
        assert!(!entry.contains("2i64)"));
    }

    #[test]
    fn mutual_tco_side_choice_reads_only_the_members_own_params() {
        let group = |flip: &str| {
            format!(
                r#"
module Demo

fn spin(n: Int, acc: Int, flag: Bool) -> Int
    match n <= 0
        true -> acc
        false -> match n == 7
            true -> hop(n - 1, acc, flag)
            false -> spin(n - 1, acc + 1, flag)

fn hop(n: Int, acc: Int, flag: Bool) -> Int
    near(n, acc, [n], [acc], "w", n, 1, flag)

fn near(n: Int, acc: Int, xs: List<Int>, ys: List<Int>, label: String, k: Int, m: Int, flag: Bool) -> Int
    match n == 3
        true -> {next}(n - 1, acc, flag)
        false -> spin(n - 1, acc + List.len(xs) + List.len(ys) + String.len(label) + k + m, flag)
{flip}"#,
                next = if flip.is_empty() { "spin" } else { "flip" },
            )
        };
        let flip = "
fn flip(n: Int, acc: Int, flag: Bool) -> Int
    spin(n, acc, Bool.not(flag))
";
        for source in [group(""), group(flip)] {
            let mut ctx = ctx_from_source(&source, "demo");
            let out = transpile(&mut ctx);
            let entry = generated_rust_entry_file(&out);
            // Without `flip`, `flag` is handed on unchanged and is not in
            // the state, which leaves `near` 128 bytes; with it, 129. Its
            // declared params weigh 129 either way, so `near` goes aside in
            // both, and the loop and its neighbour stay in the enum.
            assert!(entry.contains("struct __MutualTco1Side {"), "{entry}");
            assert!(entry.contains("    Near: Option<("), "{entry}");
            assert!(!entry.contains("    Spin: Option<("));
            assert!(!entry.contains("    Hop: Option<("));
        }
    }

    #[test]
    fn mutual_tco_variant_for_keyword_named_fn_is_an_identifier() {
        // A function whose Aver name is a Rust keyword takes part in a
        // mutual-TCO group. The trampoline variant is the function name
        // capitalised, so it must be capitalised BEFORE the keyword
        // escape — escaping first yields `R#await`, which is not an
        // identifier and stops the parser on the generated project.
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn await(budget: Int) -> Int
    match budget == 0
        true -> 0
        false -> resume(budget - 1)

fn resume(budget: Int) -> Int
    match budget == 0
        true -> 1
        false -> await(budget - 1)

fn move(n: Int) -> Int
    match n == 0
        true -> 2
        false -> impl(n - 1)

fn impl(n: Int) -> Int
    match n == 0
        true -> 3
        false -> move(n - 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Both pairs really went through the trampoline.
        assert!(
            entry.contains("enum __MutualTco1"),
            "no trampoline:\n{entry}"
        );
        assert!(
            entry.contains("enum __MutualTco2"),
            "no trampoline:\n{entry}"
        );

        // Variants are the capitalised names — plain identifiers, no escape.
        for variant in ["Await", "Resume", "Move", "Impl"] {
            assert!(
                entry.contains(&format!("::{}", variant)),
                "missing variant `{variant}`:\n{entry}"
            );
        }

        // Nothing anywhere may carry a capitalised raw-identifier prefix.
        assert!(
            !entry.contains("R#"),
            "capitalised raw-identifier prefix in generated code:\n{entry}"
        );

        // The wrapper fns keep the ordinary lowercase escape.
        assert!(entry.contains("pub fn r#await"), "no escaped fn:\n{entry}");
        assert!(entry.contains("pub fn r#move"), "no escaped fn:\n{entry}");
        assert!(entry.contains("pub fn r#impl"), "no escaped fn:\n{entry}");
    }

    #[test]
    fn self_tco_keyword_named_fn_stays_escaped() {
        // Control for the mutual-TCO variant fix: a keyword-named function
        // that only recurses into itself emits no trampoline enum, and its
        // name keeps the lowercase raw-identifier escape.
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn await(n: Int) -> Int
    match n == 0
        true -> 0
        false -> await(n - 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("pub fn r#await"), "no escaped fn:\n{entry}");
        assert!(!entry.contains("R#"), "bad escape:\n{entry}");
    }

    /// Every Rust word that cannot be an identifier gets escaped, not just
    /// the handful that recursion happens to exercise. The escape table used
    /// to hold only the words someone had run into, so a plain
    /// `fn become(n: Int) -> Int` emitted `pub fn become` and the generated
    /// project did not parse — no recursion, no trampoline, nothing exotic.
    ///
    /// The list is the strict and reserved-for-future keywords of Rust
    /// edition 2024, read off `rustc` rather than remembered: a word belongs
    /// here exactly when `pub fn WORD() {}` is rejected and `pub fn r#WORD()
    /// {}` is accepted. Words Aver's own lexer reserves (`fn`, `match`,
    /// `type`, `true`, `false`) can never reach the emitter, so they are
    /// checked through the escape helper instead of through a program.
    #[test]
    fn every_rust_reserved_word_is_escaped_as_a_fn_name() {
        use crate::codegen::rust::syntax::aver_name_to_rust;

        // Reachable as an Aver fn name: not an Aver keyword, and spellable
        // in Rust once escaped.
        let nameable = [
            "as", "async", "await", "box", "break", "const", "continue", "dyn", "else", "enum",
            "extern", "for", "gen", "if", "impl", "in", "let", "loop", "mod", "move", "mut", "pub",
            "ref", "return", "static", "struct", "trait", "unsafe", "use", "where", "while",
            "yield", "abstract", "become", "do", "final", "macro", "override", "priv", "typeof",
            "unsized", "virtual", "try",
        ];

        let mut src = String::from("module Demo\n\n");
        for name in nameable {
            src.push_str(&format!("fn {name}(n: Int) -> Int\n    n + 1\n\n"));
        }
        let mut ctx = ctx_from_source(&src, "demo");
        let entry = {
            let out = transpile(&mut ctx);
            generated_rust_entry_file(&out).to_string()
        };

        for name in nameable {
            assert!(
                entry.contains(&format!("pub fn r#{name}(")),
                "`{name}` was emitted unescaped, so the project will not parse:\n{entry}"
            );
        }

        // Aver reserves these itself, so no program can carry them; the
        // table still has to know them, because it is the escape helper and
        // not the Aver lexer that other emitters ask.
        for name in ["fn", "match", "type", "true", "false"] {
            assert_eq!(
                aver_name_to_rust(name),
                format!("r#{name}"),
                "`{name}` is a Rust keyword but the escape table does not list it"
            );
        }
    }

    /// `crate`, `self`, `super`, `Self` and `_` are the five names Rust
    /// cannot spell as identifiers at all — `r#crate` is a parse error, not
    /// an escape — and none of them is an Aver keyword, so a program can
    /// carry all five. Each gets the `_avr_` prefix instead, in every
    /// position the emitter writes a name: a `fn` name, a parameter, a
    /// binding, a record field.
    ///
    /// What is pinned here is that the rename is applied at the SAME name
    /// on both sides of each pair — the field declaration and the field
    /// read, the fn declaration and its call — because a rename applied to
    /// only one of them is a project that does not build.
    #[test]
    fn never_spellable_names_are_renamed_rather_than_refused() {
        let cases: &[(&str, &[&str])] = &[
            (
                "fn crate(n: Int) -> Int\n    n + 1\n\nfn calls(n: Int) -> Int\n    crate(n)\n",
                &["pub fn _avr_crate(", "_avr_crate("],
            ),
            ("fn takes(self: Int) -> Int\n    self + 1\n", &["_avr_self"]),
            (
                "fn binds(n: Int) -> Int\n    super = n + 1\n    super\n",
                &["let _avr_super"],
            ),
            ("fn discards(_: Int) -> Int\n    7\n", &["_avr__"]),
            (
                "record Holder\n  crate: Int\n\nfn read(h: Holder) -> Int\n    h.crate\n",
                &["_avr_crate: ", "._avr_crate"],
            ),
        ];

        for (body, wanted) in cases {
            let mut ctx = ctx_from_source(&format!("module Demo\n\n{body}"), "demo");
            let out = transpile(&mut ctx);
            let entry = generated_rust_entry_file(&out);
            for want in *wanted {
                assert!(
                    entry.contains(want),
                    "expected the renamed spelling `{want}` in:\n{entry}"
                );
            }
            assert!(
                !entry.contains("r#crate")
                    && !entry.contains("r#self")
                    && !entry.contains("r#super")
                    && !entry.contains("r#_"),
                "a name with no raw spelling was escaped instead of renamed:\n{entry}"
            );
        }
    }

    /// The rename has to be INJECTIVE, or two different things silently
    /// become one. The prefix is doubled for a name that already carries
    /// it, so a user's own `_avr_self` and Aver's rename of `self` stay
    /// apart — and a program holding both builds and keeps them apart.
    #[test]
    fn the_mangle_prefix_is_doubled_so_the_rename_stays_injective() {
        use crate::codegen::rust::syntax::{aver_name_to_rust, generated_ident};

        assert_eq!(aver_name_to_rust("self"), "_avr_self");
        assert_eq!(aver_name_to_rust("_avr_self"), "_avr__avr_self");
        assert_ne!(
            aver_name_to_rust("self"),
            aver_name_to_rust("_avr_self"),
            "the rename collapsed two different Aver names onto one Rust name"
        );

        // Identity for everything else — which is every name in the corpus,
        // so no existing program's emitted bytes move.
        for name in ["value", "isOdd", "_private", "日本語", ""] {
            assert_eq!(aver_name_to_rust(name), name);
        }
        assert_eq!(aver_name_to_rust("await"), "r#await");

        assert_eq!(generated_ident("mutual_tco_1"), "__mutual_tco_1");
    }

    /// A binding written at module level, outside any function, is a
    /// `TopLevel::Stmt` — it lives in `ctx.items` and in nothing else. It
    /// was once a `let` in `fn main`, where `let r#self = 41i64;` is
    /// ``error: `self` cannot be a raw identifier``; it is now answered by
    /// the getter `__binding_self()`, whose `__` prefix makes any Aver name
    /// a plain Rust identifier, and the fn reading it calls that getter.
    #[test]
    fn module_level_bindings_are_renamed_too() {
        let mut ctx = ctx_from_source(
            "module Demo\n\nself = 41\n\nfn read() -> Int\n    self\n",
            "demo",
        );
        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("pub fn __binding_self()") && entry.contains("__binding_self()\n"),
            "the module-level binding has no getter, or `read` does not call it:\n{entry}"
        );
        assert!(
            !entry.contains("r#self"),
            "`r#self` is a parse error, not an escape:\n{entry}"
        );
    }

    /// `_` is the odd one out among the five: it is not a keyword but the
    /// wildcard, and Aver's lexer takes it as an ordinary identifier
    /// (`src/lexer.rs`), so `fn _(n: Int)` parses and runs. Rust has no
    /// spelling for it anywhere it needs a name — `pub fn _()` is
    /// ``expected identifier, found reserved identifier``, `mut _` is
    /// ``mut` must be followed by a named binding``, `_` as a call argument
    /// is ``in expressions, `_` can only be used on the left-hand side of
    /// an assignment``, and `r#_` is `` `_` cannot be a raw identifier ``.
    ///
    /// So it is renamed like the other four, and the prefix leads with an
    /// underscore precisely so `_avr__` still reads as "unused" to rustc:
    /// a user who writes `_` is saying they do not care about the binding,
    /// and the rename must not turn that into an unused-variable warning.
    ///
    /// Every shape is checked, because each one used to need the wildcard
    /// to survive a DIFFERENT position: a plain parameter is a pattern, a
    /// self-TCO parameter is the loop's mutable state (`mut _`), a mutual
    /// group additionally passes it by name to build the trampoline
    /// variant, and a collection parameter the ownership analysis proves
    /// uniquely owned is taken by value as `mut _` with no recursion at
    /// all.
    #[test]
    fn the_wildcard_is_renamed_in_every_position_that_needs_a_name() {
        const SELF_TCO_WILDCARD_PARAM: &str = "\
fn count(n: Int, _: Int) -> Int
    match n == 0
        true -> 0
        false -> count(n - 1, 0)
";
        const MUTUAL_TCO_WILDCARD_PARAM: &str = "\
fn isEven(n: Int, _: Int) -> Bool
    match n == 0
        true -> true
        false -> isOdd(n - 1, 0)

fn isOdd(n: Int, _: Int) -> Bool
    match n == 0
        true -> false
        false -> isEven(n - 1, 0)
";
        // Recursive, but the call is not in tail position, so no loop and
        // no trampoline is built: the parameter stays a plain pattern.
        const NON_TAIL_RECURSIVE_WILDCARD_PARAM: &str = "\
fn deep(n: Int, _: Int) -> Int
    match n == 0
        true -> 0
        false -> deep(n - 1, 0) + 1
";
        // Not recursive at all — but the parameter is a COLLECTION, and
        // that is the other thing that can put a `mut` in front of it.
        // `own_param` proves a `Vector` parameter can use the owned Rust ABI
        // when every call site passes a fresh value, and the spelling is `mut p:
        // T`. The proof is by parameter POSITION and never reads the name,
        // so it reaches the wildcard too.
        const OWNED_COLLECTION_WILDCARD_PARAM: &str = "\
fn firstOr(v: Vector<Int>, _: Vector<Int>) -> Int
    Option.withDefault(Vector.get(v, 0), 0)

fn caller() -> Int
    firstOr(Vector.new(5, 7), Vector.new(3, 1))
";

        for body in [
            "fn _(n: Int) -> Int\n    n + 1\n",
            "record Holder\n  _: Int\n\nfn read(h: Holder) -> Int\n    h._\n",
            SELF_TCO_WILDCARD_PARAM,
            MUTUAL_TCO_WILDCARD_PARAM,
            NON_TAIL_RECURSIVE_WILDCARD_PARAM,
            OWNED_COLLECTION_WILDCARD_PARAM,
        ] {
            let mut ctx = ctx_from_source(&format!("module Demo\n\n{body}"), "demo");
            let out = transpile(&mut ctx);
            let entry = generated_rust_entry_file(&out);
            assert!(
                entry.contains("_avr__"),
                "the wildcard was not renamed:\n{body}\n{entry}"
            );
            assert!(
                !entry.contains("mut _:") && !entry.contains("mut _,") && !entry.contains("mut _)"),
                "`mut _` is ``error: `mut` must be followed by a named \
                 binding``:\n{body}\n{entry}"
            );
        }

        // A `_` BINDING is the one position with no name to spell: nothing
        // can read it, so the emitter drops the statement outright. Pinned
        // so the loop above is not quietly asked the wrong question if that
        // ever changes.
        let mut ctx = ctx_from_source(
            "module Demo\n\nfn binds(n: Int) -> Int\n    _ = n + 1\n    9\n",
            "demo",
        );
        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        assert!(
            !entry.contains("let _"),
            "an unread `_` binding should not be emitted at all:\n{entry}"
        );
    }

    /// A verify block's generated test is named `test_<fn>_case_<n>`, and
    /// the function name goes in the MIDDLE of that identifier. Escaping it
    /// first produced `fn test_r#await_case_1()`, where the `#` ends the
    /// identifier — ``error: prefix `test_r` is unknown`` under `cargo
    /// test`. A name embedded inside a longer identifier never needs the
    /// escape, so the test name is composed from the raw Aver name.
    #[test]
    fn verify_test_names_are_composed_from_the_raw_fn_name() {
        let out = transpile(&mut ctx_from_source(
            r#"
module Demo

fn await(n: Int) -> Int
    n + 1

fn become(n: Int) -> Int
    n + 2

verify await
    await(1) => 2

verify become
    become(1) => 3
"#,
            "demo",
        ));
        let verify = generated_file(&out, "src/verify.rs");

        let test_fns: Vec<&str> = verify
            .lines()
            .map(str::trim)
            .filter(|line| line.starts_with("fn "))
            .collect();
        assert!(
            !test_fns.is_empty(),
            "expected the verify module to declare test fns:\n{verify}"
        );
        for line in &test_fns {
            assert!(
                !line.contains('#'),
                "a generated test fn name carries a `#`, so the identifier ends \
                 there and the module does not parse: {line}"
            );
        }
        for wanted in ["fn test_await_case_1()", "fn test_become_case_1()"] {
            assert!(
                verify.contains(wanted),
                "expected `{wanted}` in the generated verify module:\n{verify}"
            );
        }
    }

    /// The trampoline variant is the function name capitalised, so a
    /// function named `self` in a mutual-recursion group produces the
    /// variant `Self` — a Rust keyword, and one with no raw spelling, so an
    /// enum carrying it would not parse.
    ///
    /// Capitalising FIRST and spelling the result afterwards is what
    /// answers this with no special case: `Self` is one of the five names
    /// with no spelling, so the variant is renamed exactly like any other,
    /// and the fn name (`_avr_self`) and the variant (`_avr_Self`) stay
    /// distinct.
    #[test]
    fn mutual_tco_fn_named_self_builds_a_renamed_variant() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn self(n: Int) -> Int
    match n == 0
        true -> 0
        false -> other(n - 1)

fn other(n: Int) -> Int
    match n == 0
        true -> 1
        false -> self(n - 1)
"#,
            "demo",
        );
        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("_avr_Self"),
            "the trampoline variant was not renamed:\n{entry}"
        );
        assert!(
            entry.contains("pub fn _avr_self"),
            "the function name was not renamed:\n{entry}"
        );
        assert!(
            !entry.contains("r#Self") && !entry.contains("R#"),
            "a variant with no raw spelling was escaped instead of renamed:\n{entry}"
        );
    }

    /// The same collapse, reached by a name that is NOT itself a Rust word.
    /// `ſ` (U+017F LATIN SMALL LETTER LONG S) upper-cases to `S`, so `ſelf`
    /// capitalises to `Self` — comparing the FUNCTION name against the
    /// unspellable list would not catch this, because `ſelf` is not on it.
    /// Asking the question after capitalising is what catches it, and it
    /// lands on the same variant `fn self` does.
    ///
    /// Aver accepts the name (camelCase style warning only) and it is a
    /// perfectly good Rust identifier on its own, so without a trampoline
    /// there is no variant and the name is emitted verbatim — the rename
    /// reaches the variant, not the function.
    #[test]
    fn a_name_that_capitalises_onto_self_is_renamed_only_in_its_variant() {
        let mut mutual = ctx_from_source(
            "
module Demo

fn ſelf(n: Int) -> Int
    match n == 0
        true -> 0
        false -> other(n - 1)

fn other(n: Int) -> Int
    match n == 0
        true -> 1
        false -> ſelf(n - 1)
",
            "demo",
        );
        let out = transpile(&mut mutual);
        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("_avr_Self"),
            "a variant that collapses onto `Self` was not renamed:\n{entry}"
        );
        assert!(
            entry.contains("ſelf"),
            "the function name itself is spellable and must be kept:\n{entry}"
        );

        // Without the trampoline there is no variant, and `ſelf` is a valid
        // Rust function name, so nothing is renamed at all.
        let mut alone = ctx_from_source(
            "
module Demo

fn ſelf(n: Int) -> Int
    n + 1
",
            "demo",
        );
        let out = transpile(&mut alone);
        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("pub fn ſelf"),
            "the name should be emitted as-is:\n{entry}"
        );
        assert!(
            !entry.contains("_avr_"),
            "a spellable name must not be renamed:\n{entry}"
        );
    }

    /// The direct contract of the trampoline variant helper, independent of
    /// any program that happens to drive it: capitalise, then spell.
    #[test]
    fn fn_name_to_variant_capitalises_then_spells() {
        use super::toplevel::fn_name_to_variant;

        // Ordinary names are untouched apart from the case change, so
        // already-generated trampolines keep the variants they had.
        assert_eq!(fn_name_to_variant("isOdd"), "IsOdd");
        assert_eq!(fn_name_to_variant("ping"), "Ping");

        // Rust keywords capitalise out of keyword-hood; the escape must not
        // run afterwards, because `R#await` is not an identifier.
        for (name, variant) in [
            ("await", "Await"),
            ("move", "Move"),
            ("impl", "Impl"),
            ("become", "Become"),
            ("try", "Try"),
        ] {
            assert_eq!(fn_name_to_variant(name), variant);
            assert!(!fn_name_to_variant(name).contains('#'));
        }

        // The three names that capitalise onto `Self` — the one keyword
        // with no raw spelling — all land on the renamed variant, and the
        // rename is what the enum carries.
        for name in ["self", "Self", "ſelf"] {
            assert_eq!(fn_name_to_variant(name), "_avr_Self");
        }
        assert_eq!(fn_name_to_variant("_"), "_avr__");

        // Names whose first character has no uppercase form come through
        // unchanged — and are still not keywords.
        assert_eq!(fn_name_to_variant("_await"), "_await");
        assert_eq!(fn_name_to_variant("日本語"), "日本語");
        assert_eq!(fn_name_to_variant(""), "");
    }

    /// A keyword-named function in a mutual group that also carries a
    /// by-reference parameter: the trampoline splits its parameters, passing
    /// the ref-counted ones alongside the enum rather than inside it, and
    /// spells both the variant and the borrowed parameter name. Both
    /// spellings have to survive the escape.
    #[test]
    fn mutual_tco_keyword_fn_with_borrowed_param_spells_both_names() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn await(unsafe: String, n: Int) -> Int
    match n == 0
        true -> String.len(unsafe)
        false -> resume(unsafe, n - 1)

fn resume(unsafe: String, n: Int) -> Int
    match n == 0
        true -> 0
        false -> await(unsafe, n - 1)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(
            entry.contains("enum __MutualTco1"),
            "no trampoline:\n{entry}"
        );
        assert!(entry.contains("Await"), "missing variant:\n{entry}");
        assert!(
            entry.contains("r#unsafe"),
            "keyword-named param lost its escape:\n{entry}"
        );
        assert!(!entry.contains("R#"), "capitalised escape prefix:\n{entry}");
    }

    /// A keyword-named function defined in a DEP module and called across
    /// the module boundary: the call site spells the escaped name behind a
    /// module path, which is a different emitter arm from the same-module
    /// call. This is the shape the original report actually had — the module
    /// had been uncompilable since it was written and only surfaced when a
    /// second module started depending on it.
    ///
    /// The dep module's own trampoline is NOT asserted here: `ctx_from_multi`
    /// runs the TCO stage over the entry module only, so a dep-module mutual
    /// group never forms in this harness even though it does in production.
    /// `rust_dep_module_keyword_mutual_recursion_builds_and_matches_vm`
    /// (`tests/rust_codegen_differential.rs`) covers that through a real
    /// two-file `aver compile` and `cargo build`.
    #[test]
    fn keyword_named_fn_in_a_dep_module_is_called_with_the_escaped_name() {
        let mut ctx = ctx_from_multi(
            r#"
module Entry
    depends [Worker]
    intent = "Calls a keyword-named mutual pair across a module boundary."
    effects []

fn main() -> Int
    Worker.await(4)
"#,
            &[(
                "Worker",
                r#"
module Worker
    exposes [await]
    intent = "A keyword-named mutual pair."
    effects []

fn await(n: Int) -> Int
    match n == 0
        true -> 0
        false -> resume(n - 1)

fn resume(n: Int) -> Int
    match n == 0
        true -> 1
        false -> await(n - 1)
"#,
            )],
            "dep_keyword_mutual",
        );

        let out = transpile(&mut ctx);
        let worker = generated_file(&out, "src/aver_generated/worker/mod.rs");

        assert!(
            worker.contains("pub fn r#await"),
            "the dep module's definition keeps the escape:\n{worker}"
        );
        assert!(
            !worker.contains("R#"),
            "capitalised escape prefix:\n{worker}"
        );

        // The cross-module call site spells the escaped name behind the path.
        let entry = generated_rust_entry_file(&out);
        assert!(
            entry.contains("worker::r#await"),
            "cross-module call must use the escaped name:\n{entry}"
        );
    }

    #[test]
    fn field_access_does_not_double_clone() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record User
    name: String
    age: Int

fn greet(u: User) -> String
    u.name
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Field access should produce exactly one .clone(), never .clone().clone()
        assert!(
            !entry.contains(".clone().clone()"),
            "double clone detected in generated code:\n{}",
            entry
        );
    }

    #[test]
    fn borrowed_record_field_return_clones_for_owned_result() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

record User
    name: String

fn getName(user: User) -> String
    user.name
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("pub fn getName(user @ _: &User) -> AverStr"));
        assert!(
            entry.contains("user.name.clone()"),
            "missing owned clone:\n{}",
            entry
        );
    }

    #[test]
    fn a_returned_provider_resource_moves_and_a_borrowed_one_clones_its_handle() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn keep(connection: Tcp.Connection) -> Tcp.Connection
    connection
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(
            entry.contains(
                "pub fn keep(mut connection @ _: Tcp_Connection) -> Tcp_Connection {\n    crate::cancel_checkpoint();\n    connection\n}"
            ),
            "a provider resource the function only returns is not moved through:\n{entry}"
        );

        let keep = ctx
            .resolved_program
            .entry_fns()
            .find(|function| function.name == "keep")
            .expect("resolved keep function");
        let policy = MirFnEmitPolicy::from_resolved(keep, None, true);
        let emit_ctx = MirEmitCtx::for_fn(&ctx, &policy);
        let local = MirExpr::Local(Spanned::bare(MirLocal {
            slot: LocalId(0),
            last_use: true,
            name: "connection".to_string(),
        }));
        let facts = value_facts(&local, &emit_ctx);
        assert_eq!(facts.mode, RustValueMode::Borrowed);
        assert!(facts.provider_resource);
        assert_eq!(
            PROVIDER_RESOURCE_POLICY,
            ProviderResourcePolicy::CloneHandle
        );
    }

    #[test]
    fn vector_get_with_literal_default_lowers_to_direct_unwrap_or_code() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn cellAt(grid: Vector<Int>, idx: Int) -> Int
    Option.withDefault(Vector.get(grid, idx), 0)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains(
            "usize::try_from(idx).ok().and_then(|__i| grid.get(__i).cloned()).unwrap_or(aver_rt::AverInt::from_i64(0))"
        ));
    }

    #[test]
    fn vector_set_default_stays_structured_in_semantic_mode() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn updateOrKeep(vec: Vector<Int>, idx: Int, value: Int) -> Vector<Int>
    Option.withDefault(Vector.set(vec, idx, value), vec)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Both modes now use the inlined set_unchecked fast path
        assert!(entry.contains("set_unchecked"));
        assert!(!entry.contains(".unwrap_or("));
    }

    #[test]
    fn vector_set_default_uses_ir_leaf_fast_path_when_optimized() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn updateOrKeep(vec: Vector<Int>, idx: Int, value: Int) -> Vector<Int>
    Option.withDefault(Vector.set(vec, idx, value), vec)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("set_unchecked"));
        assert!(!entry.contains(".unwrap_or("));
    }

    #[test]
    fn vector_set_uses_owned_update_lowering() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn update(vec: Vector<Int>, idx: Int, value: Int) -> Option<Vector<Int>>
    Vector.set(vec, idx, value)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains(".set_owned("));
        assert!(!entry.contains(".set(idx as usize,"));
    }

    #[test]
    fn map_remove_uses_owned_update_lowering() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn dropKey(m: Map<String, Int>, key: String) -> Map<String, Int>
    Map.remove(m, key)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains(".remove_owned(&"));
    }

    /// A write whose later argument reads its map last takes the map after
    /// that argument; a fused self-keep `Vector.set`, whose default reads the
    /// vector last, keeps its shape.
    /// A raw `i64` argument cannot be bound, but when it has no effect and
    /// no later argument moves what it reads, the arguments after it are
    /// still bound first: `s.heap` is read before `s` moves, not cloned.
    #[test]
    fn a_quiet_raw_word_argument_does_not_stop_the_reads_after_it() {
        let mut ctx = ctx_from_source(
            r#"
module Demo
    exposes opaque [Word]

record Word
    value: Int

fn word(n: Int) -> Result<Word, String>
    match Bool.and(n >= -9223372036854775808, n <= 9223372036854775807)
        true -> Result.Ok(Word(value = n))
        false -> Result.Err("not an i64")

fn toInt(x: Word) -> Int
    x.value

record Store
    heap: Map<Int, String>
    count: Int

fn putAt(s: Store, a: Int, o: Option<String>) -> Store
    Store.update(s, heap = Map.set(s.heap, a, Option.withDefault(o, "")), count = s.count + 1)

fn keep(s: Store, w: Word) -> Store
    match s.count > 9
        true -> s
        false -> putAt(s, toInt(w), Map.get(s.heap, toInt(w)))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("-> i64 {"), "{entry}");
        assert!(!entry.contains("s.clone()"), "{entry}");
    }

    /// A function that hands a parameter back as it came (`pass`) still
    /// builds every value it returns when every call passes it a fresh one
    /// (here a constructor, through `first`'s own parameter, and a call bound
    /// first by the argument order), so a match on a call through it takes
    /// the fields out of the node instead of cloning them from the view.
    #[test]
    fn a_parameter_handed_back_keeps_a_call_fresh() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Step
    Go(Int, Step)
    Out(String)

fn go(k: Int, n: Step) -> Step
    Step.Go(k, n)

fn pass(k: Int, n: Step) -> Step
    match k <= 0
        true -> n
        false -> pass(k - 1, n)

fn first(k: Int, n: Step) -> Step
    match pass(k, n)
        Step.Go(x, rest) -> go(x + 1, rest)
        Step.Out(_) -> Step.Out("none")

fn wrapped(k: Int, n: Step) -> Step
    match pass(k, go(k, n))
        Step.Go(x, rest) -> go(x + 1, rest)
        Step.Out(_) -> Step.Out("none")

fn count(n: Step) -> Int
    match n
        Step.Go(x, rest) -> x + count(rest)
        Step.Out(_) -> 0

fn total() -> Int
    count(first(2, Step.Go(1, Step.Out("x")))) + count(wrapped(1, Step.Out("y")))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Both matches, the second on a call whose computed argument the
        // argument order bound first, take the fields out of the node.
        assert_eq!(
            entry.matches("try_take::<Step__Go>()").count(),
            2,
            "{entry}"
        );
        assert!(!entry.contains("rest.clone()"), "{entry}");
    }

    #[test]
    fn a_write_takes_its_target_after_the_arguments_that_read_it_last() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn numbered(names: List<String>, m: Map<String, Int>) -> Map<String, Int>
    match names
        [] -> m
        [n, ..rest] -> numbered(rest, Map.set(m, n, Map.len(m)))

fn kept(vec: Vector<Int>, idx: Int) -> Vector<Int>
    Option.withDefault(Vector.set(vec, idx, Vector.len(vec)), vec)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("m.insert_owned(n, __arg"), "{entry}");
        assert!(!entry.contains("m.clone()"), "{entry}");
        assert!(entry.contains("set_unchecked"), "{entry}");
    }

    #[test]
    fn semantic_keeps_known_leaf_wrapper_call_structured() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn cellAt(grid: Vector<Int>, idx: Int) -> Int
    Option.withDefault(Vector.get(grid, idx), 0)

fn read(grid: Vector<Int>, idx: Int) -> Int
    cellAt(grid, idx)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("cellAt(&grid, idx)"));
        assert!(!entry.contains("__aver_thin_arg0"));
    }

    #[test]
    fn optimized_keeps_known_leaf_wrapper_callsite_and_leaves_absorption_to_rust() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn cellAt(grid: Vector<Int>, idx: Int) -> Int
    Option.withDefault(Vector.get(grid, idx), 0)

fn read(grid: Vector<Int>, idx: Int) -> Int
    cellAt(grid, idx)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("cellAt(&grid, idx)"));
        assert!(!entry.contains("__aver_thin_arg0"));
    }

    #[test]
    fn optimized_keeps_known_dispatch_wrapper_callsite_and_leaves_absorption_to_rust() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn bucket(n: Int) -> Int
    match n == 0
        true -> 0
        false -> 1

fn readBucket(n: Int) -> Int
    bucket(n)
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("bucket(n)"));
        assert!(!entry.contains("__aver_thin_arg0"));
    }

    #[test]
    fn bool_match_on_gte_normalizes_to_base_comparison_when_optimized() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn bucket(n: Int) -> Int
    match n >= 10
        true -> 7
        false -> 3
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(entry.contains("if (n < aver_rt::AverInt::from_i64(10)) { aver_rt::AverInt::from_i64(3) } else { aver_rt::AverInt::from_i64(7) }"));
    }

    #[test]
    fn bool_match_stays_as_match_in_semantic_mode() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn bucket(n: Int) -> Int
    match n >= 10
        true -> 7
        false -> 3
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Both modes now use the normalized if-else form
        assert!(entry.contains("if (n < aver_rt::AverInt::from_i64(10)) { aver_rt::AverInt::from_i64(3) } else { aver_rt::AverInt::from_i64(7) }"));
    }

    #[test]
    fn wave2_generic_user_sum_match_emits_native_rust_match() {
        // rust-on-MIR Wave 2: a generic match over a user sum type (no
        // bool / list / dispatch-table shortcut) graduates through
        // `emit_mir_match`. The production output is byte-identical to
        // the HIR walker by the parity gate, so asserting the shape here
        // pins the graduated emit. `Shape.Circle(r)` / `Shape.Square(s)`
        // → a native Rust `match` with `Demo_Shape::Circle(r) => { … }`
        // arms.
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Shape
    Circle(Float)
    Square(Float)

fn area(sh: Shape) -> Float
    match sh
        Shape.Circle(r) -> r * r * 3.14
        Shape.Square(s) -> s * s
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(
            entry.contains("match sh {"),
            "generic user-sum match should emit a native Rust match on the borrowed subject: {entry}"
        );
        assert!(entry.contains("Shape::Circle(r) =>"));
        assert!(entry.contains("Shape::Square(s) =>"));
    }

    #[test]
    fn optimized_self_tco_uses_dispatch_table_for_wrapper_match() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn loop(r: Result<Int, String>) -> Int
    match r
        Result.Ok(n) -> n
        Result.Err(_) -> loop(Result.Ok(1))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Uses native Rust match directly. `r` is the match subject's
        // last use, so the `last_use` pass (now run by `ctx_from_source`
        // via the full pipeline, matching the CLI) lets it move into the
        // match without a `.clone()`.
        assert!(entry.contains("match r {"));
        assert!(entry.contains("Ok(n @ _)"));
        assert!(!entry.contains("__dispatch_subject"));
    }

    #[test]
    fn optimized_mutual_tco_uses_dispatch_table_for_wrapper_match() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn left(r: Result<Int, String>) -> Int
    match r
        Result.Ok(n) -> n
        Result.Err(_) -> right(Result.Ok(1))

fn right(r: Result<Int, String>) -> Int
    match r
        Result.Ok(n) -> n
        Result.Err(_) -> left(Result.Ok(1))
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Uses native Rust match directly. `r` is the match subject's
        // last use, so the `last_use` pass (now run by `ctx_from_source`
        // via the full pipeline, matching the CLI) lets it move into the
        // match without a `.clone()`.
        assert!(entry.contains("match r {"));
        assert!(entry.contains("Ok(n @ _)"));
        assert!(!entry.contains("__dispatch_subject"));
    }

    #[test]
    fn single_field_variant_display_avoids_vec_join() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Wrapper
    Wrap(Int)
    Pair(Int, Int)
    Empty
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Single-field variant Wrap(Int): should NOT use vec![].join()
        assert!(
            !entry.contains("vec![f0.aver_display_inner()].join"),
            "single-field variant should use direct format, not vec join:\n{}",
            entry
        );
        // Multi-field variant Pair(Int, Int): SHOULD still use vec![].join()
        assert!(
            entry.contains("vec![f0.aver_display_inner(), f1.aver_display_inner()].join(\", \")"),
            "multi-field variant should use vec join:\n{}",
            entry
        );
    }

    #[test]
    fn replay_codegen_wraps_guest_entry_in_scoped_runtime() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn runGuestProgram(path: String) -> Result<String, String>
    ! [Disk.readText]
    Disk.readText(path)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.guest_entry = Some("runGuestProgram".to_string());

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        let replay_support = generated_file(&out, "src/replay_support.rs");
        let cargo_toml = generated_file(&out, "Cargo.toml");

        assert!(entry.contains("aver_replay::with_guest_scope_result(\"runGuestProgram\""));
        assert!(replay_support.contains("pub mod aver_replay"));
        assert!(cargo_toml.contains("serde_json = \"1\""));
    }

    #[test]
    fn replay_codegen_uses_guest_args_param_override_when_present() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn runGuestProgram(path: String, guestArgs: List<String>) -> Result<String, String>
    ! [Args.get]
    Result.Ok(String.join(Args.get(), ","))
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.guest_entry = Some("runGuestProgram".to_string());

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        let cargo_toml = generated_file(&out, "Cargo.toml");

        assert!(entry.contains("aver_replay::with_guest_scope_args_result(\"runGuestProgram\""));
        assert!(entry.contains("guestArgs.clone()"));
        assert!(cargo_toml.contains("edition = \"2024\""));
    }

    /// A thin function is forced into its callers only while what it pastes
    /// into one call site, its forced callees included, stays within the
    /// budget. Down a chain whose every level calls the one below twice, the
    /// paste doubles per level until a level passes the budget and is left to
    /// LLVM; the level above it pastes only its own body again.
    #[test]
    fn forced_inlining_stops_where_a_chain_fans_out_past_the_budget() {
        let mut source = String::from(
            "module Demo\n\nfn g0(x: Int) -> Int\n    match x > 1000\n        true -> 0\n        false -> x + 1\n",
        );
        for level in 1..=8 {
            let below = level - 1;
            source.push_str(&format!(
                "\nfn g{level}(x: Int) -> Int\n    match x > 1000\n        true -> 0\n        false -> g{below}(x) + g{below}(x + 1)\n"
            ));
        }
        source.push_str("\nfn main() -> Int\n    g8(1)\n");
        let mut ctx = ctx_from_source(&source, "demo");
        let out = transpile(&mut ctx);
        let entry = generated_file(&out, "src/aver_generated/entry/mod.rs");
        let hint = |name: &str| {
            let at = entry
                .find(&format!("pub fn {name}("))
                .unwrap_or_else(|| panic!("{name} emitted:\n{entry}"));
            entry[..at]
                .trim_end()
                .lines()
                .last()
                .unwrap_or_default()
                .to_string()
        };
        assert_eq!(hint("g0"), "#[inline(always)]", "{entry}");
        assert_eq!(hint("g1"), "#[inline(always)]", "{entry}");
        let left_to_llvm: Vec<usize> = (0..=8)
            .filter(|level| hint(&format!("g{level}")) == "#[inline]")
            .collect();
        assert!(
            !left_to_llvm.is_empty() && !left_to_llvm.contains(&0),
            "a level past the budget is left to LLVM: {left_to_llvm:?}\n{entry}"
        );
    }

    #[cfg(feature = "runtime")]
    #[test]
    fn rust_allocator_option_adds_mimalloc_only_when_chosen() {
        use crate::config::RustAllocator;
        let emit = |allocator| {
            let mut ctx = ctx_from_source(
                "module Demo\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(\"hi\")\n",
                "demo",
            );
            super::transpile_with_provider_manifest_for_project(
                &mut ctx,
                None,
                &std::collections::BTreeSet::new(),
                None,
                // Many threads, so that the allocator is the only runtime
                // feature either manifest names.
                crate::config::RustOptions {
                    allocator,
                    threads: crate::config::RustThreads::Many,
                    ..Default::default()
                },
            )
            .expect("transpile")
        };
        let system = emit(RustAllocator::System);
        let mimalloc = emit(RustAllocator::Mimalloc);

        assert!(!generated_file(&system, "Cargo.toml").contains("mimalloc"));
        assert!(!generated_file(&system, "src/main.rs").contains("global_allocator"));
        assert!(generated_file(&mimalloc, "Cargo.toml").contains("features = [\"mimalloc\"]"));
        assert_eq!(
            generated_file(&mimalloc, "src/main.rs"),
            format!(
                "{}\n#[global_allocator]\nstatic GLOBAL: aver_rt::MiMalloc = aver_rt::MiMalloc;\n",
                generated_file(&system, "src/main.rs")
            )
        );
        for (path, content) in &system.files {
            if path != "Cargo.toml" && path != "src/main.rs" {
                assert_eq!(generated_file(&mimalloc, path), content, "{path}");
            }
        }
    }

    /// `[rust] threads = "one"`: the product runs in sequence on the thread
    /// that reaches it, aver-rt counts references plainly, and nothing else
    /// of the program changes. A service that may run Aver code on threads of
    /// its own is refused.
    #[cfg(feature = "runtime")]
    #[test]
    fn one_thread_runs_products_in_sequence_and_counts_plainly() {
        use crate::config::RustThreads;
        let source = "module Demo\n\nfn twice(n: Int) -> Int\n    n + n\n\nfn both(n: Int) -> Int\n    match (twice(n), twice(n + 1))!\n        (a, b) -> a + b\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromInt(both(3)))\n";
        let emit = |source: &str, threads| {
            let mut ctx = ctx_from_source(source, "demo");
            super::transpile_with_provider_manifest_for_project(
                &mut ctx,
                None,
                &std::collections::BTreeSet::new(),
                None,
                crate::config::RustOptions {
                    threads,
                    ..Default::default()
                },
            )
        };
        let many = emit(source, RustThreads::Many).expect("transpile");
        let one = emit(source, RustThreads::One).expect("transpile");
        let entry = |out: &crate::codegen::ProjectOutput| {
            generated_file(out, "src/aver_generated/entry/mod.rs").to_string()
        };

        assert!(
            entry(&many).contains("aver_rt::work::scope"),
            "{}",
            entry(&many)
        );
        assert!(
            !entry(&one).contains("aver_rt::work::scope"),
            "{}",
            entry(&one)
        );
        assert!(!entry(&one).contains("spawn_branch"), "{}", entry(&one));
        assert!(!generated_file(&many, "Cargo.toml").contains("plain-counts"));
        assert!(generated_file(&one, "Cargo.toml").contains("\"plain-counts\""));

        let threaded = "module Demo\n\nfn main() -> Unit\n    ! [Tcp.connect, Console.print]\n    match Tcp.connect(\"localhost\", 1)\n        Result.Ok(_) -> Console.print(\"up\")\n        Result.Err(e) -> Console.print(e)\n";
        let Err(refused) = emit(threaded, RustThreads::One) else {
            panic!("Tcp is refused on one thread");
        };
        assert!(refused.contains("uses Tcp"), "{refused}");
        assert!(emit(threaded, RustThreads::Many).is_ok());
    }

    /// `[rust] threads = "auto"` builds for one thread a program in which
    /// nothing runs Aver code on a thread of its own, and for many one with
    /// an independent product (in a module too), a service other than the
    /// one-thread ones; it says which and why. Verify cases next to a
    /// module-level binding keep one thread: under `cargo test` the cases
    /// run one at a time. `"many"` keeps threads for a program without
    /// A string a pattern binds out of a node and only compares or hands to
    /// a lent param is borrowed (`let op = &fields.2;`), not copied: a copy
    /// is an atomic increment and decrement on a node every thread may
    /// share. A param matched against literals is lent, and its match reads
    /// the `&str` in place. A component the arm keeps is still copied.
    #[test]
    fn string_parts_only_compared_are_borrowed() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

type Name
    Anon
    Str(Name, String, Int)

fn isNatOp(op: String) -> Bool
    match op
        "add" -> true
        "sub" -> true
        _ -> false

fn arity(n: Name) -> Int
    match n
        Name.Str(Name.Str(Name.Anon, "Nat", _), op, _) -> match isNatOp(op)
            true -> 2
            false -> match op == "succ"
                true -> 1
                false -> 0
        _ -> 0

fn kept(n: Name) -> String
    match n
        Name.Str(_, s, _) -> s
        Name.Anon -> ""

fn main() -> Unit
    ! [Console.print]
    Console.print(String.fromInt(arity(Name.Str(Name.Str(Name.Anon, "Nat", 0), "add", 1))))
    Console.print(kept(Name.Anon))
"#,
            "demo",
        );
        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        let body = |name: &str| {
            let at = entry
                .find(&format!("pub fn {name}("))
                .unwrap_or_else(|| panic!("fn {name}"));
            let rest = &entry[at..];
            &rest[..rest.find("\n}\n").expect("end of fn")]
        };
        let is_nat_op = body("isNatOp");
        assert!(is_nat_op.contains("op @ _: &AverStr"), "{is_nat_op}");
        assert!(!is_nat_op.contains(".clone()"), "{is_nat_op}");
        let arity = body("arity");
        assert!(arity.contains("let op = &____pat0_fields."), "{arity}");
        assert!(arity.contains("match &**__pat2 {"), "{arity}");
        assert!(!arity.contains(".clone()"), "{arity}");
        let kept = body("kept");
        assert!(
            kept.contains(".clone()"),
            "a kept component is copied: {kept}"
        );
    }

    /// A build that freezes (atomic counts and a product) freezes the value
    /// of a module-level binding once it is computed, so the copies every
    /// read makes on every thread write no count; a build for one thread
    /// counts plainly and freezes nothing.
    #[cfg(feature = "runtime")]
    #[test]
    fn module_binding_values_are_frozen_where_the_build_freezes() {
        use crate::config::RustThreads;
        let source = "module Demo\n\nnames = [\"nat\", \"int\"]\n\nfn count(n: Int) -> Int\n    List.len(names) + n\n\nfn both(n: Int) -> Int\n    match (count(n), count(n + 1))!\n        (a, b) -> a + b\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromInt(both(3)))\n";
        let emit = |threads| {
            super::transpile_with_provider_manifest_for_project(
                &mut ctx_from_source(source, "demo"),
                None,
                &std::collections::BTreeSet::new(),
                None,
                crate::config::RustOptions {
                    threads,
                    ..Default::default()
                },
            )
            .expect("transpile")
        };
        let many = emit(RustThreads::Many);
        let entry = generated_file(&many, "src/aver_generated/entry/mod.rs");
        let getter = entry
            .split("pub fn __binding_names()")
            .nth(1)
            .expect("the getter of names");
        let getter = &getter[..getter.find("\n}").expect("its end")];
        assert!(
            getter.contains("aver_rt::freeze::kept(|__f|")
                && getter.contains("(&aver_rt::freeze::Probe(&__value)).freeze_into(__f)"),
            "{getter}"
        );
        let one = emit(RustThreads::One);
        assert!(
            !generated_file(&one, "src/aver_generated/entry/mod.rs").contains("freeze::kept"),
            "a one-thread build freezes nothing"
        );
    }

    /// any, and `"one"` runs a product in sequence.
    #[cfg(feature = "runtime")]
    #[test]
    fn auto_threads_choose_one_only_when_nothing_runs_on_threads_of_its_own() {
        use crate::config::RustThreads;
        let emit = |ctx: &mut crate::codegen::CodegenContext, threads| {
            super::transpile_with_provider_manifest_for_project(
                ctx,
                None,
                &std::collections::BTreeSet::new(),
                None,
                crate::config::RustOptions {
                    threads,
                    ..Default::default()
                },
            )
            .expect("transpile")
        };
        let plain = |out: &crate::codegen::ProjectOutput| {
            generated_file(out, "Cargo.toml").contains("\"plain-counts\"")
        };
        let from = |source: &str, threads| emit(&mut ctx_from_source(source, "demo"), threads);

        let quiet = "module Demo\n\nfn twice(n: Int) -> Int\n    n + n\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromInt(twice(3)))\n";
        let auto = from(quiet, RustThreads::Auto);
        assert!(plain(&auto));
        assert_eq!(
            auto.threads.as_deref(),
            Some(
                "threads: one (auto: no independent product, no service that runs Aver code on threads of its own)"
            )
        );
        let many = from(quiet, RustThreads::Many);
        assert!(!plain(&many));
        assert_eq!(many.threads, None);

        let product = "module Demo\n\nfn twice(n: Int) -> Int\n    n + n\n\nfn both(n: Int) -> Int\n    match (twice(n), twice(n + 1))!\n        (a, b) -> a + b\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromInt(both(3)))\n";
        let auto = from(product, RustThreads::Auto);
        assert!(!plain(&auto));
        assert_eq!(
            auto.threads.as_deref(),
            Some("threads: many (auto: the independent product in fn both (line 7))")
        );
        assert!(
            generated_file(&auto, "src/aver_generated/entry/mod.rs")
                .contains("aver_rt::work::scope")
        );
        let one = from(product, RustThreads::One);
        assert!(plain(&one));
        assert!(
            !generated_file(&one, "src/aver_generated/entry/mod.rs")
                .contains("aver_rt::work::scope")
        );

        let tcp = "module Demo\n\nfn main() -> Unit\n    ! [Tcp.connect, Console.print]\n    match Tcp.connect(\"localhost\", 1)\n        Result.Ok(_) -> Console.print(\"up\")\n        Result.Err(e) -> Console.print(e)\n";
        let auto = from(tcp, RustThreads::Auto);
        assert!(!plain(&auto));
        let why = auto.threads.unwrap_or_default();
        assert!(
            why.starts_with("threads: many (auto: fn main uses Tcp.connect (line 4)"),
            "{why}"
        );

        let tested = "module Demo\n\nbase = 40\n\nfn plus(n: Int) -> Int\n    n + base\n\nverify plus\n    plus(2) => 42\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromInt(plus(2)))\n";
        let auto = from(tested, RustThreads::Auto);
        assert!(plain(&auto));
        assert_eq!(
            auto.threads.as_deref(),
            Some(
                "threads: one (auto: no independent product, no service that runs Aver code on threads of its own)"
            )
        );
        let lock = "let _alone = aver_rt::one_case_at_a_time();";
        let tests = generated_file(&auto, "src/verify.rs");
        assert!(tests.contains(lock), "{tests}");
        // With atomic counts the cases run at once, as before.
        let many = from(tested, RustThreads::Many);
        let tests = generated_file(&many, "src/verify.rs");
        assert!(!tests.contains(lock), "{tests}");

        // A product in a module the entry depends on decides as one in the
        // entry does.
        let mut ctx = ctx_from_multi(
            "module Entry\n    depends [Worker]\n    intent = \"Entry.\"\n    effects []\n\nfn main() -> Int\n    Worker.both(3)\n",
            &[(
                "Worker",
                "module Worker\n    exposes [both]\n    intent = \"Worker.\"\n    effects []\n\nfn twice(n: Int) -> Int\n    n + n\n\nfn both(n: Int) -> Int\n    match (twice(n), twice(n + 1))!\n        (a, b) -> a + b\n",
            )],
            "demo",
        );
        let auto = emit(&mut ctx, RustThreads::Auto);
        assert!(!plain(&auto));
        assert_eq!(
            auto.threads.as_deref(),
            Some(
                "threads: many (auto: the independent product in fn both (module Worker, line 10))"
            )
        );
    }

    /// aver-rt's `equality-classes` is on only in a crate whose generated
    /// `==` calls `node_classed`: a recursive sum's, unless
    /// `[rust] equality_classes = 0`.
    #[cfg(feature = "runtime")]
    #[test]
    fn equality_classes_feature_follows_node_classed_calls() {
        let emit = |source: &str, equality_classes| {
            let mut ctx = ctx_from_source(source, "demo");
            super::transpile_with_provider_manifest_for_project(
                &mut ctx,
                None,
                &std::collections::BTreeSet::new(),
                None,
                crate::config::RustOptions {
                    equality_classes,
                    ..Default::default()
                },
            )
            .expect("transpile")
        };
        let classed = |out: &crate::codegen::ProjectOutput| {
            let calls = out
                .files
                .iter()
                .any(|(path, text)| path.ends_with(".rs") && text.contains("node_classed"));
            let feature = generated_file(out, "Cargo.toml").contains("\"equality-classes\"");
            assert_eq!(calls, feature, "{}", generated_file(out, "Cargo.toml"));
            feature
        };
        let flat =
            "module Demo\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(\"hi\")\n";
        assert!(!classed(&emit(flat, 12)));
        let tree = "module Demo\n\ntype Tree\n    Leaf(Int)\n    Node(Tree, Tree)\n\nfn same(a: Tree, b: Tree) -> Bool\n    a == b\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(String.fromBool(same(Tree.Leaf(1), Tree.Node(Tree.Leaf(1), Tree.Leaf(2)))))\n";
        assert!(classed(&emit(tree, 12)));
        assert!(!classed(&emit(tree, 0)));
    }

    /// A program that reaches a capability is a library plus a binary. Only
    /// the library may declare the generated modules: a binary declaring them
    /// too compiles the whole program a second time as an unrelated crate.
    #[test]
    fn a_program_with_a_capability_is_compiled_into_one_crate() {
        let mut ctx = ctx_from_source(
            "module Demo\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(\"hi\")\n",
            "demo-app",
        );
        ctx.emit_replay_runtime = true;
        let out = transpile(&mut ctx);
        let library = generated_file(&out, "src/lib.rs");
        let binary = generated_file(&out, "src/main.rs");
        for module in [
            "aver_generated",
            "runtime_support",
            "provider_support",
            "replay_support",
        ] {
            assert!(library.contains(&format!("mod {module};")), "{library}");
            assert!(!binary.contains(&format!("mod {module};")), "{binary}");
        }
        assert!(binary.contains("pub use demo_app::*;"), "{binary}");
        assert!(binary.contains("fn bootstrap_provider_bindings()"));
        let manifest = generated_file(&out, "Cargo.toml");
        assert!(manifest.contains("[lib]\ntest = false\ndoctest = false\n"));

        // The self-host is built as a binary target of the compiler's own
        // package, so it keeps one self-contained binary crate.
        let mut ctx = ctx_from_source(
            "module Demo\n\nfn main() -> Unit\n    ! [Console.print]\n    Console.print(\"hi\")\n",
            "demo",
        );
        ctx.emit_self_host_support = true;
        let out = transpile(&mut ctx);
        assert!(!out.files.iter().any(|(path, _)| path == "src/lib.rs"));
        assert!(generated_file(&out, "src/main.rs").contains("pub mod aver_generated;"));
        assert!(!generated_file(&out, "Cargo.toml").contains("[lib]"));
    }

    #[test]
    fn replay_codegen_wraps_root_main_when_no_guest_entry_is_set() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;

        let out = transpile(&mut ctx);
        let root_main = generated_file(&out, "src/main.rs");

        assert!(
            root_main.contains("aver_replay::with_guest_scope(\"main\", serde_json::Value::Null")
        );
    }

    #[test]
    fn replay_codegen_bakes_the_recorded_source_unless_a_guest_entry_is_set() {
        let recorded_source = || {
            Some(crate::codegen::RecordedSource {
                program_file: "main.av".to_string(),
                module_root: "/abs/root".to_string(),
            })
        };

        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.recorded_source = recorded_source();

        let out = transpile(&mut ctx);
        let replay_support = generated_file(&out, "src/replay_support.rs");
        assert!(replay_support.contains("const COMPILED_PROGRAM_FILE: &str = \"main.av\";"));
        assert!(replay_support.contains("const COMPILED_MODULE_ROOT: &str = \"/abs/root\";"));

        let mut ctx = ctx_from_source(
            r#"
module Demo

fn runGuestProgram(path: String) -> Result<String, String>
    ! [Disk.readText]
    Disk.readText(path)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.recorded_source = recorded_source();
        ctx.guest_entry = Some("runGuestProgram".to_string());

        let out = transpile(&mut ctx);
        let replay_support = generated_file(&out, "src/replay_support.rs");
        assert!(replay_support.contains("const COMPILED_PROGRAM_FILE: &str = \"\";"));
        assert!(replay_support.contains("const COMPILED_MODULE_ROOT: &str = \".\";"));
    }

    #[test]
    fn runtime_policy_codegen_uses_runtime_loader() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.runtime_policy_from_env = true;

        let out = transpile(&mut ctx);
        let library = generated_file(&out, "src/lib.rs");
        let replay_support = generated_file(&out, "src/replay_support.rs");
        let cargo_toml = generated_file(&out, "Cargo.toml");

        assert!(!library.contains("mod policy_support;"));
        assert!(replay_support.contains("load_runtime_policy_from_env"));
        assert!(cargo_toml.contains("url = \"2\""));
        assert!(cargo_toml.contains("toml = \"0.8\""));
    }

    #[test]
    fn runtime_policy_configures_the_generated_tcp_provider() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<Unit, String>
    ! [Tcp.ping]
    Tcp.ping("127.0.0.1", 1)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.runtime_policy_from_env = true;

        let out = transpile(&mut ctx);
        let provider_support = generated_file(&out, "src/provider_support.rs");
        let replay_support = generated_file(&out, "src/replay_support.rs");

        assert!(provider_support.contains("crate::aver_replay::tcp_provider_settings_from_env()?"));
        assert!(provider_support.contains("StandardTcpProvider::new(standard_tcp_settings)"));
        assert!(replay_support.contains("pub(crate) fn tcp_provider_settings_from_env()"));
        assert!(replay_support.contains("validate_effect_section_keys(name, section)"));
    }

    #[test]
    fn embedded_policy_configures_the_generated_tcp_provider() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<Unit, String>
    ! [Tcp.ping]
    Tcp.ping("127.0.0.1", 1)
"#,
            "demo",
        );
        ctx.policy = Some(
            crate::config::ProjectConfig::parse(
                "[effects.Tcp]\nconnect_timeout_secs = 7\nrequest_idle_timeout_secs = 45\nmax_connections = 128\n",
            )
            .expect("Tcp policy"),
        );

        let out = transpile(&mut ctx);
        let provider_support = generated_file(&out, "src/provider_support.rs");

        assert!(provider_support.contains("TcpSettings::from_policy(7, 45, 128)?"));
        assert!(provider_support.contains("StandardTcpProvider::new(standard_tcp_settings)"));
    }

    #[test]
    fn replay_codegen_can_keep_embedded_policy_when_requested() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.policy = Some(crate::config::ProjectConfig {
            effect_policies: std::collections::HashMap::new(),
            tcp_settings: crate::config::TcpEffectSettings::default(),
            tcp_settings_configured: false,
            check_suppressions: Vec::new(),
            verify: crate::config::VerifySettings::default(),
            independence_mode: crate::config::IndependenceMode::default(),
            shape_layers: Vec::new(),
            shape_expected: Vec::new(),
            provider_manifest: None,
            work_max_jobs: None,
            rust: crate::config::RustOptions::default(),
        });

        let out = transpile(&mut ctx);
        let library = generated_file(&out, "src/lib.rs");
        let replay_support = generated_file(&out, "src/replay_support.rs");

        assert!(library.contains("mod policy_support;"));
        assert!(replay_support.contains("aver_policy::check_disk"));
        assert!(!replay_support.contains("RuntimeEffectPolicy"));
    }

    #[test]
    fn self_host_support_is_emitted_as_separate_module() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn runGuestProgram(prog: Int, moduleFns: Int) -> Result<String, String>
    Result.Ok("ok")
"#,
            "demo",
        );
        ctx.emit_self_host_support = true;
        ctx.guest_entry = Some("runGuestProgram".to_string());

        let out = transpile(&mut ctx);
        let root_main = generated_file(&out, "src/main.rs");
        let runtime_support = generated_file(&out, "src/runtime_support.rs");
        let self_host_support = generated_file(&out, "src/self_host_support.rs");
        let entry = generated_rust_entry_file(&out);

        assert!(root_main.contains("mod self_host_support;"));
        assert!(!runtime_support.contains("with_fn_store"));
        assert!(self_host_support.contains("pub fn with_program_fn_store"));
        assert!(entry.contains("crate::self_host_support::with_program_fn_store("));
    }

    #[test]
    fn independent_product_codegen_avoids_string_specific_error_type() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn left() -> Result<Int, Int>
    Result.Ok(1)

fn right() -> Result<Int, Int>
    Result.Ok(2)

fn main() -> Result<Tuple<Int, Int>, Int>
    data = (left(), right())?!
    Result.Ok(data)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        assert!(!entry.contains("Ok::<_, aver_rt::AverStr>"));
        assert!(entry.contains("crate::aver_replay::exit_effect_group();"));
        assert!(entry.contains("match (__r0, __r1)"));
        assert!(!entry.contains("let __r0 = left()?;"));
    }

    #[test]
    fn independent_product_codegen_emits_cancel_runtime_and_scope_propagation() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn left() -> Result<Int, String>
    Result.Ok(1)

fn right() -> Result<Int, String>
    Result.Ok(2)

fn main() -> Result<Tuple<Int, Int>, String>
    data = (left(), right())?!
    Result.Ok(data)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.policy = Some(crate::config::ProjectConfig {
            effect_policies: std::collections::HashMap::new(),
            tcp_settings: crate::config::TcpEffectSettings::default(),
            tcp_settings_configured: false,
            check_suppressions: Vec::new(),
            verify: crate::config::VerifySettings::default(),
            independence_mode: crate::config::IndependenceMode::Cancel,
            shape_layers: Vec::new(),
            shape_expected: Vec::new(),
            provider_manifest: None,
            work_max_jobs: None,
            rust: crate::config::RustOptions::default(),
        });

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);
        let runtime_support = generated_file(&out, "src/runtime_support.rs");
        let replay_support = generated_file(&out, "src/replay_support.rs");

        assert!(entry.contains("crate::run_cancelable_branch"));
        assert!(entry.contains("capture_parallel_scope_context"));
        assert!(entry.contains("crate::spawn_branch(__s, move ||"));
        assert!(entry.contains("crate::run_first_branch(__h0)"));
        assert!(runtime_support.contains("pub fn run_cancelable_branch"));
        assert!(runtime_support.contains("pub fn run_first_branch"));
        assert!(runtime_support.contains("panic_any(AverCancelled)"));
        assert!(replay_support.contains("pub fn capture_parallel_scope_context"));
        assert!(replay_support.contains("pub fn independence_mode_is_cancel()"));
    }

    #[test]
    fn runtime_policy_codegen_parses_independence_mode() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;
        ctx.runtime_policy_from_env = true;

        let out = transpile(&mut ctx);
        let replay_support = generated_file(&out, "src/replay_support.rs");

        assert!(replay_support.contains("independence_mode_cancel"));
        assert!(replay_support.contains("[independence].mode must be 'complete' or 'cancel'"));
    }

    #[test]
    fn effectful_codegen_inserts_cancel_checkpoint_before_builtin_calls() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn main() -> Result<String, String>
    ! [Disk.readText]
    Disk.readText("demo.av")
"#,
            "demo",
        );

        let out = transpile(&mut ctx);
        let entry = generated_rust_entry_file(&out);

        // Disk is a provider-backed standard capability now, so the call
        // goes through the typed provider door — but the cancel
        // checkpoint must still fire before the host boundary, exactly
        // like the builtin table always did.
        assert!(entry.contains("crate::cancel_checkpoint_now();"));
        assert!(entry.contains("crate::provider_support::invoke"));
        assert!(!entry.contains("aver_rt::read_text"));
    }

    #[test]
    fn replay_support_matches_group_effects_by_occurrence_and_args() {
        let mut ctx = ctx_from_source(
            r#"
module Demo

fn left() -> Result<Int, String>
    Result.Ok(1)

fn right() -> Result<Int, String>
    Result.Ok(2)

fn main() -> Result<Tuple<Int, Int>, String>
    data = (left(), right())?!
    Result.Ok(data)
"#,
            "demo",
        );
        ctx.emit_replay_runtime = true;

        let out = transpile(&mut ctx);
        let replay_support = generated_file(&out, "src/replay_support.rs");

        assert!(replay_support.contains("candidate.effect_occurrence"));
        assert!(replay_support.contains("!replay_args_match(&candidate.args, &args)"));
    }

    #[test]
    fn same_bare_name_in_two_modules_keeps_its_own_derives() {
        // jasisz/aver#1134 — two modules each declare `Progress`. The carrier
        // analysis decided a type's derives by resolving its UNQUALIFIED name
        // back to a declaration, so the Eq/Hash answer found for one twin
        // landed on the other: a record holding a value that can never be Eq
        // came out `#[derive(.., Eq, Hash)]` and `cargo build` failed on the
        // bounds, after check, verify and compile had all passed.
        let ctx = ctx_from_multi(
            r#"
module Entry
    depends [Snapshot, Bodies]
    intent = "Two dependencies that each declare a record named Progress."
    effects []

fn main() -> Int
    Snapshot.done(Snapshot.Progress(done = 1)) + Bodies.count(Bodies.Progress(ratio = 0.5))
"#,
            &[
                (
                    "Snapshot",
                    r#"
module Snapshot
    exposes [Progress, done]
    intent = "An all-Int record, usable as a map key."
    effects []

record Progress
    done: Int

fn done(p: Progress) -> Int
    ? "Reads the counter."
    p.done

verify done
    done(Progress(done = 1)) => 1
"#,
                ),
                (
                    "Bodies",
                    r#"
module Bodies
    exposes [Progress, count]
    intent = "A same-named record carrying something that can never be Eq."
    effects []

record Progress
    ratio: Float

fn count(p: Progress) -> Int
    ? "Ignores the ratio."
    0

verify count
    count(Progress(ratio = 0.5)) => 0
"#,
                ),
            ],
            "collision",
        );

        let progress_of = |prefix: &str| {
            ctx.modules
                .iter()
                .find(|m| m.prefix == prefix)
                .unwrap_or_else(|| panic!("module {prefix} should be loaded"))
                .type_defs
                .iter()
                .find(|td| crate::codegen::common::type_def_name(td) == "Progress")
                .unwrap_or_else(|| panic!("{prefix} should declare Progress"))
        };

        let snapshot =
            crate::codegen::rust::toplevel::emit_public_type_def(progress_of("Snapshot"), &ctx);
        let bodies =
            crate::codegen::rust::toplevel::emit_public_type_def(progress_of("Bodies"), &ctx);

        assert!(
            snapshot.contains("Eq, Hash"),
            "an all-Int record is a usable map key, got:\n{snapshot}"
        );
        assert!(
            !bodies.contains("Eq, Hash"),
            "a record holding a Float can never be Eq, and its same-named twin must not answer for it, got:\n{bodies}"
        );
    }

    #[test]
    fn a_field_naming_a_duplicated_type_resolves_in_its_own_module() {
        // jasisz/aver#1134, one level down: the derives must describe the
        // struct that is actually emitted. `Walk.step` is written bare, and
        // the field emitter resolves it in the declaring module — so the
        // derive analysis has to resolve it the same way. Resolving it
        // first-match-wins across modules picked the other `Progress` and
        // derived `Eq` for a struct whose field holds an `f64`.
        let ctx = ctx_from_multi(
            r#"
module Entry
    depends [Snapshot, Bodies]
    intent = "Two dependencies that each declare a record named Progress."
    effects []

fn main() -> Int
    Snapshot.done(Snapshot.Progress(done = 1)) + Bodies.count(Bodies.Walk(step = Bodies.Progress(ratio = 0.5)))
"#,
            &[
                (
                    "Snapshot",
                    r#"
module Snapshot
    exposes [Progress, done]
    intent = "An all-Int record, usable as a map key."
    effects []

record Progress
    done: Int

fn done(p: Progress) -> Int
    ? "Reads the counter."
    p.done

verify done
    done(Progress(done = 1)) => 1
"#,
                ),
                (
                    "Bodies",
                    r#"
module Bodies
    exposes [Progress, Walk, count]
    intent = "A same-named record, and a holder naming it bare."
    effects []

record Progress
    ratio: Float

record Walk
    step: Progress

fn count(w: Walk) -> Int
    ? "Ignores the walk."
    0

verify count
    count(Walk(step = Progress(ratio = 0.5))) => 0
"#,
                ),
            ],
            "collisionfield",
        );

        let bodies = ctx
            .modules
            .iter()
            .find(|m| m.prefix == "Bodies")
            .expect("Bodies should be loaded");
        let walk = bodies
            .type_defs
            .iter()
            .find(|td| crate::codegen::common::type_def_name(td) == "Walk")
            .expect("Bodies should declare Walk");

        let emitted = crate::codegen::rust::toplevel::emit_public_type_def(walk, &ctx);
        assert!(
            !emitted.contains("Eq, Hash"),
            "Walk holds Bodies.Progress, which holds a Float, so it can carry neither, got:\n{emitted}"
        );
    }
}

/// The type this program keys its wait sets by, as the Rust backend needs it:
/// to name `Wait.poll`'s concrete signature and to emit a provider codec for
/// the key beside the program's own types.
///
/// A program that keys two waits differently is refused at the compile door,
/// over this same whole program, so a disagreement here cannot reach a
/// generated crate; this reads the same annotations and answers `None` when
/// the program names no wait at all.
pub(super) fn wait_key_type(ctx: &CodegenContext) -> Option<crate::ast::Type> {
    crate::capability::work::wait_key_type(&ctx.items, &ctx.modules)
}

/// Whether `type_def`, declared in `module`, is the type this program keys
/// its wait sets by. The entry module writes a bare name; a dependency's is
/// reached through its own prefix, and either spelling may appear in the
/// annotation that named the wait set.
fn is_wait_key_type_def(
    wait_key: Option<&crate::ast::Type>,
    type_def: &crate::ast::TypeDef,
    module: Option<&str>,
) -> bool {
    // backend-link-stage: the wait key reaches this backend by its spelled
    // name on purpose. The checker's stamp carries a `TypeId` of the checker's
    // own table, which this backend's symbol table does not know, so
    // `forget_type_ids` drops it before the key is handed over and the name is
    // the only identity left to link the program's type by.
    let Some(crate::ast::Type::Named { name, .. }) = wait_key else {
        return false;
    };
    let declared = crate::codegen::common::type_def_name(type_def);
    let qualified = module.map(|module| format!("{module}.{declared}"));
    name == declared || qualified.is_some_and(|qualified| *name == qualified)
}
