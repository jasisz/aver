//! Oracle-aware VM verify runner. Shared between `aver verify` (bin) and
//! `aver audit` (lib `diagnostics::analyze`) so every consumer sees the
//! same case-pass/fail outcomes for a given source.
//!
//! Covers the Oracle v1 extras that plain VM eval doesn't: LHS trace-
//! projection stripping, per-case `given` stub installation into the VM,
//! trace-event collection + projection back into the assertion value,
//! and `apply_trace_projection` for `.trace.{length,event,contains}` /
//! `.trace.group(N).*` shapes.

use std::collections::HashMap;
use std::sync::Arc as Rc;

use crate::ast::{
    Expr, FnBody, FnDef, SourceSpan, Spanned, TopLevel, VerifyBlock, VerifyGiven, VerifyKind,
};
use crate::checker::{
    VerifyBudgetInfo, VerifyCaseOutcome, VerifyCaseResult, VerifyLawContext, VerifyResult,
    expr_to_str, merge_verify_blocks,
};
use crate::config::ProjectConfig;
use crate::nan_value::{Arena, NanValueConvert};
use crate::types::checker::effect_classification::{
    EffectDimension, classify, classify_with_registry, is_classified,
};
use crate::types::checker::hostile_effects::hostile_profiles_for;
use crate::value::{Value, aver_repr, list_from_vec};
use crate::verify_law::expand::{ExpandedCase, ExpansionMode, expand_law_cases};
use crate::vm;

mod law_helpers;
use law_helpers::{LawCaseArguments, LawHelpers};

/// Replace `block.cases` with the hostile expansion of its law template,
/// then layer effect-side hostile on top: each case is multiplied by the
/// cartesian product of `(method, profile)` adversarial responses for
/// every classified effect the fn declares. Both expansions run together
/// when `--hostile` is on; cases the user wrote stay as-is (origin=false,
/// profiles=[]), value-hostile cases get origin=true / profiles=[],
/// effect-hostile cases get origin=true / profiles=[(method, profile),...].
///
/// No-op for non-law blocks on the value side (hostile only expands
/// `given` *domains*, which exist in law form), but effect-side hostile
/// applies to both forms since classified effects are independent of
/// `given` shape.
///
/// Returns `Err` when the cartesian would exceed `max_cases` — the same
/// ceiling the parser applies to declared expansion (`[verify] max-cases`,
/// default [`crate::config::DEFAULT_VERIFY_MAX_CASES`]), because hostile
/// expansion is unbounded *in principle*: value-side boundary sets multiply
/// with the per-method profile cartesian, so a fn with 3 classified effects
/// (5 × 4 × 3 = 60 worlds) and a `given x: Int = 0..100` would balloon to
/// 6_000 cases per declared case. Over-budget blocks fail with a runtime
/// error pointing at the law's source line so the user can tighten the
/// `given` domain, drop a `when` guard, or raise `max-cases` deliberately.
type HostileCaseTuple = (
    Spanned<Expr>,
    Spanned<Expr>,
    bool,
    Vec<(String, Spanned<Expr>)>,
    Option<Spanned<Expr>>,
);

#[allow(dead_code)]
pub(crate) fn apply_hostile_expansion(
    block: &mut VerifyBlock,
    items: &[TopLevel],
) -> Result<(), String> {
    apply_hostile_expansion_with_registry(
        block,
        items,
        &crate::capability::CapabilityRegistry::default(),
        crate::config::DEFAULT_VERIFY_MAX_CASES,
    )
}

pub(crate) fn apply_hostile_expansion_with_registry(
    block: &mut VerifyBlock,
    items: &[TopLevel],
    capabilities: &crate::capability::CapabilityRegistry,
    max_cases: usize,
) -> Result<(), String> {
    let value_expanded: Vec<HostileCaseTuple> = match &block.kind {
        VerifyKind::Law(law) => expand_law_cases(law, ExpansionMode::Hostile)
            .into_iter()
            .map(|c: ExpandedCase| (c.lhs, c.rhs, c.from_hostile, c.bindings, c.guard))
            .collect(),
        VerifyKind::Cases => block
            .cases
            .iter()
            .enumerate()
            .map(|(idx, (lhs, rhs))| {
                (
                    lhs.clone(),
                    rhs.clone(),
                    block
                        .case_hostile_origins
                        .get(idx)
                        .copied()
                        .unwrap_or(false),
                    block.case_givens.get(idx).cloned().unwrap_or_default(),
                    None,
                )
            })
            .collect(),
    };

    let effect_combos =
        collect_effect_profile_combinations_with_registry(block, items, capabilities);
    let fn_uses_independent_product = fn_body_uses_independent_product(block, items);

    // Pre-flight cap check. The post-expansion length is
    // value_expanded × (1 + |effect_combos|) × (order-axis multiplier),
    // where the order-axis adds a reverse-execution twin for every
    // forward case but only for laws whose fn body actually contains
    // an `(a, b)!` independent-product (otherwise the twin would be
    // a pure copy with no observable difference). checked_mul keeps
    // 32-bit-overflowing `given` domains from panicking on wrap.
    let per_value = effect_combos.len().saturating_add(1);
    let order_factor: usize = if fn_uses_independent_product { 2 } else { 1 };
    let projected = value_expanded
        .len()
        .checked_mul(per_value)
        .and_then(|n| n.checked_mul(order_factor));
    if projected.map(|n| n > max_cases).unwrap_or(true) {
        return Err(format!(
            "verify '{}' under --hostile expands to more than {} cases ({} declared/boundary cases × {} adversarial worlds × {} eval orders). Tighten the `given` domain, add a `when` precondition, or drop hostile mode for this law.",
            block.fn_name,
            max_cases,
            value_expanded.len(),
            per_value,
            order_factor,
        ));
    }

    // Hostile-injected cases inherit the law block's source line so
    // diagnostics point to the `verify ... law` declaration instead of
    // 0:0 — IDEs / playground / LSP can highlight the right span and the
    // user understands which law the boundary value broke. Declared cases
    // already had spans pointing at their own source positions, but the
    // post-parse expansion replaces the whole list so we synthesise spans
    // for every case here; the block-line fallback is conservative and
    // good enough until per-case spans for declared values get re-mapped
    // through the new pipeline (separate refactor).
    let block_span = SourceSpan {
        line: block.line,
        col: 1,
        end_line: block.line,
        end_col: 1,
    };

    let mut new_cases: Vec<(Spanned<Expr>, Spanned<Expr>)> = Vec::new();
    let mut new_origins: Vec<bool> = Vec::new();
    let mut new_givens: Vec<Vec<(String, Spanned<Expr>)>> = Vec::new();
    let mut new_spans: Vec<SourceSpan> = Vec::new();
    let mut new_profiles: Vec<Vec<(String, String)>> = Vec::new();
    let mut new_reverse: Vec<bool> = Vec::new();
    let mut new_guards: Vec<Spanned<Expr>> = Vec::new();
    let has_when = matches!(&block.kind, VerifyKind::Law(law) if law.when.is_some());

    // Order-axis: each forward case gets a reverse-execution twin
    // when the fn under test uses `(a, b)!` (CALL_PAR). The twin
    // shares LHS/RHS/given/profile — only `case_reverse_order[idx]`
    // is true. A pure law's branches are independent, so the twin
    // must agree with the forward run; mismatch surfaces as
    // `verify-hostile-order-mismatch`. We skip the twin for fns
    // without CALL_PAR because reverse_eval is a no-op there — pure
    // 2× cost for zero new signal.
    let orders: &[bool] = if fn_uses_independent_product {
        &[false, true]
    } else {
        &[false]
    };

    for (lhs, rhs, from_hostile, bindings, guard) in value_expanded {
        // Always keep the un-effected case (declared or value-hostile),
        // each in forward then reverse order.
        for &reverse in orders {
            new_cases.push((lhs.clone(), rhs.clone()));
            new_origins.push(from_hostile || reverse);
            new_givens.push(bindings.clone());
            new_spans.push(block_span.clone());
            new_profiles.push(Vec::new());
            new_reverse.push(reverse);
            if has_when && let Some(g) = &guard {
                new_guards.push(g.clone());
            }
        }

        // Then add one case per effect-profile cartesian combination,
        // each in forward then reverse order.
        for combo in &effect_combos {
            for &reverse in orders {
                new_cases.push((lhs.clone(), rhs.clone()));
                new_origins.push(true);
                new_givens.push(bindings.clone());
                new_spans.push(block_span.clone());
                new_profiles.push(combo.clone());
                new_reverse.push(reverse);
                if has_when && let Some(g) = &guard {
                    new_guards.push(g.clone());
                }
            }
        }
    }

    // Hostile regeneration changes the sample set; it has no declared-case
    // identity until that expansion explicitly preserves provenance.
    block.case_ids.clear();
    block.cases = new_cases;
    block.case_spans = new_spans;
    block.case_givens = new_givens;
    block.case_hostile_origins = new_origins;
    block.case_hostile_profiles = new_profiles;
    block.case_reverse_order = new_reverse;
    if let VerifyKind::Law(law_box) = &mut block.kind {
        law_box.sample_guards = new_guards;
    }
    Ok(())
}

/// Walk the fn's body and every transitively-reachable callee
/// looking for any `Expr::IndependentProduct`, which lowers to the
/// VM `CALL_PAR` opcode. Only laws whose call-graph closure contains
/// one of these have anything to gain from the order-axis hostile
/// twin — for every other shape, reverse-eval is a no-op
/// (sequential evaluation) and the twin would just double cost.
///
/// Transitive coverage matters: a wrapper that calls a helper which
/// itself contains `(a, b)!` is order-sensitive, but the root fn's
/// own body doesn't show that. Pre-fix this gate ran only against
/// `block.fn_name`'s body and silently skipped the reverse-eval
/// twin for those shapes, so hostile mode missed real order bugs in
/// transitively-called helpers.
fn fn_body_uses_independent_product(block: &VerifyBlock, items: &[TopLevel]) -> bool {
    let mut visited: std::collections::HashSet<String> = std::collections::HashSet::new();
    let mut stack: Vec<String> = vec![block.fn_name.clone()];
    while let Some(name) = stack.pop() {
        if !visited.insert(name.clone()) {
            continue;
        }
        let Some(fn_def) = items.iter().find_map(|i| match i {
            TopLevel::FnDef(fd) if fd.name == name => Some(fd),
            _ => None,
        }) else {
            continue;
        };
        if fn_body_contains_independent_product(&fn_def.body) {
            return true;
        }
        let mut callees = std::collections::HashSet::new();
        for stmt in fn_def.body.stmts() {
            match stmt {
                crate::ast::Stmt::Expr(e) | crate::ast::Stmt::Binding(_, _, e) => {
                    collect_fn_call_names(&e.node, &mut callees);
                }
            }
        }
        for callee in callees {
            if !visited.contains(&callee) {
                stack.push(callee);
            }
        }
    }
    false
}

fn collect_fn_call_names(expr: &Expr, out: &mut std::collections::HashSet<String>) {
    match expr {
        Expr::FnCall(callee, args) => {
            if let Some(name) = crate::codegen::common::expr_to_dotted_name(&callee.node) {
                // Skip namespace builtins (Console.print, List.reverse, etc.)
                // — they don't have user-side `(a, b)!` shapes that hostile
                // would reorder.
                if !name.contains('.') {
                    out.insert(name);
                }
            }
            collect_fn_call_names(&callee.node, out);
            for arg in args {
                collect_fn_call_names(&arg.node, out);
            }
        }
        Expr::TailCall(boxed) => {
            if !boxed.target.contains('.') {
                out.insert(boxed.target.clone());
            }
            for arg in &boxed.args {
                collect_fn_call_names(&arg.node, out);
            }
        }
        Expr::Attr(o, _) | Expr::Neg(o) | Expr::ErrorProp(o) => {
            collect_fn_call_names(&o.node, out);
        }
        Expr::BinOp(_, l, r) => {
            collect_fn_call_names(&l.node, out);
            collect_fn_call_names(&r.node, out);
        }
        Expr::Match { subject, arms } => {
            collect_fn_call_names(&subject.node, out);
            for arm in arms {
                collect_fn_call_names(&arm.body.node, out);
            }
        }
        Expr::Constructor(_, payload) => {
            if let Some(p) = payload.as_deref() {
                collect_fn_call_names(&p.node, out);
            }
        }
        Expr::List(items) | Expr::Tuple(items) | Expr::IndependentProduct(items, _) => {
            for item in items {
                collect_fn_call_names(&item.node, out);
            }
        }
        Expr::MapLiteral(entries) => {
            for (k, v) in entries {
                collect_fn_call_names(&k.node, out);
                collect_fn_call_names(&v.node, out);
            }
        }
        Expr::RecordCreate { fields, .. } => {
            for (_, v) in fields {
                collect_fn_call_names(&v.node, out);
            }
        }
        Expr::RecordUpdate { base, updates, .. } => {
            collect_fn_call_names(&base.node, out);
            for (_, v) in updates {
                collect_fn_call_names(&v.node, out);
            }
        }
        Expr::InterpolatedStr(parts) => {
            for part in parts {
                if let crate::ast::StrPart::Parsed(inner) = part {
                    collect_fn_call_names(&inner.node, out);
                }
            }
        }
        Expr::Literal(_) | Expr::Ident(_) | Expr::Resolved { .. } => {}
    }
}

fn fn_body_contains_independent_product(body: &crate::ast::FnBody) -> bool {
    let crate::ast::FnBody::Block(stmts) = body;
    stmts.iter().any(stmt_contains_independent_product)
}

fn stmt_contains_independent_product(stmt: &crate::ast::Stmt) -> bool {
    match stmt {
        crate::ast::Stmt::Expr(e) | crate::ast::Stmt::Binding(_, _, e) => {
            expr_contains_independent_product(&e.node)
        }
    }
}

fn expr_contains_independent_product(expr: &Expr) -> bool {
    match expr {
        Expr::IndependentProduct(_, _) => true,
        Expr::Literal(_) | Expr::Ident(_) | Expr::Resolved { .. } => false,
        Expr::Attr(obj, _) | Expr::Neg(obj) | Expr::ErrorProp(obj) => {
            expr_contains_independent_product(&obj.node)
        }
        Expr::BinOp(_, l, r) => {
            expr_contains_independent_product(&l.node) || expr_contains_independent_product(&r.node)
        }
        Expr::FnCall(callee, args) => {
            expr_contains_independent_product(&callee.node)
                || args
                    .iter()
                    .any(|a| expr_contains_independent_product(&a.node))
        }
        Expr::TailCall(boxed) => boxed
            .args
            .iter()
            .any(|a| expr_contains_independent_product(&a.node)),
        Expr::Match { subject, arms } => {
            expr_contains_independent_product(&subject.node)
                || arms
                    .iter()
                    .any(|arm| expr_contains_independent_product(&arm.body.node))
        }
        Expr::Constructor(_, payload) => payload
            .as_deref()
            .is_some_and(|p| expr_contains_independent_product(&p.node)),
        Expr::List(items) | Expr::Tuple(items) => items
            .iter()
            .any(|e| expr_contains_independent_product(&e.node)),
        Expr::MapLiteral(entries) => entries.iter().any(|(k, v)| {
            expr_contains_independent_product(&k.node) || expr_contains_independent_product(&v.node)
        }),
        Expr::RecordCreate { fields, .. } => fields
            .iter()
            .any(|(_, v)| expr_contains_independent_product(&v.node)),
        Expr::RecordUpdate { base, updates, .. } => {
            expr_contains_independent_product(&base.node)
                || updates
                    .iter()
                    .any(|(_, v)| expr_contains_independent_product(&v.node))
        }
        Expr::InterpolatedStr(parts) => parts.iter().any(|part| match part {
            crate::ast::StrPart::Parsed(inner) => expr_contains_independent_product(&inner.node),
            _ => false,
        }),
    }
}

/// For a verify block, find the function under test and return the
/// cartesian product of `(method, profile)` pairs across every classified
/// non-`Output` effect the fn declares. Each inner Vec is one adversarial
/// world.
///
/// **Effect-side hostile applies to `verify <fn> law <name>` blocks**
/// (with or without `trace`) — universal claims with runtime oracle
/// stubs. The user's `given <Effect> = [stub]` pins one specific world
/// inside what is otherwise a universal claim; hostile profiles ask
/// "does this law hold under every adversarial world, not just the one
/// stub you picked?".
///
/// Cases-form opts out — both plain `verify <fn>` and `verify <fn>
/// trace` (no `law`) are *fixtures*: the user wrote one specific
/// scenario with one chosen stub. Multiplying a fixture by the profile
/// cartesian would change "this scenario" into "every scenario", which
/// is not what the user wrote.
#[allow(dead_code)]
fn collect_effect_profile_combinations(
    block: &VerifyBlock,
    items: &[TopLevel],
) -> Vec<Vec<(String, String)>> {
    collect_effect_profile_combinations_with_registry(
        block,
        items,
        &crate::capability::CapabilityRegistry::default(),
    )
}

fn collect_effect_profile_combinations_with_registry(
    block: &VerifyBlock,
    items: &[TopLevel],
    capabilities: &crate::capability::CapabilityRegistry,
) -> Vec<Vec<(String, String)>> {
    let is_law = matches!(block.kind, VerifyKind::Law(_));
    if !is_law {
        return Vec::new();
    }
    let fn_def = items.iter().find_map(|i| match i {
        TopLevel::FnDef(fd) if fd.name == block.fn_name => Some(fd),
        _ => None,
    });
    let Some(fn_def) = fn_def else {
        return Vec::new();
    };

    let mut per_method: Vec<(String, Vec<String>)> = Vec::new();
    for eff in &fn_def.effects {
        let method = eff.node.as_str();
        let Some(c) = classify_with_registry(capabilities, method) else {
            continue;
        };
        if matches!(c.dimension, EffectDimension::Output) {
            continue;
        }
        let profiles: Vec<String> = if let Some(operation) = capabilities.operation(method) {
            operation
                .hostile
                .iter()
                .map(|profile| format!("{}.{}", operation.module, profile))
                .collect()
        } else {
            hostile_profiles_for(method)
                .into_iter()
                .map(|profile| profile.name.to_string())
                .collect()
        };
        if profiles.is_empty() {
            continue;
        }
        per_method.push((method.to_string(), profiles));
    }

    if per_method.is_empty() {
        return Vec::new();
    }

    let mut out: Vec<Vec<(String, String)>> = vec![Vec::new()];
    for (method, profiles) in &per_method {
        let mut next: Vec<Vec<(String, String)>> =
            Vec::with_capacity(out.len() * profiles.len().max(1));
        for partial in &out {
            for profile in profiles {
                let mut extended = partial.clone();
                extended.push((method.clone(), profile.clone()));
                next.push(extended);
            }
        }
        out = next;
    }
    out
}

/// For each `verify <fn> law <name>` block (with or without `trace`),
/// find the function under test and the classified non-Output effects
/// it declares, then parse + inject the corresponding hostile profile
/// bodies as `TopLevel::FnDef`. Effect-side hostile only applies to
/// law form — see `collect_effect_profile_combinations` for the
/// rationale. Runs before type-check so synthetic stubs go through the
/// regular checker and compile to ordinary user-space fns the runner
/// can install as oracle stubs.
pub(crate) fn inject_hostile_effect_stubs_for_blocks(
    items: &mut Vec<TopLevel>,
    blocks: &[VerifyBlock],
) {
    let existing: std::collections::HashSet<String> = items
        .iter()
        .filter_map(|i| match i {
            TopLevel::FnDef(fd) => Some(fd.name.clone()),
            _ => None,
        })
        .collect();

    // Owned method names, deduplicated in declaration order. Owning the
    // strings (instead of borrowing from `fn_def.effects`) is what lets
    // the injection loop below take the mutable borrow of `items` — and
    // it keys `hostile_profiles_for` on the classified method name
    // verbatim, so a newly classified effect can never be silently
    // dropped by a stale name mapping (the previous hand-maintained
    // `&'static str` table mapped unknown methods to `""`, which made
    // the Tcp byte methods' profiles vanish from this path).
    let mut to_inject: Vec<String> = Vec::new();
    let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();

    for block in blocks {
        if !matches!(block.kind, VerifyKind::Law(_)) {
            continue;
        }
        let Some(fn_def) = items.iter().find_map(|i| match i {
            TopLevel::FnDef(fd) if fd.name == block.fn_name => Some(fd),
            _ => None,
        }) else {
            continue;
        };
        for eff in &fn_def.effects {
            let method = eff.node.as_str();
            let Some(c) = classify(method) else { continue };
            if matches!(c.dimension, EffectDimension::Output) {
                continue;
            }
            if !seen.insert(method.to_string()) {
                continue;
            }
            to_inject.push(method.to_string());
        }
    }

    // Standard hostile bodies are declared inside their capability module,
    // where that module's own dependencies are visible. Injection lifts the
    // bodies into an internal copy of the entry module, so carry those source
    // dependencies with them. This does not make ordinary user imports
    // implicit; only compiler-synthesised profile functions see the expanded
    // working module.
    let profile_dependencies = to_inject
        .iter()
        .flat_map(|method| crate::stdlib::standard_capability_profile_dependencies(method))
        .collect::<std::collections::BTreeSet<_>>();
    if let Some(module) = items.iter_mut().find_map(|item| match item {
        TopLevel::Module(module) => Some(module),
        _ => None,
    }) {
        for dependency in profile_dependencies {
            if !module
                .depends
                .iter()
                .any(|existing| existing == &dependency)
            {
                module.depends.push(dependency);
            }
        }
    }

    let mut new_items: Vec<TopLevel> = Vec::new();
    for method in &to_inject {
        for profile in hostile_profiles_for(method) {
            if existing.contains(&profile.stub_fn_name) {
                continue;
            }
            match parse_stub_body(&profile.stub_body) {
                Ok(stub_items) => new_items.extend(stub_items),
                Err(e) => {
                    eprintln!(
                        "warning: hostile profile {} failed to parse: {}",
                        profile.stub_fn_name, e
                    );
                }
            }
        }
    }
    items.extend(new_items);
}

fn parse_stub_body(source: &str) -> Result<Vec<TopLevel>, String> {
    let mut lexer = crate::lexer::Lexer::new(source);
    let tokens = lexer.tokenize().map_err(|e| e.to_string())?;
    let mut parser = crate::parser::Parser::new_compiler_generated(tokens);
    parser.parse().map_err(|e| e.to_string())
}

/// Render a per-case hostile-effect-profile assignment into a short human
/// label. `[("Time.now", "frozen"), ("Random.int", "min")]` →
/// `Some("Time.now/frozen + Random.int/min")`. `None` for empty / missing.
fn render_hostile_profile_label(combo: Option<&[(String, String)]>) -> Option<String> {
    let combo = combo?;
    if combo.is_empty() {
        return None;
    }
    Some(
        combo
            .iter()
            .map(|(method, profile)| {
                let label = crate::stdlib::standard_hostile_profile_label(method, profile)
                    .unwrap_or(profile.as_str());
                format!("{method}/{label}")
            })
            .collect::<Vec<_>>()
            .join(" + "),
    )
}

/// Run the complete verify pipeline for a set of items: typecheck,
/// synthesize per-case helpers, compile + run in VM with Oracle stub
/// installation and trace collection wired through.
///
/// `config` is an optional pre-loaded aver.toml (CLI loads it; audit /
/// LSP can pass `None` or load their own). `base_dir` is the module
/// root for cross-module resolution. `source_file` labels the VM's
/// compilation unit for diagnostics.
pub fn run_verify_for_items_vm(
    items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_mode(
        items,
        config,
        base_dir,
        source_file,
        ExpansionMode::Declared,
    )
}

/// Same as [`run_verify_for_items_vm`] but lets the caller request hostile
/// boundary-value expansion of `verify ... law` cases. Under
/// `ExpansionMode::Hostile`, each typed `given` clause is augmented with
/// the per-type boundary set (`Int` min/max/0/±1, `Str` empty/long/edge,
/// ...) and the `when` precondition is preserved across the expansion.
/// Cases injected by the hostile pass carry `from_hostile = true` in
/// `VerifyBlock::case_hostile_origins` so the renderer can label them as
/// "outside declared given" when they fail.
pub fn run_verify_for_items_vm_with_mode(
    items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    mode: ExpansionMode,
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_mode_and_bindings(items, config, base_dir, source_file, mode, &[])
}

/// VM verify with explicit process-level provider bindings. Source-local
/// `given` stubs remain per-case overrides because dispatch checks the oracle
/// map before consulting this registry.
pub fn run_verify_for_items_vm_with_mode_and_bindings(
    items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_impl(
        items,
        config,
        base_dir,
        source_file,
        mode,
        provider_bindings,
        false,
        None,
    )
}

/// VM verify of one module of a program, lowered against the answer
/// modules of the whole program rather than of the module's own cone: a
/// library whose yielding helpers ask a capability another module answers
/// is checked as the program sees it.
#[cfg(feature = "runtime")]
#[allow(clippy::too_many_arguments)]
pub fn run_verify_for_items_vm_with_marks(
    items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
    parallel_cases: bool,
    marked: &crate::config::MarkedCapabilities,
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_impl(
        items,
        config,
        base_dir,
        source_file,
        mode,
        provider_bindings,
        parallel_cases,
        Some(marked),
    )
}

/// Parallel VM verify used by the CLI's bounded Rayon pool.
///
/// File jobs and case jobs run in the same pool, so nested case expansion
/// cannot create more threads than `aver verify -j` allowed. Hostile runs
/// retain their sequential base/profile dependency; declared cases are
/// independent and may use separate VM execution states.
#[cfg(feature = "runtime")]
pub fn run_verify_for_items_vm_parallel_with_mode_and_bindings(
    items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_impl(
        items,
        config,
        base_dir,
        source_file,
        mode,
        provider_bindings,
        true,
        None,
    )
}

/// Immutable setup shared by all declared verify cases of one module.
///
/// Directory verification constructs this once, leaves-first, before the
/// Rayon phase. Dependency bodies have therefore already passed their own
/// checks; this module's preparation rebuilds their visible surfaces but does
/// not recursively type-check them again.
pub struct PreparedVmVerify {
    machine: Option<vm::VM>,
    capabilities: crate::capability::CapabilityRegistry,
    plans: Vec<VmVerifyPlan>,
}

/// Prepare one module after every project dependency in `loaded` has already
/// passed preparation. Embedded standard modules are release-validated and
/// participate as signatures/capabilities without a per-command body rerun.
#[cfg(feature = "runtime")]
pub fn prepare_verify_for_items_vm_with_checked_loaded(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    source_file: &str,
    marked: &crate::config::MarkedCapabilities,
) -> Result<PreparedVmVerify, String> {
    prepare_verify_for_items_vm_with_loaded(items, loaded, source_file, marked, false)
}

/// The same, with only the module's `law` blocks made runnable. The whole
/// module is still checked, cases-form blocks included, so a module refused
/// here is exactly a module the full preparation refuses; only the cases of
/// its cases-form blocks are neither compiled nor run. `aver proof` without
/// `--examples` exports no cases-form block, so it has no use for their
/// results.
#[cfg(feature = "runtime")]
pub fn prepare_law_verify_for_items_vm_with_checked_loaded(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    source_file: &str,
    marked: &crate::config::MarkedCapabilities,
) -> Result<PreparedVmVerify, String> {
    prepare_verify_for_items_vm_with_loaded(items, loaded, source_file, marked, true)
}

#[cfg(feature = "runtime")]
fn prepare_verify_for_items_vm_with_loaded(
    mut items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    source_file: &str,
    marked: &crate::config::MarkedCapabilities,
    laws_only: bool,
) -> Result<PreparedVmVerify, String> {
    let mode = crate::ir::TypecheckMode::WithCheckedLoaded(&loaded);
    let user_program_len = items.len();
    let typecheck = crate::ir::pipeline::front_gate(&mut items, &mode, user_program_len, marked);
    if !typecheck.errors.is_empty() {
        return Err(format_type_errors(&typecheck.errors));
    }

    prepare_prechecked_items_vm(
        items,
        loaded,
        source_file,
        typecheck.capabilities,
        laws_only,
    )
}

/// Build the immutable verify VM from TCO-transformed items whose typecheck
/// gate has already passed.
///
/// `aver audit` uses this after its static collectors have consumed the same
/// typecheck result. The ordinary verify front door remains wrapped by
/// [`prepare_verify_for_items_vm_with_checked_loaded`], so callers cannot
/// accidentally skip checking unless they explicitly hold the checked state.
#[cfg(feature = "runtime")]
pub fn prepare_verify_for_prechecked_items_vm_with_loaded(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    source_file: &str,
    capabilities: crate::capability::CapabilityRegistry,
) -> Result<PreparedVmVerify, String> {
    prepare_prechecked_items_vm(items, loaded, source_file, capabilities, false)
}

#[cfg(feature = "runtime")]
fn prepare_prechecked_items_vm(
    mut items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    source_file: &str,
    capabilities: crate::capability::CapabilityRegistry,
    laws_only: bool,
) -> Result<PreparedVmVerify, String> {
    let mut verify_blocks = merge_verify_blocks(&items);
    if laws_only {
        verify_blocks.retain(|block| matches!(block.kind, VerifyKind::Law(_)));
    }
    let dep_modules = loaded
        .iter()
        .map(crate::codegen::ModuleInfo::from_loaded)
        .collect::<Vec<_>>();
    let plans = build_verify_vm_plans(&mut items, &verify_blocks, &dep_modules);
    if plans.is_empty() {
        return Ok(PreparedVmVerify {
            machine: None,
            capabilities,
            plans,
        });
    }

    // Finish the module-owned work while preparation is independently
    // schedulable. The resulting VM is an immutable base for case forks, and
    // retaining it lets us drop the otherwise quadratic collection of cloned
    // dependency ASTs before case execution starts.
    let lowered = lower_verify_items(&mut items, &dep_modules, &capabilities);
    let mut arena = Arena::new();
    vm::register_service_types(&mut arena);
    let (code, globals) = vm::compile_program_with_loaded_modules(
        &lowered.resolved_items,
        &lowered.symbol_table,
        &mut arena,
        loaded,
        source_file,
        lowered.analysis.as_ref(),
    )
    .map_err(|error| format!("VM compile error: {error}"))?;
    Ok(PreparedVmVerify {
        machine: Some(vm::VM::new(code, globals, arena)),
        capabilities,
        plans,
    })
}

/// Compile and execute a module whose graph and type information were prepared
/// once by [`prepare_verify_for_items_vm_with_checked_loaded`].
#[cfg(feature = "runtime")]
pub fn run_prepared_verify_vm_with_bindings(
    prepared: PreparedVmVerify,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    provider_bindings: &[crate::provider::ProviderBinding],
    parallel_cases: bool,
) -> Result<Vec<VerifyResult>, String> {
    let PreparedVmVerify {
        machine,
        capabilities,
        plans,
    } = prepared;
    if plans.is_empty() {
        return Ok(Vec::new());
    }
    let mut machine = machine.expect("non-empty prepared plans own a VM");
    prepare_verify_machine(&mut machine, &capabilities, provider_bindings)?;
    let budgets = budgets_for_plans(&plans, config.as_ref(), source_file, base_dir);
    let raised_by = budgets
        .iter()
        .map(|budget| budget.raised_by_fn(config.as_ref()))
        .collect::<Vec<_>>();
    if let Some(config) = config {
        machine.set_runtime_policy(config);
    }

    let case_count = plans.iter().map(|plan| plan.cases.len()).sum::<usize>();
    if parallel_cases && case_count > 1 {
        return Ok(run_verify_vm_plans_parallel(
            &plans,
            &machine,
            &capabilities,
            &budgets,
            &raised_by,
        ));
    }
    Ok(plans
        .iter()
        .zip(&budgets)
        .zip(&raised_by)
        .map(|((plan, budget), raised)| {
            run_verify_vm(plan, &mut machine, &capabilities, budget, raised.as_deref())
        })
        .collect())
}

#[allow(clippy::too_many_arguments)]
fn run_verify_for_items_vm_impl(
    mut items: Vec<TopLevel>,
    config: Option<ProjectConfig>,
    base_dir: Option<&str>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
    parallel_cases: bool,
    program_marks: Option<&crate::config::MarkedCapabilities>,
) -> Result<Vec<VerifyResult>, String> {
    // Everything appended below this line is compiler-fabricated, so
    // this is where the program the user wrote ends — the scope the
    // shadowing ban in `pipeline::front` is entitled to read.
    let user_program_len = items.len();

    if mode == ExpansionMode::Hostile {
        // Inject hostile effect-profile stubs as `TopLevel::FnDef` before
        // type-check so they're visible to the verify pipeline as ordinary
        // user-defined functions. We can't compute case-level
        // `case_hostile_profiles` until after type-check (because the
        // value-side hostile expansion must run on a checked AST), so we
        // pre-scan: find every classified non-Output effect each verify
        // block's fn declares but the user did not pin via `given`, and
        // inject the corresponding hostile profile bodies. The cases are
        // wired up to those stubs in `apply_hostile_expansion` after
        // type-check.
        let preview_blocks = merge_verify_blocks(&items);
        inject_hostile_effect_stubs_for_blocks(&mut items, &preview_blocks);
    }

    // Load dep modules so `SymbolTable::build` below sees cross-module
    // fns. Without this the resolver classifies `Module.fn(...)`
    // callsites as `Passthrough`, the VM compiler later errors with
    // "missing VM symbol for exposed function", and any multi-module
    // verify fails — exactly the bug #213 surfaced on the 0.22 release.
    // Mirrors what `aver run` / `aver compile` / `bench/runner` /
    // `wasm_gc_verify` all do.
    let prepared_deps = if let Some(root) = base_dir {
        Some(crate::source::load_compile_deps(&items, root)?)
    } else {
        None
    };

    // `pipeline::front`, not the bare `pipeline::typecheck`: verify
    // cannot use `pipeline::run` (it has to merge verify blocks, expand
    // hostile cases and build its VM plans BETWEEN typecheck and
    // resolve, and the orchestrator has no seam there), but the front
    // door it owes its users is the same one every other door passes
    // through — TCO, the `yield` lowering, type errors AND the shadowing
    // ban (#954). Without this the #951 program, whose three executors
    // disagreed about a call through a binder spelling a module fn's
    // name, was still EXECUTED by `aver verify` while `run` and
    // `compile` refused it.
    let typecheck_mode = match prepared_deps.as_ref() {
        Some(prepared) => crate::ir::TypecheckMode::WithCheckedLoaded(&prepared.loaded),
        None => crate::ir::TypecheckMode::Full { base_dir },
    };
    let marked = program_marks
        .cloned()
        .unwrap_or_else(|| crate::config::MarkedCapabilities::for_project_dir(base_dir));
    let tc_result =
        crate::ir::pipeline::front_gate(&mut items, &typecheck_mode, user_program_len, &marked);
    if !tc_result.errors.is_empty() {
        return Err(format_type_errors(&tc_result.errors));
    }
    let dep_modules = prepared_deps
        .map(|prepared| prepared.modules)
        .unwrap_or_default();

    let mut verify_blocks = merge_verify_blocks(&items);
    if verify_blocks.is_empty() {
        return Ok(vec![]);
    }

    if mode == ExpansionMode::Hostile {
        // The ceiling bounds the `--hostile` cartesian exactly as it bounds
        // the parser's declared expansion — one ceiling, two expanders — and
        // it is resolved per block for the same reason the parser resolves
        // it per block: `[[verify.costly]]` names one function.
        let key = costly_glob_key(source_file, base_dir);
        for block in &mut verify_blocks {
            let max_cases = max_cases_for(config.as_ref(), block.source_name(), &key);
            apply_hostile_expansion_with_registry(
                block,
                &items,
                &tc_result.capabilities,
                max_cases,
            )?;
        }
    }

    let plans = build_verify_vm_plans(&mut items, &verify_blocks, &dep_modules);
    let lowered = lower_verify_items(&mut items, &dep_modules, &tc_result.capabilities);

    let mut arena = Arena::new();
    vm::register_service_types(&mut arena);
    let (code, globals) = vm::compile_program_with_modules(
        &lowered.resolved_items,
        &lowered.symbol_table,
        &mut arena,
        base_dir,
        source_file,
        lowered.analysis.as_ref(),
    )
    .map_err(|e| format!("VM compile error: {}", e))?;
    let mut machine = vm::VM::new(code, globals, arena);
    prepare_verify_machine(&mut machine, &tc_result.capabilities, provider_bindings)?;
    // One budget per block, resolved before the config is handed to the VM's
    // runtime policy. `run_verify_vm` installs it per block, so two fns in
    // one file can be expensive on different terms.
    let budgets = budgets_for_plans(&plans, config.as_ref(), source_file, base_dir);
    let raised_by: Vec<Option<String>> = budgets
        .iter()
        .map(|budget| budget.raised_by_fn(config.as_ref()))
        .collect();
    if let Some(cfg) = config {
        machine.set_runtime_policy(cfg);
    }

    let case_count: usize = plans.iter().map(|plan| plan.cases.len()).sum();
    if parallel_cases && mode == ExpansionMode::Declared && case_count > 1 {
        return Ok(run_verify_vm_plans_parallel(
            &plans,
            &machine,
            &tc_result.capabilities,
            &budgets,
            &raised_by,
        ));
    }

    let mut results = Vec::with_capacity(plans.len());
    for ((plan, budget), raised) in plans.iter().zip(&budgets).zip(&raised_by) {
        results.push(run_verify_vm(
            plan,
            &mut machine,
            &tc_result.capabilities,
            budget,
            raised.as_deref(),
        ));
    }
    Ok(results)
}

/// The step budget one verify block's cases run under, and where it came
/// from.
///
/// One number decides both lanes: the VM installs `limit` as its per-call
/// opcode cap, and the wasm-gc lane multiplies the same number by
/// [`crate::diagnostics::wasm_gc_verify::WASM_FUEL_PER_VM_STEP`] to get its
/// per-case fuel. A case is runnable on both lanes or on neither.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CaseBudget {
    /// The budget in force.
    pub limit: u64,
    /// The project default, so a report can say which cases needed more than
    /// it — the ones a raised budget actually bought.
    pub default_limit: u64,
    /// Index of the `[[verify.costly]]` entry that raised `limit`, if any.
    pub raised_by: Option<usize>,
    /// `[verify] turn-budget`: VM steps one turn may run between two
    /// `Tcp.poll` waits before the case earns a warning. `None` = off.
    pub turn_budget: Option<u64>,
}

impl CaseBudget {
    /// The budget with no project configuration at all — what the fuzz
    /// targets and every embedder that passes `config: None` get.
    pub fn compiled_default() -> Self {
        CaseBudget {
            limit: crate::config::DEFAULT_VERIFY_STEP_LIMIT,
            default_limit: crate::config::DEFAULT_VERIFY_STEP_LIMIT,
            raised_by: None,
            turn_budget: None,
        }
    }

    /// The budget for one function's verify block in one file.
    pub fn resolve(config: Option<&ProjectConfig>, fn_name: &str, file_key: &str) -> Self {
        let Some(config) = config else {
            return Self::compiled_default();
        };
        let (limit, raised_by) = config.verify_budget_for(fn_name, file_key);
        CaseBudget {
            limit,
            default_limit: config.verify_step_limit(),
            raised_by,
            turn_budget: config.verify_turn_budget(),
        }
    }

    /// Name of the `[[verify.costly]]` entry that raised this budget.
    pub fn raised_by_fn(&self, config: Option<&ProjectConfig>) -> Option<String> {
        let idx = self.raised_by?;
        Some(config?.verify.costly.get(idx)?.fn_name.clone())
    }
}

/// The ceiling on one function's verify-case expansion in one file — the
/// project's, or the compiled-in default for an embedder that passes no
/// config at all.
pub fn max_cases_for(config: Option<&ProjectConfig>, fn_name: &str, file_key: &str) -> usize {
    match config {
        Some(config) => config.verify_max_cases_for(fn_name, file_key),
        None => crate::config::DEFAULT_VERIFY_MAX_CASES,
    }
}

/// The path `[[verify.costly]].files` globs are matched against: the source
/// file relative to the module root when it lives under it, else the path as
/// given. Same anchored form `[[check.suppress]].files` matches against, so
/// one project writes one kind of glob.
///
/// The key names the file the way the project wrote it. The base is stripped
/// off the file as text first; a relative file that does not start with the
/// base is kept as written, which is what a glob like `main.av` was matched
/// against all along. Only an absolute file that does not start with the
/// base as text is resolved on the filesystem — `aver verify "$PWD/main.av"
/// --module-root .` — and even then only its DIRECTORY is resolved, never the
/// file name: a symlinked source keeps the name its glob names, while `..`,
/// a symlinked directory or `/tmp` versus `/private/tmp` no longer split one
/// file into two keys. Text alone kept the whole absolute path there,
/// `files = ["main.av"]` matched nothing, and the budget the project had
/// granted in writing silently did not apply. A path the filesystem cannot
/// answer for (a source that is not on disk) is compared as text and nothing
/// else.
pub fn costly_glob_key(source_file: &str, base_dir: Option<&str>) -> String {
    let path = std::path::Path::new(source_file);
    if let Some(base) = base_dir {
        if let Ok(rel) = path.strip_prefix(base) {
            return rel.to_string_lossy().replace('\\', "/");
        }
        if path.is_absolute()
            && let (Some(parent), Some(name)) = (path.parent(), path.file_name())
            && let Ok(dir) = std::fs::canonicalize(parent)
            && let Ok(root) = std::fs::canonicalize(base)
            && let Ok(rel) = dir.join(name).strip_prefix(&root)
        {
            return rel.to_string_lossy().replace('\\', "/");
        }
    }
    source_file.replace('\\', "/")
}

/// Resolve one budget per verify block, in `plans` order.
fn budgets_for_plans(
    plans: &[VmVerifyPlan],
    config: Option<&ProjectConfig>,
    source_file: &str,
    base_dir: Option<&str>,
) -> Vec<CaseBudget> {
    let key = costly_glob_key(source_file, base_dir);
    plans
        .iter()
        .map(|plan| CaseBudget::resolve(config, plan.block.source_name(), &key))
        .collect()
}

/// Why a verify helper call produced no value.
enum VerifyCallFailure {
    /// The VM stopped the call at its step budget. Distinct from every other
    /// error because it is the one that means "we did not answer" rather
    /// than "the answer is wrong".
    StepLimit { limit: u64 },
    /// Anything else, already rendered for the user.
    Error(String),
}

impl VerifyCallFailure {
    fn message(&self) -> String {
        match self {
            VerifyCallFailure::StepLimit { limit } => {
                format!("VM step limit exceeded ({} steps)", limit)
            }
            VerifyCallFailure::Error(message) => message.clone(),
        }
    }
}

impl From<crate::vm::VmError> for VerifyCallFailure {
    fn from(error: crate::vm::VmError) -> Self {
        match error {
            crate::vm::VmError::StepLimit { limit, .. } => VerifyCallFailure::StepLimit { limit },
            other => VerifyCallFailure::Error(other.to_string()),
        }
    }
}

/// The sentence a declined case carries. Names the budget and, when the
/// project raised it, the entry that did — so the reader knows whether the
/// answer is "raise it" or "it was already raised and is still not enough".
pub fn decline_reason(budget: &CaseBudget, raised_by_fn: Option<&str>) -> String {
    match raised_by_fn {
        Some(name) => format!(
            "the verify case exceeded its step budget of {} steps, raised by aver.toml [[verify.costly]] fn = \"{}\", so there is no observed value to pin",
            budget.limit, name
        ),
        None => format!(
            "the verify case exceeded its step budget of {} steps, so there is no observed value to pin; raise it for this fn with an aver.toml [[verify.costly]] entry",
            budget.limit
        ),
    }
}

fn prepare_verify_machine(
    machine: &mut vm::VM,
    capabilities: &crate::capability::CapabilityRegistry,
    provider_bindings: &[crate::provider::ProviderBinding],
) -> Result<(), String> {
    // A cached host is composed once for a project-wide verify target, while
    // each file is checked and executed as its own program. Keep the strict
    // manifest validation in the host planner, but install only the subset
    // whose contracts exist in this file. Otherwise an unrelated configured
    // capability turns a valid independent module into an "unknown
    // capability" setup failure.
    let applicable_bindings = provider_bindings
        .iter()
        .filter(|binding| capabilities.contract(binding.capability()).is_some())
        .cloned();
    let providers = crate::provider::ProviderRegistry::for_program_with_bindings(
        capabilities.clone(),
        applicable_bindings,
    )?;
    machine.set_provider_registry(std::sync::Arc::new(providers));
    machine.defer_missing_capability_providers_to_dispatch(true);
    // Module-level bindings (`base = 40` outside any fn) live in VM globals
    // that only the `__top_level__` chunk fills. `aver run` runs it before
    // `main`; verify must run it before the first case too, or a fn reading
    // such a binding sees an empty slot and every case and law about it is
    // judged against a wrong value. The bindings are checked with no effects
    // allowed, so running them once here is the same as `run` does, and the
    // parallel case forks copy the filled globals.
    machine
        .run_top_level()
        .map_err(|error| format!("module-level binding failed: {error}"))?;
    Ok(())
}

/// Variant for audit / LSP: accept pre-loaded dependency modules
/// (virtual filesystems) instead of resolving from disk.
pub fn run_verify_for_items_vm_with_loaded(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    config: Option<ProjectConfig>,
    source_file: &str,
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_loaded_and_mode(
        items,
        loaded,
        config,
        source_file,
        ExpansionMode::Declared,
    )
}

pub fn run_verify_for_items_vm_with_loaded_and_mode(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    config: Option<ProjectConfig>,
    source_file: &str,
    mode: ExpansionMode,
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_loaded_and_mode_and_bindings(
        items,
        loaded,
        config,
        source_file,
        mode,
        &[],
    )
}

pub fn run_verify_for_items_vm_with_loaded_and_mode_and_bindings(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    config: Option<ProjectConfig>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_loaded_impl(
        items,
        loaded,
        config,
        source_file,
        mode,
        provider_bindings,
        false,
    )
}

/// Verify against dependency surfaces whose bodies already passed their own
/// leaves-first typecheck. Hostile mode still checks the current module after
/// injecting its adversarial stubs; it only avoids walking every dependency
/// body again.
pub fn run_verify_for_items_vm_with_checked_loaded_and_mode_and_bindings(
    items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    config: Option<ProjectConfig>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
) -> Result<Vec<VerifyResult>, String> {
    run_verify_for_items_vm_with_loaded_impl(
        items,
        loaded,
        config,
        source_file,
        mode,
        provider_bindings,
        true,
    )
}

#[allow(clippy::too_many_arguments)]
fn run_verify_for_items_vm_with_loaded_impl(
    mut items: Vec<TopLevel>,
    loaded: Vec<crate::source::LoadedModule>,
    config: Option<ProjectConfig>,
    source_file: &str,
    mode: ExpansionMode,
    provider_bindings: &[crate::provider::ProviderBinding],
    dependencies_checked: bool,
) -> Result<Vec<VerifyResult>, String> {
    // End of the program the user wrote — see the disk-loader path.
    let user_program_len = items.len();

    if mode == ExpansionMode::Hostile {
        let preview_blocks = merge_verify_blocks(&items);
        inject_hostile_effect_stubs_for_blocks(&mut items, &preview_blocks);
    }

    // Same gate as the disk-loader path above, so the playground and
    // the LSP refuse a shadowing program exactly as the CLI does.
    let typecheck_mode = if dependencies_checked {
        crate::ir::TypecheckMode::WithCheckedLoaded(&loaded)
    } else {
        crate::ir::TypecheckMode::WithLoaded(&loaded)
    };
    let marked = crate::config::MarkedCapabilities::from_config(config.as_ref());
    let tc_result =
        crate::ir::pipeline::front_gate(&mut items, &typecheck_mode, user_program_len, &marked);
    if !tc_result.errors.is_empty() {
        return Err(format_type_errors(&tc_result.errors));
    }

    let mut verify_blocks = merge_verify_blocks(&items);
    if verify_blocks.is_empty() {
        return Ok(vec![]);
    }

    if mode == ExpansionMode::Hostile {
        // See the disk-loader path: one ceiling for both expanders, resolved
        // per block.
        let key = costly_glob_key(source_file, None);
        for block in &mut verify_blocks {
            let max_cases = max_cases_for(config.as_ref(), block.source_name(), &key);
            apply_hostile_expansion_with_registry(
                block,
                &items,
                &tc_result.capabilities,
                max_cases,
            )?;
        }
    }

    let dep_modules = crate::source::loaded_to_module_info(&loaded);
    let plans = build_verify_vm_plans(&mut items, &verify_blocks, &dep_modules);

    let mut arena = Arena::new();
    vm::register_service_types(&mut arena);
    // Mirror of the disk-loader path's dep_modules wiring (#213 fix):
    // turn the pre-loaded virtual-fs modules into `ModuleInfo` records
    // so `SymbolTable::build` sees every cross-module fn. Without this
    // the playground's multi-file programs would hit the same
    // "missing VM symbol for exposed function" path that the disk path
    // hit before the fix.
    let lowered = lower_verify_items(&mut items, &dep_modules, &tc_result.capabilities);
    let (code, globals) = vm::compile_program_with_loaded_modules(
        &lowered.resolved_items,
        &lowered.symbol_table,
        &mut arena,
        loaded,
        source_file,
        lowered.analysis.as_ref(),
    )
    .map_err(|e| format!("VM compile error: {}", e))?;
    let mut machine = vm::VM::new(code, globals, arena);
    prepare_verify_machine(&mut machine, &tc_result.capabilities, provider_bindings)?;
    // One budget per block, resolved before the config is handed to the VM's
    // runtime policy. `run_verify_vm` installs it per block, so two fns in
    // one file can be expensive on different terms.
    let budgets = budgets_for_plans(&plans, config.as_ref(), source_file, None);
    let raised_by: Vec<Option<String>> = budgets
        .iter()
        .map(|budget| budget.raised_by_fn(config.as_ref()))
        .collect();
    if let Some(cfg) = config {
        machine.set_runtime_policy(cfg);
    }

    let mut results = Vec::new();
    for ((plan, budget), raised) in plans.iter().zip(&budgets).zip(&raised_by) {
        results.push(run_verify_vm(
            plan,
            &mut machine,
            &tc_result.capabilities,
            budget,
            raised.as_deref(),
        ));
    }
    Ok(results)
}

pub(crate) fn format_type_errors(errors: &[crate::types::checker::TypeError]) -> String {
    let mut out = Vec::new();
    for te in errors {
        out.push(format!("error[{}:{}]: {}", te.line, te.col, te.message));
    }
    out.join("\n")
}

// ─── Plan synthesis ───────────────────────────────────────────────────────────

#[derive(Clone)]
struct VmVerifyCaseFns {
    left: String,
    right: String,
    guard: Option<String>,
    arguments: Option<LawCaseArguments>,
}

#[derive(Clone)]
struct VmVerifyPlan {
    block: VerifyBlock,
    cases: Vec<VmVerifyCaseFns>,
}

enum VmVerifyEval {
    Value(Value),
    ErrProp(Value),
}

/// Per-case guard regeneration for hostile-profile cases.
///
/// Returns `Some(rewritten_guard)` when the case is in a `law` block,
/// has a `when` clause, AND has at least one effect-given name that
/// the per-case profile assignment overrides. Returns `None` otherwise
/// (caller falls back to parser's pre-substituted `sample_guards`).
///
/// The rewrite swaps each effect-given binding's name (e.g. `clock`)
/// from the user's stub fn name (`realStub` after the parser's
/// substitution pass) to the synthetic hostile profile fn name
/// (`__hostile_Time_unixMs_frozen_zero`). After the rewrite, the
/// guard helper invokes the profile stub directly — install /
/// uninstall machinery is bypassed for guard purposes, but the case
/// body itself still sees the profile via the standard
/// `install_oracle_stubs` path.
pub(crate) fn guard_for_case(block: &VerifyBlock, case_idx: usize) -> Option<Spanned<Expr>> {
    use crate::ast_rewrite::rewrite_idents_scoped;
    use std::collections::HashMap;

    let VerifyKind::Law(law) = &block.kind else {
        return None;
    };
    let when = law.when.as_ref()?;
    let combo = block.case_hostile_profiles.get(case_idx)?;
    if combo.is_empty() {
        return None;
    }
    let case_bindings = block.case_givens.get(case_idx)?;

    let mut bindings: HashMap<String, Spanned<Expr>> = HashMap::new();
    // Start from the case's actual given bindings — value-given names
    // already resolve here, and effect-given names point at the user's
    // stub fn name (via the parser's per-case substitution).
    for (name, value) in case_bindings {
        bindings.insert(name.clone(), value.clone());
    }
    // Override every effect-given that has a profile assigned for this
    // case. The hostile profile fn (`__hostile_<method>_<profile>`) was
    // injected as a TopLevel::FnDef in `inject_hostile_effect_stubs_for_blocks`,
    // so by name it resolves to a real fn at VM compile time.
    for given in &law.givens {
        if let Some((_, profile)) = combo.iter().find(|(m, _)| m == &given.type_name) {
            let stub_fn_name = hostile_stub_name(&given.type_name, profile);
            bindings.insert(given.name.clone(), Spanned::bare(Expr::Ident(stub_fn_name)));
        }
    }
    Some(rewrite_idents_scoped(when, |name| {
        bindings.get(name).cloned()
    }))
}

pub(crate) fn make_verify_helper(
    name: String,
    line: usize,
    expr: Spanned<Expr>,
    wrap_result: bool,
) -> TopLevel {
    let body_expr = if wrap_result {
        Spanned::new(
            Expr::Constructor("Result.Ok".to_string(), Some(crate::ast::Shared::new(expr))),
            line,
        )
    } else {
        expr
    };

    TopLevel::FnDef(FnDef {
        name,
        line,
        params: vec![],
        return_type: "Unit".to_string(),
        effects: vec![],
        desc: None,
        body: Rc::new(FnBody::from_expr(body_expr)),
        resolution: None,
    })
}

fn build_verify_vm_plans(
    items: &mut Vec<TopLevel>,
    verify_blocks: &[VerifyBlock],
    dep_modules: &[crate::codegen::ModuleInfo],
) -> Vec<VmVerifyPlan> {
    let symbols = crate::ir::SymbolTable::build(items, dep_modules);
    let ctx = crate::ir::hir::resolve::ResolveCtx::new(&symbols);
    let mut plans = Vec::with_capacity(verify_blocks.len());
    let mut helpers = VerifyHelpers::default();
    let mut data_helpers = VerifyHelpers::default();

    for (block_idx, block) in verify_blocks.iter().enumerate() {
        let mut case_plans = Vec::with_capacity(block.cases.len());
        let mut law_helpers = LawHelpers::new(block, block_idx);
        let sample_guards = match &block.kind {
            VerifyKind::Law(law) => Some(&law.sample_guards),
            VerifyKind::Cases => None,
        };

        for (case_idx, (left_expr, right_expr)) in block.cases.iter().cloned().enumerate() {
            if let Some(case) = law_helpers
                .as_mut()
                .and_then(|law| law.case(items, block, case_idx, &ctx, &mut data_helpers))
            {
                case_plans.push(case);
                continue;
            }
            let prefix = format!("__verify_{}_{}_{}", block.fn_name, block_idx, case_idx);
            let left_expr = if block.trace {
                strip_trace_projection(left_expr)
            } else {
                left_expr
            };
            let left_name = helpers.add(
                items,
                format!("{}_left", prefix),
                block.line,
                left_expr,
                true,
            );
            let right_name = helpers.add(
                items,
                format!("{}_right", prefix),
                block.line,
                right_expr,
                true,
            );

            // Guard generation. For hostile-profile cases, regenerate
            // the guard from `law.when` with effect-given names rebound
            // to the synthetic `__hostile_<method>_<profile>` fn names
            // so the predicate fires under the same world the case
            // body sees. For declared / value-only-hostile cases, use
            // the parser's pre-substituted `sample_guards` as before.
            let guard_expr = guard_for_case(block, case_idx)
                .or_else(|| sample_guards.and_then(|gs| gs.get(case_idx)).cloned());
            let guard_name = guard_expr.map(|guard_expr| {
                helpers.add(
                    items,
                    format!("{}_guard", prefix),
                    block.line,
                    guard_expr,
                    false,
                )
            });

            case_plans.push(VmVerifyCaseFns {
                left: left_name,
                right: right_name,
                guard: guard_name,
                arguments: None,
            });
        }

        plans.push(VmVerifyPlan {
            block: block.clone(),
            cases: case_plans,
        });
    }

    plans
}

/// Line, whether the result is wrapped, and the body as `Debug` prints it.
type HelperBucket = (usize, bool, String);

/// Share code for repeated sample expressions, never their evaluated values.
/// Cartesian samples and `because` blocks often repeat a guard or a result
/// thousands of times. Giving each copy a function can exhaust the VM's
/// function operands even though the program itself is small.
#[derive(Default)]
struct VerifyHelpers {
    // Ordinary helpers keep locations and type annotations in the key.
    // Closed-data helpers may normalize locations: their construction cannot
    // fail, and case reports retain the original ASTs. Debug is a conservative
    // bucket key; AST equality also checks every reuse.
    by_body: HashMap<HelperBucket, Vec<(Spanned<Expr>, String)>>,
}

impl VerifyHelpers {
    fn add(
        &mut self,
        items: &mut Vec<TopLevel>,
        name: String,
        line: usize,
        expr: Spanned<Expr>,
        wrap_result: bool,
    ) -> String {
        let key = (line, wrap_result, format!("{expr:?}"));
        self.add_with_key(items, name, line, expr, key)
    }

    fn add_with_key(
        &mut self,
        items: &mut Vec<TopLevel>,
        name: String,
        line: usize,
        expr: Spanned<Expr>,
        key: HelperBucket,
    ) -> String {
        let wrap_result = key.1;
        let bucket = self.by_body.entry(key).or_default();
        if let Some((_, name)) = bucket.iter().find(|(body, _)| body == &expr) {
            return name.clone();
        }
        bucket.push((expr.clone(), name.clone()));
        items.push(make_verify_helper(name.clone(), line, expr, wrap_result));
        name
    }
}

/// Lower the checked verify program with the stages `aver run` applies
/// after the front door, the case helpers from [`build_verify_vm_plans`]
/// included, so a case runs the code `aver run` would run for the same
/// call.
///
/// The `last_use` + alias facts are what this buys the VM: with them a
/// `Map.set` / `Vector.set` on a dead, unshared local changes the
/// container in place instead of copying it. That is sound across cases
/// because each case half and guard calls its helper function afresh
/// on the shared base VM: a value one case builds is never a local of
/// another, and anything both can reach (a constant, a global, a value
/// read out of another container) is aliased or not dead, which is
/// exactly what the facts refuse and what the VM's runtime holder check
/// refuses again. A verify case is then no different from `aver run`
/// calling the same function twice.
#[cfg(feature = "runtime")]
fn lower_verify_items(
    items: &mut Vec<TopLevel>,
    dep_modules: &[crate::codegen::ModuleInfo],
    capabilities: &crate::capability::CapabilityRegistry,
) -> crate::ir::PipelineResult {
    crate::ir::pipeline::run_after_front(
        items,
        crate::ir::PipelineConfig {
            run_tco: false,
            typecheck: None,
            dep_modules,
            ..Default::default()
        },
        capabilities,
    )
}

// ─── Trace projection ─────────────────────────────────────────────────────────

fn strip_trace_projection(expr: Spanned<Expr>) -> Spanned<Expr> {
    if let Some(fc) = find_trace_underlying_fn_call(&expr.node) {
        return fc;
    }
    expr
}

fn find_trace_underlying_fn_call(node: &Expr) -> Option<Spanned<Expr>> {
    match node {
        Expr::Attr(inner, field) if field == "result" => {
            if matches!(&inner.node, Expr::FnCall(_, _)) {
                Some((**inner).clone())
            } else {
                None
            }
        }
        Expr::Attr(inner, field) if field == "trace" => {
            if matches!(&inner.node, Expr::FnCall(_, _)) {
                Some((**inner).clone())
            } else {
                None
            }
        }
        Expr::FnCall(callee, _) => {
            let Expr::Attr(inner_attr, _) = &callee.node else {
                return None;
            };
            let (scope, _, _) = peel_tree_nav_stages(inner_attr);
            let Expr::Attr(fn_call_box, trace_field) = &scope.node else {
                return None;
            };
            if trace_field == "trace" && matches!(&fn_call_box.node, Expr::FnCall(_, _)) {
                return Some((**fn_call_box).clone());
            }
            None
        }
        _ => None,
    }
}

fn apply_trace_projection(
    helper_result: Result<VmVerifyEval, VerifyCallFailure>,
    original_lhs: &Spanned<Expr>,
    collected: &[Value],
    coords: &[crate::vm::runtime::TraceCoord],
    trace_mode: bool,
) -> Result<VmVerifyEval, VerifyCallFailure> {
    if !trace_mode {
        return helper_result;
    }
    let helper_result = helper_result?;
    project_trace_shape(helper_result, original_lhs, collected, coords)
        .map_err(VerifyCallFailure::Error)
}

/// The projection itself, once the helper has produced a value. Its errors
/// are all "this trace shape is not projectable", never a budget outcome.
fn project_trace_shape(
    helper_result: VmVerifyEval,
    original_lhs: &Spanned<Expr>,
    collected: &[Value],
    coords: &[crate::vm::runtime::TraceCoord],
) -> Result<VmVerifyEval, String> {
    if matches!(&original_lhs.node, Expr::Attr(_, f) if f == "result") {
        return Ok(helper_result);
    }
    match &original_lhs.node {
        Expr::Attr(inner, field)
            if field == "trace" && matches!(&inner.node, Expr::FnCall(_, _)) =>
        {
            Ok(VmVerifyEval::Value(build_trace_record(collected)))
        }
        Expr::FnCall(callee, args) => {
            let Expr::Attr(inner_attr, method) = &callee.node else {
                return Ok(helper_result);
            };
            let (scope, group_id, branch_idx) = peel_tree_nav_stages(inner_attr);
            let Expr::Attr(fn_call_box, trace_field) = &scope.node else {
                return Ok(helper_result);
            };
            if trace_field != "trace" || !matches!(&fn_call_box.node, Expr::FnCall(_, _)) {
                return Ok(helper_result);
            }
            let filtered: Vec<&Value> = collected
                .iter()
                .zip(coords.iter())
                .filter(|(_, c)| match group_id {
                    Some(n) => c.group_id == Some(n + 1),
                    None => true,
                })
                .filter(|(_, c)| match branch_idx {
                    Some(b) => c.branch_idx == Some(b),
                    None => true,
                })
                .map(|(ev, _)| ev)
                .collect();
            match method.as_str() {
                "length" => Ok(VmVerifyEval::Value(Value::int(filtered.len() as i64))),
                "event" => {
                    if args.len() != 1 {
                        return Err(format!("Trace.event(k) expects 1 arg, got {}", args.len()));
                    }
                    let k = match &args[0].node {
                        Expr::Literal(crate::ast::Literal::Int(i)) if *i >= 0 => *i as usize,
                        _ => {
                            return Err(
                                "Trace.event(k) requires a literal non-negative Int for v0"
                                    .to_string(),
                            );
                        }
                    };
                    let v = match filtered.get(k) {
                        Some(ev) => Value::Some(Box::new((**ev).clone())),
                        None => Value::None,
                    };
                    Ok(VmVerifyEval::Value(v))
                }
                "contains" => {
                    if args.len() != 1 {
                        return Err(format!(
                            "Trace.contains(x) expects 1 arg, got {}",
                            args.len()
                        ));
                    }
                    let arg = &args[0];
                    let method_only_name = effect_method_ref_name(arg);
                    let hit = if let Some(method_name) = method_only_name {
                        filtered
                            .iter()
                            .any(|ev| effect_event_has_method(ev, &method_name))
                    } else {
                        let expected = match expr_to_effect_event(arg) {
                            Some(ev) => ev,
                            None => {
                                return Err(
                                    "Trace.contains(x): argument must be either an effect-method \
                                     reference (e.g. `Console.print`) or an effect-method call \
                                     (e.g. `Console.print(\"...\")`) that elaborates to an event literal"
                                        .to_string(),
                                );
                            }
                        };
                        filtered
                            .iter()
                            .any(|ev| effect_event_method_args_eq(ev, &expected))
                    };
                    Ok(VmVerifyEval::Value(Value::Bool(hit)))
                }
                "count" => {
                    // 0.13 Limit nail #3: count laws. `.trace.count(M)` returns
                    // the number of trace events whose method matches `M` (an
                    // effect-method reference like `Time.now` or a call literal
                    // `Console.print("hi")`). Lets users write quantitative
                    // assertions — "this fn calls the API exactly once" —
                    // instead of just "contains" / "length over the whole
                    // trace". The hostile-effect profiles and trace count
                    // laws compose: `count(Time.now) == n` checks how many
                    // times the law's fn reaches for the clock under each
                    // adversarial profile.
                    if args.len() != 1 {
                        return Err(format!("Trace.count(x) expects 1 arg, got {}", args.len()));
                    }
                    let arg = &args[0];
                    let method_only_name = effect_method_ref_name(arg);
                    let n = if let Some(method_name) = method_only_name {
                        filtered
                            .iter()
                            .filter(|ev| effect_event_has_method(ev, &method_name))
                            .count()
                    } else {
                        let expected = match expr_to_effect_event(arg) {
                            Some(ev) => ev,
                            None => {
                                return Err(
                                    "Trace.count(x): argument must be either an effect-method \
                                     reference (e.g. `Console.print`) or an effect-method call \
                                     (e.g. `Console.print(\"...\")`) that elaborates to an event literal"
                                        .to_string(),
                                );
                            }
                        };
                        filtered
                            .iter()
                            .filter(|ev| effect_event_method_args_eq(ev, &expected))
                            .count()
                    };
                    Ok(VmVerifyEval::Value(Value::int(n as i64)))
                }
                _ => Ok(helper_result),
            }
        }
        _ => Ok(helper_result),
    }
}

fn peel_named_int_stage<'a>(
    expr: &'a Spanned<Expr>,
    expected: &str,
) -> Option<(&'a Spanned<Expr>, u32)> {
    let Expr::FnCall(callee, args) = &expr.node else {
        return None;
    };
    let Expr::Attr(base, method) = &callee.node else {
        return None;
    };
    if method != expected || args.len() != 1 {
        return None;
    }
    match &args[0].node {
        Expr::Literal(crate::ast::Literal::Int(n)) if *n >= 0 => Some((base.as_ref(), *n as u32)),
        _ => None,
    }
}

fn peel_tree_nav_stages(expr: &Spanned<Expr>) -> (&Spanned<Expr>, Option<u32>, Option<u32>) {
    if let Some((after_branch, idx)) = peel_named_int_stage(expr, "branch")
        && let Some((after_group, gid)) = peel_named_int_stage(after_branch, "group")
    {
        return (after_group, Some(gid), Some(idx));
    }
    if let Some((after_group, gid)) = peel_named_int_stage(expr, "group") {
        return (after_group, Some(gid), None);
    }
    (expr, None, None)
}

fn is_trace_projection_shape(expr: &Spanned<Expr>) -> bool {
    match &expr.node {
        Expr::Attr(inner, field) if field == "trace" => {
            matches!(&inner.node, Expr::FnCall(_, _))
        }
        Expr::FnCall(callee, _) => {
            let Expr::Attr(inner_attr, method) = &callee.node else {
                return false;
            };
            if !matches!(method.as_str(), "length" | "event" | "contains" | "count") {
                return false;
            }
            let (scope, _, _) = peel_tree_nav_stages(inner_attr);
            let Expr::Attr(fn_call_box, trace_field) = &scope.node else {
                return false;
            };
            trace_field == "trace" && matches!(&fn_call_box.node, Expr::FnCall(_, _))
        }
        _ => false,
    }
}

fn format_trace_events_tail(events: &[Value]) -> String {
    if events.is_empty() {
        return "  (trace: [] — no effects recorded)".to_string();
    }
    let rendered: Vec<String> = events.iter().map(aver_repr).collect();
    format!("  (trace: [{}])", rendered.join(", "))
}

fn build_trace_record(collected: &[Value]) -> Value {
    Value::Record {
        type_name: crate::types::trace::TYPE_NAME.to_string(),
        fields: vec![(
            crate::types::trace::FIELD_EVENTS.to_string(),
            list_from_vec(collected.to_vec()),
        )]
        .into(),
    }
}

fn effect_event_method_args_eq(recorded: &Value, expected: &Value) -> bool {
    let Value::Record {
        type_name: rt,
        fields: rf,
    } = recorded
    else {
        return false;
    };
    let Value::Record {
        type_name: et,
        fields: ef,
    } = expected
    else {
        return false;
    };
    if rt != et {
        return false;
    }
    let pick = |fields: &[(String, Value)], name: &str| -> Option<Value> {
        fields
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, v)| v.clone())
    };
    let r_method = pick(rf, crate::types::effect_event::FIELD_METHOD);
    let e_method = pick(ef, crate::types::effect_event::FIELD_METHOD);
    let r_args = pick(rf, crate::types::effect_event::FIELD_ARGS);
    let e_args = pick(ef, crate::types::effect_event::FIELD_ARGS);
    r_method == e_method && r_args == e_args
}

fn effect_method_ref_name(expr: &Spanned<Expr>) -> Option<String> {
    let (ns, method) = match &expr.node {
        Expr::Attr(ns, method) => {
            let Expr::Ident(ns_name) = &ns.node else {
                return None;
            };
            (ns_name.clone(), method.clone())
        }
        Expr::Resolved { name, .. } => {
            let (ns, method) = name.rsplit_once('.')?;
            (ns.to_string(), method.to_string())
        }
        _ => return None,
    };
    let full = format!("{}.{}", ns, method);
    if is_classified(&full) {
        Some(full)
    } else {
        None
    }
}

fn effect_event_has_method(recorded: &Value, expected_name: &str) -> bool {
    let Value::Record { type_name, fields } = recorded else {
        return false;
    };
    if type_name != crate::types::effect_event::TYPE_NAME {
        return false;
    }
    fields.iter().any(|(name, val)| {
        name == crate::types::effect_event::FIELD_METHOD
            && matches!(val, Value::Str(s) if s == expected_name)
    })
}

fn expr_to_effect_event(expr: &Spanned<Expr>) -> Option<Value> {
    let Expr::FnCall(callee, args) = &expr.node else {
        return None;
    };
    let Expr::Attr(ns, method) = &callee.node else {
        return None;
    };
    let Expr::Ident(ns_name) = &ns.node else {
        return None;
    };
    let full_name = format!("{}.{}", ns_name, method);
    let arg_vals: Vec<Value> = args.iter().filter_map(literal_expr_to_value).collect();
    if arg_vals.len() != args.len() {
        return None;
    }
    Some(Value::Record {
        type_name: crate::types::effect_event::TYPE_NAME.to_string(),
        fields: vec![
            (
                crate::types::effect_event::FIELD_METHOD.to_string(),
                Value::Str(full_name),
            ),
            (
                crate::types::effect_event::FIELD_ARGS.to_string(),
                list_from_vec(arg_vals),
            ),
        ]
        .into(),
    })
}

fn literal_expr_to_value(expr: &Spanned<Expr>) -> Option<Value> {
    match &expr.node {
        Expr::Literal(crate::ast::Literal::Int(i)) => Some(Value::int(*i)),
        Expr::Literal(crate::ast::Literal::BigInt(s)) => {
            Some(Value::Int(s.parse::<aver_rt::AverInt>().ok()?))
        }
        Expr::Literal(crate::ast::Literal::Float(f)) => Some(Value::Float(*f)),
        Expr::Literal(crate::ast::Literal::Str(s)) => Some(Value::Str(s.clone())),
        Expr::Literal(crate::ast::Literal::Bool(b)) => Some(Value::Bool(*b)),
        Expr::Literal(crate::ast::Literal::Unit) => Some(Value::Unit),
        Expr::InterpolatedStr(parts) => {
            let mut s = String::new();
            for part in parts {
                match part {
                    crate::ast::StrPart::Literal(lit) => s.push_str(lit),
                    crate::ast::StrPart::Parsed(inner) => {
                        let v = literal_expr_to_value(inner)?;
                        s.push_str(&interp_value_to_str(&v)?);
                    }
                }
            }
            Some(Value::Str(s))
        }
        _ => None,
    }
}

fn interp_value_to_str(value: &Value) -> Option<String> {
    match value {
        Value::Str(s) => Some(s.clone()),
        Value::Int(i) => Some(i.to_string()),
        Value::Float(f) => Some(f.to_string()),
        Value::Bool(b) => Some(b.to_string()),
        Value::Unit => Some(String::new()),
        _ => None,
    }
}

// ─── VM helpers + oracle stubs ────────────────────────────────────────────────

fn vm_call_verify_helper(
    machine: &mut vm::VM,
    fn_name: &str,
    arguments: &mut law_helpers::CaseValues<'_>,
    side: usize,
    limit: u64,
    steps: &mut u64,
) -> Result<VmVerifyEval, VerifyCallFailure> {
    let value = arguments.call(machine, fn_name, side, limit, steps)?;

    match value {
        Value::Ok(inner) => Ok(VmVerifyEval::Value(*inner)),
        Value::Err(inner) => Ok(VmVerifyEval::ErrProp(*inner)),
        other => Err(VerifyCallFailure::Error(format!(
            "verify helper '{}' returned unexpected shape: {}",
            fn_name,
            aver_repr(&other)
        ))),
    }
}

fn vm_call_guard_helper(
    machine: &mut vm::VM,
    fn_name: &str,
    arguments: &mut law_helpers::CaseValues<'_>,
    limit: u64,
    steps: &mut u64,
) -> Result<Value, VerifyCallFailure> {
    arguments.call(machine, fn_name, 2, limit, steps)
}

fn dotted_path_from_expr(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Ident(s) => Some(s.clone()),
        Expr::Resolved { name, .. } => Some(name.clone()),
        Expr::Attr(obj, field) => {
            let head = dotted_path_from_expr(&obj.node)?;
            Some(format!("{}.{}", head, field))
        }
        _ => None,
    }
}

fn hostile_stub_name(method: &str, profile: &str) -> String {
    if let Some(label) = crate::stdlib::standard_hostile_profile_label(method, profile) {
        return format!("__hostile_{}_{}", method.replace('.', "_"), label);
    }
    if profile.contains('.') {
        profile.to_string()
    } else {
        format!("__hostile_{}_{}", method.replace('.', "_"), profile)
    }
}

fn build_case_oracle_stubs(
    machine: &vm::VM,
    block: &VerifyBlock,
    case_idx: usize,
    capabilities: &crate::capability::CapabilityRegistry,
) -> HashMap<String, u32> {
    let mut out = HashMap::new();
    let givens_source: &[VerifyGiven] = match &block.kind {
        VerifyKind::Law(law) => law.givens.as_slice(),
        VerifyKind::Cases => block.cases_givens.as_slice(),
    };

    if !givens_source.is_empty()
        && let Some(case_bindings) = block.case_givens.get(case_idx)
    {
        for given in givens_source {
            let bindable = if let Some(operation) = capabilities.operation(&given.type_name) {
                !operation.is_effectful()
                    || !matches!(
                        operation.oracle,
                        Some(crate::capability::OracleDimension::Output)
                    )
            } else {
                classify_with_registry(capabilities, &given.type_name).is_some_and(
                    |classification| !matches!(classification.dimension, EffectDimension::Output),
                )
            };
            if !bindable {
                continue;
            }
            let Some((_, value_expr)) = case_bindings.iter().find(|(n, _)| n == &given.name) else {
                continue;
            };
            let stub_name = match &value_expr.node {
                Expr::Ident(s) => s.clone(),
                Expr::Resolved { name, .. } => name.clone(),
                _ => {
                    let Some(dotted) = dotted_path_from_expr(&value_expr.node) else {
                        continue;
                    };
                    dotted
                }
            };
            let Some(fn_id) = machine.find_fn_id(&stub_name) else {
                continue;
            };
            out.insert(given.type_name.clone(), fn_id);
        }
    }

    // Layer hostile effect-profile stubs on top of (or instead of) the
    // user's `given` stubs. Effect-profile assignments are computed by
    // `apply_hostile_expansion` and only contain effects the user did
    // not pin via `given`, so user-given always wins for the same method
    // — a hostile-expanded case for an un-given effect installs the
    // profile's synthetic stub fn. This keeps the runner agnostic to
    // which kind of stub it is — the VM only cares about (method →
    // fn_id), and `__hostile_<method>_<profile>` lives as an ordinary
    // FnDef thanks to `inject_hostile_effect_stubs_for_blocks`.
    if let Some(combo) = block.case_hostile_profiles.get(case_idx) {
        for (method, profile) in combo {
            let stub_fn_name = hostile_stub_name(method, profile);
            // `apply_hostile_expansion` only assigns profiles for the
            // classified non-Output effects of the fn under test, and
            // `inject_hostile_effect_stubs_for_blocks` injects a stub
            // FnDef for exactly that same set before type-check — so a
            // profile that reaches this point without its stub in the
            // VM is a pipeline bug, not a user error. Silently skipping
            // it would run the "hostile" case against the live provider
            // and report a vacuous pass.
            let Some(fn_id) = machine.find_fn_id(&stub_fn_name) else {
                panic!(
                    "hostile profile stub `{stub_fn_name}` for effect `{method}` is missing \
                     from the VM — `inject_hostile_effect_stubs_for_blocks` guarantees the \
                     stub exists for every profile the expansion assigns (compiler bug)"
                );
            };
            out.insert(method.clone(), fn_id);
        }
    }
    out
}

// ─── Case runner ──────────────────────────────────────────────────────────────

#[cfg(feature = "runtime")]
#[cfg(feature = "runtime")]
fn empty_verify_result(
    plan: &VmVerifyPlan,
    budget: &CaseBudget,
    raised_by: Option<&str>,
) -> VerifyResult {
    let block = &plan.block;
    let block_label = crate::checker::verify_block_label(block);
    VerifyResult {
        fn_name: block.source_name().to_string(),
        is_law: matches!(&block.kind, VerifyKind::Law(_)),
        block_label,
        passed: 0,
        failed: 0,
        skipped: 0,
        declined: 0,
        budget: VerifyBudgetInfo {
            limit: budget.limit,
            default_limit: budget.default_limit,
            raised_by: raised_by.map(str::to_string),
        },
        turn_overruns: Vec::new(),
        case_results: Vec::with_capacity(plan.cases.len()),
        failures: Vec::new(),
    }
}

#[cfg(feature = "runtime")]
fn merge_verify_result(target: &mut VerifyResult, mut case: VerifyResult) {
    target.passed += case.passed;
    target.failed += case.failed;
    target.skipped += case.skipped;
    target.declined += case.declined;
    target.turn_overruns.append(&mut case.turn_overruns);
    target.case_results.append(&mut case.case_results);
    target.failures.append(&mut case.failures);
}

/// Record the turn the VM flagged during the call just made, once per case.
/// The VM keeps only the first overrun of a call and `take` clears it, so a
/// guard, left and right evaluation of one case report one line, not three.
#[cfg(feature = "runtime")]
fn note_turn_overrun(
    machine: &mut vm::VM,
    budget: &CaseBudget,
    case_index: usize,
    case_expr: &str,
    out: &mut Vec<crate::checker::VerifyTurnOverrun>,
) {
    let Some((steps, deepest_fn)) = machine.take_turn_overrun() else {
        return;
    };
    if out.iter().any(|overrun| overrun.case_index == case_index) {
        return;
    }
    out.push(crate::checker::VerifyTurnOverrun {
        case_index,
        case_expr: case_expr.to_string(),
        steps,
        limit: budget.turn_budget.unwrap_or(steps),
        deepest_fn,
    });
}

#[cfg(feature = "runtime")]
fn run_verify_vm_plans_parallel(
    plans: &[VmVerifyPlan],
    machine: &vm::VM,
    capabilities: &crate::capability::CapabilityRegistry,
    budgets: &[CaseBudget],
    raised_by: &[Option<String>],
) -> Vec<VerifyResult> {
    use rayon::prelude::*;

    // One indexed queue for the whole module. Besides allowing one-case
    // blocks to share workers, this creates each worker VM once per module
    // instead of once per block. Collection preserves (block, case) order.
    let tasks = plans
        .iter()
        .enumerate()
        .flat_map(|(plan_index, plan)| {
            (0..plan.cases.len()).map(move |case_index| (plan_index, case_index))
        })
        .collect::<Vec<_>>();
    // One worker VM per pool thread, forked on the thread's first case and
    // reused for every case it runs after that. Forking copies the whole
    // compiled program, and the program carries a helper chunk per case, so
    // forking per rayon split (what `map_init` does) grew with the domain
    // twice over. Reuse is the same contract `map_init` already relied on and
    // the sequential lane relies on for every case: `run_verify_vm` installs
    // everything a case reads before it runs the case. The lock is only ever
    // contended if a case re-enters this pool on the same thread; that case
    // gets a fork of its own instead of waiting on itself.
    let workers: Vec<std::sync::Mutex<Option<vm::VM>>> = (0..rayon::current_num_threads())
        .map(|_| std::sync::Mutex::new(None))
        .collect();
    let per_case: Vec<(usize, VerifyResult)> = tasks
        .into_par_iter()
        .map(|(plan_index, case_index)| {
            let run = |case_machine: &mut vm::VM| {
                run_verify_vm_cases(
                    &plans[plan_index],
                    case_index..case_index + 1,
                    case_machine,
                    capabilities,
                    &budgets[plan_index],
                    raised_by[plan_index].as_deref(),
                )
            };
            let slot = rayon::current_thread_index().unwrap_or(0) % workers.len();
            let result = match workers[slot].try_lock() {
                Ok(mut worker) => run(worker.get_or_insert_with(|| machine.fork_for_verify())),
                Err(_) => run(&mut machine.fork_for_verify()),
            };
            (plan_index, result)
        })
        .collect();

    let mut merged = plans
        .iter()
        .zip(budgets)
        .zip(raised_by)
        .map(|((plan, budget), raised)| empty_verify_result(plan, budget, raised.as_deref()))
        .collect::<Vec<_>>();
    for (plan_index, result) in per_case {
        merge_verify_result(&mut merged[plan_index], result);
    }
    merged
}

fn run_verify_vm(
    plan: &VmVerifyPlan,
    machine: &mut vm::VM,
    capabilities: &crate::capability::CapabilityRegistry,
    budget: &CaseBudget,
    raised_by: Option<&str>,
) -> VerifyResult {
    run_verify_vm_cases(
        plan,
        0..plan.cases.len(),
        machine,
        capabilities,
        budget,
        raised_by,
    )
}

/// Run the cases of one block whose indices fall in `case_range`, reporting
/// each under its index in the whole block.
///
/// The parallel lane hands every worker a one-case range of the shared plan,
/// so no case has to copy the block — whose case list is as long as the
/// domain — to be run on its own.
fn run_verify_vm_cases(
    plan: &VmVerifyPlan,
    case_range: std::ops::Range<usize>,
    machine: &mut vm::VM,
    capabilities: &crate::capability::CapabilityRegistry,
    budget: &CaseBudget,
    raised_by: Option<&str>,
) -> VerifyResult {
    let block = &plan.block;
    // Per-case cap, installed per block: the VM resets the counter at the top
    // of every `run_named_function`, so cases never share it.
    machine.set_step_limit(Some(budget.limit));
    // Off unless the project asked for it; the VM measures nothing then.
    machine.set_turn_limit(budget.turn_budget);
    let mut passed = 0;
    let mut failed = 0;
    let mut skipped = 0;
    let mut declined = 0;
    let mut failures = Vec::new();
    let mut case_results = Vec::new();
    let mut turn_overruns = Vec::new();
    let is_law = matches!(block.kind, VerifyKind::Law(_));
    let case_total = block.cases.len();
    let plain_verify_fn = (matches!(block.kind, VerifyKind::Cases) && !block.trace)
        .then(|| block.source_name().to_string());
    machine.set_plain_verify_fn(plain_verify_fn);

    let law_context_template = if let VerifyKind::Law(law) = &block.kind {
        Some(format!(
            "{} == {}",
            expr_to_str(&law.lhs),
            expr_to_str(&law.rhs)
        ))
    } else {
        None
    };

    // Track which case_exprs already failed in their un-effected base
    // (declared) world. Once a base case fails, the per-profile
    // follow-ups for the same `case_expr` would just re-confirm the
    // same counter-example under harder worlds — Aver skips them
    // instead of running the VM. Saves time on every law where a
    // boundary value or declared value already breaks the claim.
    use std::collections::HashSet;
    let mut base_failed: HashSet<String> = HashSet::new();

    for idx in case_range {
        let (left_expr, right_expr) = &block.cases[idx];
        let case_fns = &plan.cases[idx];
        let mut arguments = law_helpers::CaseValues::new(case_fns.arguments.as_ref());
        let display_expr = |expr: &Spanned<Expr>| {
            let source = crate::ast_rewrite::rewrite_idents_scoped(expr, |name| {
                (block.process_verification.is_some() && name == block.fn_name)
                    .then(|| Spanned::new(Expr::Ident(block.source_name().to_string()), expr.line))
            });
            expr_to_str(&source)
        };
        let case_str = format!(
            "{} == {}",
            display_expr(left_expr),
            display_expr(right_expr)
        );
        let span = block.case_spans.get(idx).cloned();
        // The largest single evaluation this case needed — guard, left or
        // right. The budget is a per-call cap, so this is the number it is
        // measured against, and the one that answers "would the default have
        // declined this case?". Read back off the VM after each call,
        // because the counter resets on the next one.
        let mut case_steps: u64 = 0;
        let from_hostile = block
            .case_hostile_origins
            .get(idx)
            .copied()
            .unwrap_or(false);
        let base_hostile_profile =
            render_hostile_profile_label(block.case_hostile_profiles.get(idx).map(Vec::as_slice));
        let case_reverse = block.case_reverse_order.get(idx).copied().unwrap_or(false);
        // Layer the order-axis tag on top of any effect-profile label so
        // a failure renderer surfaces "+reverse-eval" alongside the
        // profile that was active. Lets the user tell apart a baseline
        // mismatch (effect profile failing as expected) from an
        // order-axis catch (Aver claims independent products but a
        // reversed eval gives a different tuple under the same world).
        let hostile_profile = if case_reverse {
            Some(match base_hostile_profile {
                Some(s) => format!("{}+reverse-eval", s),
                None => "reverse-eval".to_string(),
            })
        } else {
            base_hostile_profile
        };

        // Profile-multiplied case for a base that already failed?
        // Skip the VM run; record an outcome variant the renderer
        // suppresses by default but tools can detect via
        // `SkippedAfterBaseFail` in JSON.
        let is_profile_case = block
            .case_hostile_profiles
            .get(idx)
            .map(|c| !c.is_empty())
            .unwrap_or(false);
        if is_profile_case && base_failed.contains(&case_str) {
            skipped += 1;
            let law_context = if let VerifyKind::Law(_) = &block.kind {
                let givens: Vec<(String, String)> = block
                    .case_givens
                    .get(idx)
                    .map(|gs| {
                        gs.iter()
                            .map(|(name, expr)| (name.clone(), expr_to_str(expr)))
                            .collect()
                    })
                    .unwrap_or_default();
                Some(VerifyLawContext {
                    givens,
                    law_expr: law_context_template.clone().unwrap_or_default(),
                })
            } else {
                None
            };
            case_results.push(VerifyCaseResult {
                outcome: VerifyCaseOutcome::SkippedAfterBaseFail,
                span,
                case_expr: case_str,
                case_id: block.source_case_id(idx),
                case_index: idx,
                case_total,
                law_context,
                from_hostile,
                hostile_profile,
                expected_value: None,
                steps: case_steps,
            });
            continue;
        }
        let failure_case = if is_law {
            format!("case {}/{} [{}]", idx + 1, case_total, case_str)
        } else {
            case_str.clone()
        };

        let law_context = if let VerifyKind::Law(_) = &block.kind {
            let givens: Vec<(String, String)> = block
                .case_givens
                .get(idx)
                .map(|gs| {
                    gs.iter()
                        .map(|(name, expr)| (name.clone(), expr_to_str(expr)))
                        .collect()
                })
                .unwrap_or_default();
            Some(VerifyLawContext {
                givens,
                law_expr: law_context_template.clone().unwrap_or_default(),
            })
        } else {
            None
        };

        // Install oracle stubs and start trace collection BEFORE the
        // guard evaluates, so `when` predicates that reference effect
        // stubs (e.g. `when clock(root, 1) > clock(root, 0)` for
        // monotonicity) see the same stub world the case body will
        // see. Without this, a guard like that would fire real-time
        // and either flap or fail the effect gate.
        let oracle_stubs = build_case_oracle_stubs(machine, block, idx, capabilities);
        let has_stubs = !oracle_stubs.is_empty();
        if has_stubs {
            machine.install_oracle_stubs(oracle_stubs);
        }
        let reverse_order = block.case_reverse_order.get(idx).copied().unwrap_or(false);
        machine.set_reverse_independent_eval(reverse_order);
        machine.start_trace_collection();
        let root_fn_id = machine.find_fn_id(&block.fn_name);
        machine.set_trace_root_fn_id(root_fn_id);

        if let Some(guard_name) = &case_fns.guard {
            let guard_result = vm_call_guard_helper(
                machine,
                guard_name,
                &mut arguments,
                budget.limit,
                &mut case_steps,
            );
            case_steps = case_steps.max(machine.last_step_count());
            note_turn_overrun(machine, budget, idx, &case_str, &mut turn_overruns);
            // Drain any trace events emitted while the guard ran so
            // they don't bleed into the case's trace assertions. The
            // public wrapper also stops trace collection as a side
            // effect, so we restart it on the happy path before the
            // case body runs — otherwise the body would lose effect-
            // gate suppression and `.trace.*` assertions would see
            // an empty buffer.
            let _ = machine.take_trace_events_with_coords();
            let cleanup = |m: &mut vm::VM| {
                if has_stubs {
                    m.clear_oracle_stubs();
                }
                m.set_reverse_independent_eval(false);
            };
            match guard_result {
                Ok(Value::Bool(true)) => {
                    machine.start_trace_collection();
                    machine.set_trace_root_fn_id(root_fn_id);
                }
                Ok(Value::Bool(false)) => {
                    cleanup(machine);
                    skipped += 1;
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::Skipped,
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                    continue;
                }
                Ok(Value::Err(err_val)) => {
                    cleanup(machine);
                    failed += 1;
                    let err_repr = format!("Result.Err({})", aver_repr(&err_val));
                    failures.push((failure_case, String::new(), err_repr.clone()));
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::UnexpectedErr { err_repr },
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                    continue;
                }
                Ok(other) => {
                    cleanup(machine);
                    failed += 1;
                    let error = format!("when produced {}, expected Bool", aver_repr(&other));
                    failures.push((failure_case, "Bool".to_string(), error.clone()));
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::RuntimeError { error },
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                    continue;
                }
                Err(VerifyCallFailure::StepLimit { .. }) => {
                    cleanup(machine);
                    declined += 1;
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::Declined {
                            reason: decline_reason(budget, raised_by),
                            steps: case_steps,
                            limit: budget.limit,
                            raised_by: raised_by.map(str::to_string),
                        },
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                    continue;
                }
                Err(e) => {
                    cleanup(machine);
                    failed += 1;
                    let error = format!("guard error: {}", e.message());
                    failures.push((failure_case, String::new(), error.clone()));
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::RuntimeError { error },
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                    continue;
                }
            }
        }

        // Trace collection started above (before the guard). Continue
        // through the case body.
        // The generated verify helper (`__verify_foo_left`) declares
        // no effects, so calling an effectful user fn from it would
        // trip the VM's effect gate for any classified effect that
        // isn't stubbed — e.g. a result-only law on a fn with
        // `! [Random.int, Console.print]` has a stub for Random.int
        // but Console.print is Output (no oracle), and the helper
        // would fail with a runtime effect violation on what the
        // typechecker / proof export both accept.
        // `trace_collecting` is exactly the suppression the runtime
        // uses for classified effects (src/vm/runtime.rs:563), so
        // enabling it here keeps non-trace law evaluation consistent
        // with typecheck + proof. We discard the buffered events for
        // non-trace blocks — they're only consumed by the trace
        // projection path below.
        let left_result = vm_call_verify_helper(
            machine,
            &case_fns.left,
            &mut arguments,
            0,
            budget.limit,
            &mut case_steps,
        );
        case_steps = case_steps.max(machine.last_step_count());
        note_turn_overrun(machine, budget, idx, &case_str, &mut turn_overruns);
        let (lhs_trace_events, lhs_trace_coords): (
            Vec<Value>,
            Vec<crate::vm::runtime::TraceCoord>,
        ) = if block.trace {
            machine.take_trace_events_with_coords()
        } else {
            // Drain and discard so the buffer stays clean between
            // cases and nothing leaks into the next plan.
            let _ = machine.take_trace_events_with_coords();
            (Vec::new(), Vec::new())
        };

        let left_result = apply_trace_projection(
            left_result,
            &block.cases[idx].0,
            &lhs_trace_events,
            &lhs_trace_coords,
            block.trace,
        );

        let right_result = vm_call_verify_helper(
            machine,
            &case_fns.right,
            &mut arguments,
            1,
            budget.limit,
            &mut case_steps,
        );
        case_steps = case_steps.max(machine.last_step_count());
        note_turn_overrun(machine, budget, idx, &case_str, &mut turn_overruns);

        if has_stubs {
            machine.clear_oracle_stubs();
        }
        machine.set_reverse_independent_eval(false);

        match (left_result, right_result) {
            // First arm on purpose: a case that ran out of budget was not
            // answered, whatever the other side happened to return. Letting
            // an `Err`-propagating sibling classify it would record a
            // failure Aver never observed.
            (Err(VerifyCallFailure::StepLimit { .. }), _)
            | (_, Err(VerifyCallFailure::StepLimit { .. })) => {
                declined += 1;
                case_results.push(VerifyCaseResult {
                    outcome: VerifyCaseOutcome::Declined {
                        reason: decline_reason(budget, raised_by),
                        steps: case_steps,
                        limit: budget.limit,
                        raised_by: raised_by.map(str::to_string),
                    },
                    span,
                    case_expr: case_str,
                    case_id: block.source_case_id(idx),
                    case_index: idx,
                    case_total,
                    law_context,
                    from_hostile,
                    hostile_profile: hostile_profile.clone(),
                    expected_value: None,
                    steps: case_steps,
                });
            }
            (Ok(VmVerifyEval::Value(left_val)), Ok(VmVerifyEval::Value(right_val))) => {
                if left_val == right_val {
                    passed += 1;
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::Pass,
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        // Ground truth for proof export: on Pass, the
                        // right side's VM value IS the case's expected
                        // value (and equals the impl side). Lean emission
                        // literalizes the expected side from it so bounded
                        // sample checks compare model vs program result.
                        expected_value: Some(right_val),
                        steps: case_steps,
                    });
                } else {
                    failed += 1;
                    let expected = aver_repr(&right_val);
                    let mut actual = aver_repr(&left_val);
                    if block.trace && is_trace_projection_shape(&block.cases[idx].0) {
                        actual.push_str(&format_trace_events_tail(&lhs_trace_events));
                    }
                    failures.push((failure_case, expected.clone(), actual.clone()));
                    case_results.push(VerifyCaseResult {
                        outcome: VerifyCaseOutcome::Mismatch { expected, actual },
                        span,
                        case_expr: case_str,
                        case_id: block.source_case_id(idx),
                        case_index: idx,
                        case_total,
                        law_context,
                        from_hostile,
                        hostile_profile: hostile_profile.clone(),
                        expected_value: None,
                        steps: case_steps,
                    });
                }
            }
            (Ok(VmVerifyEval::ErrProp(err_val)), _) | (_, Ok(VmVerifyEval::ErrProp(err_val))) => {
                failed += 1;
                let err_repr = format!("Result.Err({})", aver_repr(&err_val));
                failures.push((failure_case, String::new(), err_repr.clone()));
                case_results.push(VerifyCaseResult {
                    outcome: VerifyCaseOutcome::UnexpectedErr { err_repr },
                    span,
                    case_expr: case_str,
                    case_id: block.source_case_id(idx),
                    case_index: idx,
                    case_total,
                    law_context,
                    from_hostile,
                    hostile_profile: hostile_profile.clone(),
                    expected_value: None,
                    steps: case_steps,
                });
            }
            (Err(e), _) | (_, Err(e)) => {
                failed += 1;
                let error = e.message();
                failures.push((failure_case, String::new(), error.clone()));
                case_results.push(VerifyCaseResult {
                    outcome: VerifyCaseOutcome::RuntimeError { error },
                    span,
                    case_expr: case_str,
                    case_id: block.source_case_id(idx),
                    case_index: idx,
                    case_total,
                    law_context,
                    from_hostile,
                    hostile_profile: hostile_profile.clone(),
                    expected_value: None,
                    steps: case_steps,
                });
            }
        }

        // After this case is fully resolved, if it was a base
        // (un-effected) case and ended in `Mismatch`, mark its
        // `case_expr` so subsequent profile-multiplied cases for the
        // same case_expr skip the VM run entirely.
        if !is_profile_case
            && let Some(last) = case_results.last()
            && matches!(last.outcome, VerifyCaseOutcome::Mismatch { .. })
        {
            base_failed.insert(last.case_expr.clone());
        }
    }

    let block_label = crate::checker::verify_block_label(block);
    machine.set_plain_verify_fn(None);
    machine.set_turn_limit(None);
    VerifyResult {
        fn_name: block.source_name().to_string(),
        is_law: matches!(&block.kind, VerifyKind::Law(_)),
        block_label,
        passed,
        failed,
        skipped,
        declined,
        budget: VerifyBudgetInfo {
            limit: budget.limit,
            default_limit: budget.default_limit,
            raised_by: raised_by.map(str::to_string),
        },
        turn_overruns,
        case_results,
        failures,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{Literal, Spanned, VerifyLaw};

    fn parse_source(src: &str) -> Vec<TopLevel> {
        let mut lexer = crate::lexer::Lexer::new(src);
        let tokens = lexer.tokenize().expect("lex");
        let mut parser = crate::parser::Parser::new(tokens);
        parser.parse().expect("parse")
    }

    #[test]
    fn repeated_verify_helpers_preserve_wrappers_and_source_locations() {
        let mut helpers = VerifyHelpers::default();
        let mut items = Vec::new();
        let expr = Spanned::new(Expr::Literal(Literal::Bool(true)), 7);
        assert_eq!(
            helpers.add(&mut items, "first".into(), 7, expr.clone(), true),
            "first"
        );
        assert_eq!(
            helpers.add(&mut items, "again".into(), 7, expr.clone(), true),
            "first"
        );
        assert_eq!(
            helpers.add(&mut items, "guard".into(), 7, expr.clone(), false),
            "guard"
        );
        assert_eq!(
            helpers.add(&mut items, "elsewhere".into(), 8, expr, true),
            "elsewhere"
        );
        assert_eq!(items.len(), 3);
    }

    #[test]
    fn collect_effect_profile_returns_cartesian_for_unfixed_effects() {
        let src = "module M\n    effects [Time.now, Random.int]\n\nfn f() -> Int\n    ? \"toy\"\n    ! [Time.now, Random.int]\n    1\n";
        let items = parse_source(src);
        let block = VerifyBlock {
            process_verification: None,
            fn_name: "f".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: true,
            cases_givens: vec![],
        };
        let combos = collect_effect_profile_combinations(&block, &items);
        // Profile counts grow per effect; what matters here is shape:
        // every combo references one Time.now profile + one Random.int
        // profile, and the cartesian equals the product of the per-method
        // profile counts.
        let time_now_profiles =
            crate::types::checker::hostile_effects::hostile_profiles_for("Time.now").len();
        let random_int_profiles =
            crate::types::checker::hostile_effects::hostile_profiles_for("Random.int").len();
        assert!(time_now_profiles >= 2);
        assert!(random_int_profiles >= 2);
        assert_eq!(combos.len(), time_now_profiles * random_int_profiles);
        for combo in &combos {
            assert_eq!(combo.len(), 2);
        }
    }

    /// Regression: `Tcp.sendBytes` was classified (GenerativeOutput)
    /// without shipping hostile profiles, so the collector produced no
    /// combination for it and hostile law verification silently ran with
    /// the effect unmodelled.
    #[test]
    fn collect_effect_profile_covers_tcp_send_bytes() {
        let src = "module M\n    effects [Tcp.sendBytes]\n\nfn f() -> Int\n    ? \"toy\"\n    ! [Tcp.sendBytes]\n    1\n";
        let items = parse_source(src);
        let block = VerifyBlock {
            process_verification: None,
            fn_name: "f".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: true,
            cases_givens: vec![],
        };
        let combos = collect_effect_profile_combinations(&block, &items);
        let profiles =
            crate::types::checker::hostile_effects::hostile_profiles_for("Tcp.sendBytes");
        assert!(profiles.len() >= 2);
        assert_eq!(combos.len(), profiles.len());
        assert!(
            combos.iter().any(|combo| combo
                .iter()
                .any(|(m, p)| m == "Tcp.sendBytes" && p == "always_err")),
            "hostile profile must appear among the combinations"
        );
    }

    #[test]
    fn collect_effect_profile_applies_to_law_form_with_or_without_trace() {
        // Law form is a universal claim. Even without `trace`, the user's
        // `given <Effect>` is a runtime stub (one chosen world); hostile
        // profiles ask "does this law hold under every world?". So the
        // cartesian fires.
        let src = "module M\n    effects [Time.now]\n\nfn f() -> Int\n    ? \"toy\"\n    ! [Time.now]\n    1\n";
        let items = parse_source(src);
        let block = VerifyBlock {
            process_verification: None,
            fn_name: "f".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: false, // no trace, still law → still gets effect-side
            cases_givens: vec![],
        };
        let combos = collect_effect_profile_combinations(&block, &items);
        let time_now = crate::types::checker::hostile_effects::hostile_profiles_for("Time.now");
        assert_eq!(combos.len(), time_now.len());
    }

    #[test]
    fn collect_effect_profile_excludes_output_effects() {
        // Console.print is Output — no oracle response to vary, so no
        // profiles. Use trace+law shape since that's the only form
        // where effect-side hostile applies in the first place.
        let src = "module M\n    effects [Console.print]\n\nfn greet() -> Unit\n    ? \"toy\"\n    ! [Console.print]\n    Console.print(\"hi\")\n";
        let items = parse_source(src);
        let block = VerifyBlock {
            process_verification: None,
            fn_name: "greet".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: true,
            cases_givens: vec![],
        };
        let combos = collect_effect_profile_combinations(&block, &items);
        assert!(combos.is_empty());
    }

    #[test]
    fn inject_hostile_stubs_appends_fn_defs_for_unfixed_classified_effects() {
        let src = "module M\n    effects [Time.now]\n\nfn f() -> String\n    ? \"toy\"\n    ! [Time.now]\n    Time.now()\n";
        let mut items = parse_source(src);
        let blocks = vec![VerifyBlock {
            process_verification: None,
            fn_name: "f".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: true,
            cases_givens: vec![],
        }];
        let before = items.len();
        inject_hostile_effect_stubs_for_blocks(&mut items, &blocks);
        let after = items.len();
        let expected =
            crate::types::checker::hostile_effects::hostile_profiles_for("Time.now").len();
        assert_eq!(after - before, expected);
        let fn_names: Vec<String> = items
            .iter()
            .filter_map(|i| match i {
                TopLevel::FnDef(fd) => Some(fd.name.clone()),
                _ => None,
            })
            .collect();
        assert!(fn_names.contains(&"__hostile_Time_now_frozen".to_string()));
        assert!(fn_names.contains(&"__hostile_Time_now_epoch".to_string()));
    }

    #[test]
    fn apply_hostile_expansion_multiplies_cases_by_effect_cartesian() {
        // Trace+law form on a fn that uses Time.now. Effect-side hostile
        // only applies to `verify <fn> trace law <name>` (a universal
        // trace claim); cases-form trace is a fixture and opts out.
        // Hostile expansion produces: 1 declared case × (1 un-effected
        // base + K Time.now profiles).
        let src = r#"module M
    effects [Time.now]

fn frozenStub(path: BranchPath, n: Int) -> String
    "2026-01-01T00:00:00Z"

fn currentYear() -> String
    ? "current year"
    ! [Time.now]
    Time.now()

verify currentYear trace law alwaysReturns
    given clock: Time.now = [frozenStub]
    currentYear().result => "2026-01-01T00:00:00Z"
"#;
        let items = parse_source(src);
        let mut blocks = crate::checker::merge_verify_blocks(&items);
        assert_eq!(blocks.len(), 1);
        let block = &mut blocks[0];
        let declared_count = block.cases.len();
        assert_eq!(declared_count, 1);

        apply_hostile_expansion(block, &items).expect("expansion within budget");

        let time_now_profiles =
            crate::types::checker::hostile_effects::hostile_profiles_for("Time.now").len();
        let expected_total = declared_count * (1 + time_now_profiles);
        assert_eq!(block.cases.len(), expected_total);
        assert_eq!(block.case_hostile_profiles.len(), expected_total);
        let base_count = block
            .case_hostile_profiles
            .iter()
            .filter(|p| p.is_empty())
            .count();
        assert_eq!(base_count, declared_count);
        let profile_count = block
            .case_hostile_profiles
            .iter()
            .filter(|p| !p.is_empty())
            .count();
        assert_eq!(profile_count, declared_count * time_now_profiles);
    }

    #[test]
    fn cases_form_trace_opts_out_of_effect_side_hostile() {
        // `verify <fn> trace` (no `law`) is a fixture — explicit scenario
        // with one chosen stub. Effect-side hostile would change its
        // semantics from "this scenario" to "every scenario", which the
        // user did not write. The block stays untouched on the effect
        // side; the cases-form `trace` semantics are preserved.
        let src = r#"module M
    effects [Time.now]

fn frozenStub(path: BranchPath, n: Int) -> String
    "2026-01-01T00:00:00Z"

fn currentYear() -> String
    ? "current year"
    ! [Time.now]
    Time.now()

verify currentYear trace
    given clock: Time.now = [frozenStub]
    currentYear().result => "2026-01-01T00:00:00Z"
"#;
        let items = parse_source(src);
        let combos = collect_effect_profile_combinations(
            &crate::checker::merge_verify_blocks(&items)[0],
            &items,
        );
        assert!(
            combos.is_empty(),
            "cases-form trace is a fixture; effect-side hostile must not multiply it"
        );
    }

    /// The fuzz guard, asserted rather than assumed.
    ///
    /// `fuzz/fuzz_targets/verify_runner.rs` calls the runner with
    /// `config: None` and never reads an `aver.toml`, so the budget it runs
    /// under is whatever `CaseBudget::resolve` returns for no config. If that
    /// ever stops being 1M, AFL's hang detector — not the step limit — becomes
    /// the thing that stops a tail-recursive goto-loop, and the corpus turns
    /// into a wall of timeouts.
    #[test]
    fn no_config_runs_at_exactly_the_compiled_default() {
        let budget = CaseBudget::resolve(None, "anyFn", "any/file.av");
        assert_eq!(budget.limit, 1_000_000);
        assert_eq!(budget.default_limit, 1_000_000);
        assert_eq!(budget.raised_by, None);
        assert_eq!(budget, CaseBudget::compiled_default());
    }

    /// The fuzz targets build their parser with `Parser::new`, which never
    /// consults `aver.toml`, so their case-count ceiling is the compiled
    /// default whatever any project says.
    #[test]
    fn a_parser_built_without_a_project_keeps_the_default_ceiling() {
        let src = "module M\n    effects []\n\nfn f(x: Int) -> Int\n    ? \"toy\"\n    x\n\nverify f law big\n    given x: Int = 1..10001\n    f(x) => x\n";
        let error = crate::source::parse_source(src)
            .expect_err("10_001 cases is over the compiled ceiling");
        assert!(error.contains("10001"), "{error}");
        assert!(error.contains("max 10000"), "{error}");

        // And the same source parses once a project raises the ceiling —
        // which is the difference the fuzz path must not inherit.
        crate::source::parse_source_with_verify_max_cases(src, 40_000)
            .expect("a raised ceiling accepts the same source");
    }

    #[test]
    fn apply_hostile_expansion_rejects_over_budget_cartesian() {
        // Stress: pick a `given x: Int` range big enough to clear the
        // hostile cap once value-boundary cases are added but small
        // enough that the parser still accepts it. Effect-side hostile
        // doesn't apply to law form, so this test exercises just the
        // value-side cap path.
        let big_range = crate::config::DEFAULT_VERIFY_MAX_CASES + 50;
        let src = format!(
            "module M\n    effects []\n\nfn f(x: Int) -> Int\n    ? \"toy\"\n    x\n\nverify f law big\n    given x: Int = 1..{}\n    f(x) => x\n",
            big_range
        );
        // The parser may reject the range first (its own cap is also
        // 10_000); either path keeps us safe. Test passes if at least
        // one of the two layers stops the run.
        let parse_result = crate::source::parse_source(&src);
        match parse_result {
            Err(_) => {
                // Parser-side cap fired — fine, that's the first line of
                // defence and the user gets a clear error already.
            }
            Ok(items) => {
                let mut blocks = crate::checker::merge_verify_blocks(&items);
                if let Some(block) = blocks.first_mut() {
                    let res = apply_hostile_expansion(block, &items);
                    assert!(
                        res.is_err(),
                        "expected --hostile cap to reject over-budget expansion"
                    );
                    assert!(
                        res.unwrap_err().contains("more than"),
                        "error should mention the cap"
                    );
                }
            }
        }
    }

    /// Structural guard for the injection path: for EVERY classified
    /// non-Output effect method, a law block over a fn declaring that
    /// effect must get every one of the method's hostile profile stubs
    /// injected as a `TopLevel::FnDef`. Before this guard, the injector
    /// routed method names through a hand-maintained `&'static str`
    /// mapping whose catch-all returned `""` — `Tcp.sendBytes` /
    /// `Tcp.readBytes` / `Tcp.writeBytes` fell through it and their
    /// hostile profiles were silently never injected. Paired with
    /// `hostile_effects::tests::every_classified_non_output_effect_ships_hostile_profiles`
    /// (which forbids empty profile lists), this makes it impossible for
    /// the next new classified effect to vanish from hostile verification
    /// without a test failure.
    #[test]
    fn inject_hostile_stubs_covers_every_classified_non_output_effect() {
        use crate::types::checker::effect_classification::classifications_for_proof_subset;

        for classification in classifications_for_proof_subset() {
            if matches!(classification.dimension, EffectDimension::Output) {
                continue;
            }
            let method = classification.method;
            let src = format!(
                "module M\n    effects [{method}]\n\nfn f() -> Int\n    ? \"toy\"\n    ! [{method}]\n    1\n"
            );
            let mut items = parse_source(&src);
            let blocks = vec![VerifyBlock {
                process_verification: None,
                fn_name: "f".to_string(),
                line: 1,
                cases: vec![],
                case_spans: vec![],
                case_ids: vec![],
                case_givens: vec![],
                case_hostile_origins: vec![],
                case_hostile_profiles: vec![],
                case_reverse_order: vec![],
                kind: VerifyKind::Law(Box::new(VerifyLaw {
                    name: "test".to_string(),
                    givens: vec![],
                    when: None,
                    lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                    rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                    because: Vec::new(),
                    using: None,
                    induction: None,
                    by_plan: None,
                    shrinks: None,
                    sample_guards: vec![],
                })),
                trace: true,
                cases_givens: vec![],
            }];
            inject_hostile_effect_stubs_for_blocks(&mut items, &blocks);
            let fn_names: std::collections::HashSet<String> = items
                .iter()
                .filter_map(|i| match i {
                    TopLevel::FnDef(fd) => Some(fd.name.clone()),
                    _ => None,
                })
                .collect();
            for profile in crate::types::checker::hostile_effects::hostile_profiles_for(method) {
                assert!(
                    fn_names.contains(&profile.stub_fn_name),
                    "hostile profile stub {} for {} was not injected — the injection path \
                     silently dropped a classified effect",
                    profile.stub_fn_name,
                    method
                );
            }
        }
    }

    #[test]
    fn render_hostile_profile_label_joins_pairs() {
        let combo = vec![
            ("Time.now".to_string(), "frozen".to_string()),
            ("Random.int".to_string(), "min".to_string()),
        ];
        assert_eq!(
            render_hostile_profile_label(Some(&combo)),
            Some("Time.now/frozen + Random.int/min".to_string())
        );
        assert_eq!(render_hostile_profile_label(Some(&[])), None);
        assert_eq!(render_hostile_profile_label(None), None);
    }

    /// Since the injection fix (`inject_hostile_effect_stubs_for_blocks`
    /// keys `hostile_profiles_for` on the classified method verbatim),
    /// every profile the expansion assigns has its stub FnDef in the VM.
    /// A miss is a pipeline bug — the runner must fail loudly instead of
    /// silently running the "hostile" case against the live provider.
    #[test]
    #[should_panic(
        expected = "hostile profile stub `__hostile_Time_now_frozen` for effect `Time.now` is missing"
    )]
    fn missing_hostile_stub_fn_is_a_hard_error() {
        let src = "module M\n    effects []\n\nfn f() -> Int\n    ? \"toy\"\n    1\n";
        let mut items = parse_source(src);
        crate::ir::pipeline::resolve(&mut items);
        let mut arena = Arena::new();
        vm::register_service_types(&mut arena);
        let symbol_table = crate::ir::SymbolTable::build(&items, &[]);
        let resolved_items = crate::ir::hir::resolve_program(&symbol_table, &items);
        let (code, globals) = vm::compile_program_with_modules(
            &resolved_items,
            &symbol_table,
            &mut arena,
            None,
            "missing_stub_test.av",
            None,
        )
        .expect("compile");
        let machine = vm::VM::new(code, globals, arena);

        // A hostile-expanded case referencing a profile whose stub was
        // never injected (nothing named `__hostile_Time_now_frozen`
        // exists in the program above).
        let block = VerifyBlock {
            process_verification: None,
            fn_name: "f".to_string(),
            line: 1,
            cases: vec![],
            case_spans: vec![],
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins: vec![],
            case_hostile_profiles: vec![vec![("Time.now".to_string(), "frozen".to_string())]],
            case_reverse_order: vec![],
            kind: VerifyKind::Law(Box::new(VerifyLaw {
                name: "test".to_string(),
                givens: vec![],
                when: None,
                lhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                rhs: Spanned::bare(Expr::Literal(Literal::Unit)),
                because: Vec::new(),
                using: None,
                induction: None,
                by_plan: None,
                shrinks: None,
                sample_guards: vec![],
            })),
            trace: false,
            cases_givens: vec![],
        };
        let _ = build_case_oracle_stubs(
            &machine,
            &block,
            0,
            &crate::capability::CapabilityRegistry::default(),
        );
    }

    #[cfg(unix)]
    #[test]
    fn costly_glob_key_keeps_the_written_name_of_a_symlinked_file() {
        let dir = std::env::temp_dir().join(format!(
            "aver_costly_key_symlink_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0)
        ));
        std::fs::create_dir_all(dir.join("src")).expect("create src");
        std::fs::write(dir.join("src/real.av"), "module Real\n").expect("write real.av");
        std::os::unix::fs::symlink(dir.join("src/real.av"), dir.join("main.av")).expect("link");
        std::os::unix::fs::symlink(&dir, dir.join("alias")).expect("link dir");
        let file = dir.join("main.av").to_string_lossy().to_string();
        // Spelled under the root as text: the written name, no filesystem.
        assert_eq!(
            costly_glob_key(&file, Some(&dir.to_string_lossy())),
            "main.av"
        );
        // Spelled under an alias of the root: the directory is resolved, the
        // file name is not, so the symlinked source keeps the name its glob names.
        let alias = dir.join("alias").to_string_lossy().to_string();
        assert_eq!(costly_glob_key(&file, Some(&alias)), "main.av");
        std::fs::remove_dir_all(&dir).ok();
    }

    #[test]
    fn costly_glob_key_keeps_a_relative_file_as_written() {
        assert_eq!(costly_glob_key("main.av", Some(".")), "main.av");
        assert_eq!(costly_glob_key("./main.av", Some(".")), "main.av");
        assert_eq!(costly_glob_key("corpus/a.av", Some(".")), "corpus/a.av");
        assert_eq!(
            costly_glob_key("main.av", Some("/somewhere/else")),
            "main.av"
        );
    }

    #[cfg(unix)]
    #[test]
    fn costly_glob_key_anchors_two_spellings_of_one_directory() {
        let dir = std::env::temp_dir().join(format!(
            "aver_costly_key_alias_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0)
        ));
        std::fs::create_dir_all(dir.join("real")).expect("create real");
        std::fs::write(dir.join("real/main.av"), "module Main\n").expect("write main.av");
        std::os::unix::fs::symlink(dir.join("real"), dir.join("alias")).expect("link dir");
        let base = dir.join("alias").to_string_lossy().to_string();
        let file = dir.join("real/main.av").to_string_lossy().to_string();
        // The spellings do not line up as text; the filesystem says they are one place.
        assert_eq!(costly_glob_key(&file, Some(&base)), "main.av");
        std::fs::remove_dir_all(&dir).ok();
    }

    #[test]
    fn costly_glob_key_compares_a_path_that_is_not_on_disk_as_text() {
        assert_eq!(costly_glob_key("/nowhere/x.av", Some("/nowhere")), "x.av");
        assert_eq!(
            costly_glob_key("/elsewhere/x.av", Some("/nowhere")),
            "/elsewhere/x.av"
        );
        assert_eq!(costly_glob_key("x.av", None), "x.av");
    }
}
