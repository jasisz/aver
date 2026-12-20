use std::collections::HashSet;

use super::expr::aver_name_to_lean;
use super::fuel::{
    contract_lex_params_rank, detect_simple_string_pos_skip_literal,
    emit_fuelized_int_ascending_fn, emit_fuelized_int_countdown_fn,
    emit_fuelized_mutual_int_countdown_group, emit_fuelized_mutual_sizeof_group,
    emit_fuelized_mutual_string_pos_group, emit_fuelized_string_pos_fn,
    emit_nat_linear_recurrence_fn, emit_native_guarded_int_countdown_fn,
    emit_native_mutual_sizeof_group,
};
use super::is_pure_fn;
use super::lex_list::emit_native_mutual_lex_list_wf_group;
use super::recurrence::detect_second_order_int_linear_recurrence;
use super::render::{emit_fn_params, sanitize_doc};
use super::types::type_annotation_to_lean;
use crate::ast::*;
use crate::codegen::CodegenContext;

/// Emit a Lean 4 function definition from an Aver FnDef.
/// Returns `None` if the function should be skipped (effectful, main).
pub fn emit_fn_def(
    fd: &FnDef,
    recursive_fns: &HashSet<String>,
    ctx: &CodegenContext,
) -> Option<String> {
    if !is_pure_fn(fd) {
        return None;
    }

    let mut lines = Vec::new();

    // Doc comment from description
    if let Some(desc) = &fd.desc {
        lines.push(format!("/-- {} -/", sanitize_doc(desc)));
    }

    let is_recursive = recursive_fns.contains(&fd.name);
    let fn_name = aver_name_to_lean(&fd.name);

    // Parameters — lifted fn keeps the plain function type for oracle
    // bindings; the subtype constraint is enforced at the lemma level
    // (`∀ rng : RandomIntInBounds, ...`) where it bites the universal
    // claim. Threading the subtype through the operational signature
    // would force every sample binding (`theorem ..._sample_1`) to
    // wrap concrete stubs in `⟨stub, by sorry⟩`, since most user
    // stubs (e.g. `counterStub : fn p n min max := n + min`) only
    // satisfy the bound at specific `(min, max)` pairs and `decide`
    // can't discharge the `∀ min max` quantifier. Sound for the
    // universal lemma, executable for the concrete sample — that's
    // the trade.
    let params = emit_fn_params(&fd.params);

    // Return type
    let ret_type = if fd.return_type.is_empty() {
        "Unit".to_string()
    } else {
        type_annotation_to_lean(&fd.return_type)
    };

    // partial for recursive functions
    let prefix = if is_recursive { "partial " } else { "" };

    lines.push(format!(
        "{}def {} {} : {} :=",
        prefix, fn_name, params, ret_type
    ));
    lines.push(emit_fn_body_for(fd, &fd.body, ctx));

    Some(lines.join("\n"))
}

/// `true` when a self-call passes, at `index`, a local that the body also
/// matches on, as `sorted` does with `[y, ..z] -> match z` and `sorted(z)`.
/// Lean's structural equations for that shape make `simp` loop on the nested
/// cons, so such a function keeps its length measure.
fn recursive_arg_rematched(fd: &FnDef, index: usize) -> bool {
    use crate::codegen::recursion::detect::{call_matches, collect_calls_from_body, local_name_of};
    let rec_args: HashSet<&str> = collect_calls_from_body(fd.body.as_ref())
        .into_iter()
        .filter(|(name, _)| call_matches(name, &fd.name))
        .filter_map(|(_, args)| args.get(index).and_then(|a| local_name_of(a)))
        .collect();
    if rec_args.is_empty() {
        return false;
    }
    let mut rematched = false;
    for stmt in fd.body.stmts() {
        let (Stmt::Binding(_, _, expr) | Stmt::Expr(expr)) = stmt;
        crate::call_graph::walk_expr(expr, &mut |node| {
            if let Expr::Match { subject, .. } = node
                && local_name_of(subject).is_some_and(|name| rec_args.contains(name))
            {
                rematched = true;
            }
        });
    }
    rematched
}

/// Proof-mode function emission. Reads the contract decision from
/// `ctx.proof_ir.fn_contracts` and dispatches to the matching emit fn
/// (native guarded, fuel-encoded, pair-state Nat worker, etc.). Falls
/// back to plain `def` emission when no contract is present (non-
/// recursive fn).
pub fn emit_fn_def_proof(fd: &FnDef, ctx: &CodegenContext) -> Option<String> {
    if !is_pure_fn(fd) {
        return None;
    }
    if let Some(native) = emit_native_mutual_sizeof_group(&[fd], ctx) {
        return Some(native);
    }

    if let Some(crate::ir::RecursionContract::ExplicitShrinks { entries, .. }) =
        crate::codegen::common::find_fn_contract_for_fn(ctx, fd).and_then(|c| c.recursion.as_ref())
    {
        let mut lines = vec![explicit_shrinks_support(fd, ctx)];
        let measure_type =
            (entries.len() > 1).then(|| format!("{}ShrinksMeasure", aver_name_to_lean(&fd.name)));
        if let Some(name) = &measure_type {
            lines.extend(explicit_shrinks_measure_support(name, entries.len()));
            lines.push(String::new());
        }
        if let Some(desc) = &fd.desc {
            lines.push(format!("/-- {} -/", sanitize_doc(desc)));
        }
        let ret_type = if fd.return_type.is_empty() {
            "Unit".to_string()
        } else {
            type_annotation_to_lean(&fd.return_type)
        };
        lines.push(format!(
            "def {} {} : {} :=",
            aver_name_to_lean(&fd.name),
            emit_fn_params(&fd.params),
            ret_type
        ));
        lines.push(emit_fn_body_for(fd, &fd.body, ctx));
        lines.push(format!(
            "termination_by {}",
            explicit_shrinks_measure(entries, ctx, measure_type.as_deref())
        ));
        lines.extend(explicit_shrinks_decreasing(fd, entries, ctx, "  "));
        return Some(lines.join("\n"));
    }

    if let Some(crate::ir::RecursionContract::WellFoundedSequenceGap { sequence, bound }) =
        crate::codegen::common::find_fn_contract_for_fn(ctx, fd).and_then(|c| c.recursion.as_ref())
    {
        let mut lines = Vec::new();
        if let Some(desc) = &fd.desc {
            lines.push(format!("/-- {} -/", sanitize_doc(desc)));
        }
        lines.push(format!(
            "def {} {} : {} :=",
            aver_name_to_lean(&fd.name),
            emit_fn_params(&fd.params),
            type_annotation_to_lean(&fd.return_type)
        ));
        lines.push(emit_fn_body_for(fd, &fd.body, ctx));
        lines.push(format!(
            "termination_by ({} - ({}.length : Int)).toNat",
            aver_name_to_lean(bound),
            aver_name_to_lean(sequence)
        ));
        let simplify = if fd
            .params
            .iter()
            .any(|(name, ty)| name == sequence && ty == "String")
        {
            "simp_all [String.add_eq_append, String.length, String.toList_append]"
        } else {
            "simp_all only [List.length_append, List.length_cons, List.length_nil]"
        };
        lines.push(format!("decreasing_by\n  all_goals ({simplify}; omega)"));
        return Some(lines.join("\n"));
    }

    // LinearRecurrence2 — dedicated `RecursionContract::LinearRecurrence2`
    // marker. Backend still calls `detect_second_order_int_linear_
    // recurrence` to extract base cases + coefficients; the contract
    // just signals "this fn lowers as pair-state Nat worker, not fuel".
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && matches!(
            contract.recursion,
            Some(crate::ir::RecursionContract::LinearRecurrence2)
        )
        && let Some(shape) = detect_second_order_int_linear_recurrence(fd)
    {
        return Some(emit_nat_linear_recurrence_fn(fd, &shape, ctx));
    }

    // IntCountdown now reads through ProofIR's `Fuel { NatAbsPlusOne }`
    // contract. Fuel encoding stays — native `termination_by n.natAbs`
    // would require `(n - 1).natAbs < n.natAbs` which only holds for
    // `n > 0`; Aver bodies don't always clamp to non-negative before
    // recursing (fibTR sans-guard relies on its caller). Fuel
    // sidesteps the issue.
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && let Some(crate::ir::RecursionContract::Fuel { fuel_metric }) =
            contract.recursion.as_ref()
    {
        let (param, floor) = match fuel_metric {
            crate::ir::FuelMetric::NatAbsPlusOne { param } => (Some(param), None),
            crate::ir::FuelMetric::NatAbsOrFloorDistance { param, floor } => {
                (Some(param), Some(floor))
            }
            _ => (None, None),
        };
        if let Some(param_index) =
            param.and_then(|param| fd.params.iter().position(|(n, _)| n == param))
        {
            return Some(emit_fuelized_int_countdown_fn(fd, ctx, param_index, floor));
        }
    }

    // WellFoundedToNat — native well-founded def on `param.toNat`.
    // An Int counted toward zero under guards implying it is positive,
    // every self-call subtracting a literal or dividing by one (see the
    // contract docs). The kernel
    // re-checks the measure through `decreasing_by`: the branch
    // hypotheses of the emitted if/else chain land in the decreasing
    // goals' context, `simp [<wrapper>, Except.withDefault]` reduces
    // the literal-divisor zero-guard, and `omega` (which understands
    // `Int.toNat` and ediv by literals) closes the strict decrease.
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && let Some(crate::ir::RecursionContract::WellFoundedToNat { param, divisions }) =
            contract.recursion.as_ref()
    {
        let mut lines = Vec::new();
        if let Some(desc) = &fd.desc {
            lines.push(format!("/-- {} -/", sanitize_doc(desc)));
        }
        let fn_name = aver_name_to_lean(&fd.name);
        let params = emit_fn_params(&fd.params);
        let ret_type = if fd.return_type.is_empty() {
            "Unit".to_string()
        } else {
            type_annotation_to_lean(&fd.return_type)
        };
        lines.push(format!("def {} {} : {} :=", fn_name, params, ret_type));
        lines.push(emit_fn_body_for(fd, &fd.body, ctx));
        lines.push(format!("termination_by {}.toNat", aver_name_to_lean(param)));
        lines.push("decreasing_by".to_string());
        if divisions.is_empty() {
            lines.push("  all_goals omega".to_string());
        } else {
            let mut unfold: Vec<String> = Vec::new();
            for helper in divisions
                .iter()
                .filter_map(|shrink| shrink.helper_fn.as_ref())
            {
                let helper = aver_name_to_lean(helper);
                if !unfold.contains(&helper) {
                    unfold.push(helper);
                }
            }
            unfold.push("Except.withDefault".to_string());
            lines.push(format!(
                "  all_goals (simp [{}] <;> omega)",
                unfold.join(", ")
            ));
        }
        return Some(lines.join("\n"));
    }

    // IntCountdownGuarded now reads through ProofIR — the lowerer
    // populates `ctx.proof_ir.fn_contracts` with a `Native` contract
    // whose `precondition` + `body` carry everything the emit needs.
    // Other RecursionPlan variants still flow through `recursion_plan`
    // directly; Step 7+ migrates them one shape at a time.
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && let Some(crate::ir::RecursionContract::Native {
            precondition,
            measure: crate::ir::Measure::NatAbsInt { param },
            body,
            ..
        }) = contract.recursion.as_ref()
    {
        // Measure binds the countdown param by name; map back to the
        // arg-position index the emit fn expects. Falls through if the
        // param somehow vanished (shouldn't happen — populator just
        // pulled it from fd.params).
        if let Some(param_index) = fd.params.iter().position(|(n, _)| n == param) {
            let precondition_clauses: Vec<crate::ast::Spanned<crate::ir::hir::ResolvedExpr>> =
                precondition.iter().map(|p| p.expr.clone()).collect();
            return Some(emit_native_guarded_int_countdown_fn(
                fd,
                ctx,
                param_index,
                body.base_arm_literal,
                &body.base_arm_body,
                &body.wildcard_arm_body,
                &precondition_clauses,
            ));
        }
    }

    // IntAscending reads `Fuel { BoundMinusParamNatAbsPlusOne }`.
    // The bound stays as `Spanned<Expr>` in the contract; backend
    // renders it through `bound_expr_to_lean` here.
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && let Some(crate::ir::RecursionContract::Fuel {
            fuel_metric: crate::ir::FuelMetric::BoundMinusParamNatAbsPlusOne { param, bound },
        }) = contract.recursion.as_ref()
        && let Some(param_index) = fd.params.iter().position(|(n, _)| n == param)
    {
        let bound_lean = super::bound_expr_to_lean(bound);
        return Some(emit_fuelized_int_ascending_fn(
            fd,
            ctx,
            param_index,
            &bound_lean,
        ));
    }

    // SizeOfStructural — `Fuel { SizeOfPlusOne }`. The classifier only assigns
    // this contract when the recursion strictly shrinks a recursive sub-term
    // binder (`supports_single_sizeof_structural`), i.e. it is genuine
    // structural recursion on the user ADT's immediate sub-fields. Lean's
    // equation compiler accepts exactly that natively, so we emit a plain `def`
    // (fall through below) and let Lean infer structural termination — NO fuel.
    //
    // This is strictly better than the old fuel helper: a plain structural `def`
    // has DEFINITIONAL recursive equations (`height (Node l y r) = …` is `rfl`),
    // whereas a fuel counter destroys that (the fuel arg on a child differs from
    // the child's own measure, so `simp [f]`/`omega` can't unfold it for
    // symbolic/universal proofs — the very reason fuel forced the universal law
    // to be skipped, Issue #128). Empirically (Lean 4.15) naive structural also
    // covers mutual / accumulator / lexicographic recursion; only recursion
    // hidden inside a higher-order container combinator (e.g. `kids.map f` over a
    // nested-recursive field) needs an explicit well-founded measure, and that
    // shape is never classified SizeOfStructural.
    //
    // The Peano-lift case already fell through here for the same reason
    // (`recurses_on_peano` → structural on `Nat.rec`); it now shares the path.

    // StringPosAdvance — `Fuel { StringLenMinusPos { string, pos } }`.
    // Lean's emit reads the params from fd.params directly so the
    // contract just acts as the dispatch signal.
    //
    // GRADUATION: the simple SKIP shape (`match charAtAv s pos { none =>
    // pos; some c => match c { <lit> => self(s, pos+1) …; _ => pos } }`,
    // recognized by `detect_simple_string_pos_skip_literal`) emits a
    // native fuel-free `def` with `termination_by (s.length - pos)` so
    // Lean derives a real `<fn>.induct` for the `fun_induction` law rung.
    // The tight recognizer IS the fail-closed floor: it fires only where
    // every self-call sits under the outer `charAtAv s pos = some`
    // guard, which forces `pos.toNat < s.length` — the exact fact the
    // `decreasing_by` needs. Any other string-position shape (unbounded
    // advance, carried-param scanner, mutual clique) keeps the fuel
    // wrapper, since a native `def` cannot sorry-floor its termination.
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)
        && matches!(
            contract.recursion,
            Some(crate::ir::RecursionContract::Fuel {
                fuel_metric: crate::ir::FuelMetric::StringLenMinusPos { .. },
            })
        )
    {
        if detect_simple_string_pos_skip_literal(fd).is_some()
            && let Some(native) = emit_native_string_pos_skip_fn(fd, ctx)
        {
            return Some(native);
        }
        return Some(emit_fuelized_string_pos_fn(fd, ctx));
    }

    let mut lines = Vec::new();
    if let Some(desc) = &fd.desc {
        lines.push(format!("/-- {} -/", sanitize_doc(desc)));
    }

    let fn_name = aver_name_to_lean(&fd.name);
    let params = emit_fn_params(&fd.params);
    let ret_type = if fd.return_type.is_empty() {
        "Unit".to_string()
    } else {
        type_annotation_to_lean(&fd.return_type)
    };
    lines.push(format!("def {} {} : {} :=", fn_name, params, ret_type));
    lines.push(emit_fn_body_for(fd, &fd.body, ctx));

    // termination_by/decreasing_by suffix for the few contract shapes
    // that need explicit Lean termination hints (rest are no-ops —
    // their emit fns already wrote them, or Lean's elaborator infers).
    if let Some(contract) = crate::codegen::common::find_fn_contract_for_fn(ctx, fd) {
        match contract.recursion.as_ref() {
            Some(crate::ir::RecursionContract::Fuel {
                fuel_metric: crate::ir::FuelMetric::Lex { params, rank: 0 },
            }) if params.len() == 1 => {
                // MutualIntCountdown — every member counts down the
                // shared first-Int param.
                let lean_param = aver_name_to_lean(&params[0]);
                lines.push(format!("termination_by Int.natAbs {}", lean_param));
                lines.push("decreasing_by".to_string());
                lines.push("  omega".to_string());
            }
            Some(crate::ir::RecursionContract::Fuel {
                fuel_metric: crate::ir::FuelMetric::SeqLenPlusOne { param },
            }) => {
                // The shared length contract covers both literal cons tails
                // and computed non-growing slices. Only the scoped literal-
                // tail recognizer justifies Lean's structural recursor; slices
                // retain their kernel-checked length measure. Avoid the extra
                // well-founded proof reductions on every literal-tail step.
                let lean_param = aver_name_to_lean(param);
                let structural =
                    crate::codegen::recursion::detect::single_list_structural_param_index(fd)
                        .is_some_and(|index| {
                            fd.params[index].0 == *param && !recursive_arg_rematched(fd, index)
                        });
                if structural {
                    lines.push(format!("termination_by structural {}", lean_param));
                } else {
                    lines.push(format!("termination_by {}.length", lean_param));
                    lines.push("decreasing_by".to_string());
                    lines.push(format!("  {}", super::lex_list::CHECKED_LIST_DECREASE));
                }
            }
            _ => {}
        }
    }

    Some(lines.join("\n"))
}

fn explicit_shrinks_measure(
    entries: &[crate::ast::Spanned<crate::ir::hir::ResolvedExpr>],
    ctx: &CodegenContext,
    measure_type: Option<&str>,
) -> String {
    let rendered: Vec<String> = entries
        .iter()
        .map(|entry| format!("({}).toNat", super::super::expr::emit_expr(entry, ctx)))
        .collect();
    match rendered.as_slice() {
        [only] => only.clone(),
        _ => format!(
            "{}.mk ({})",
            measure_type.expect("a multi-entry measure has a private wrapper"),
            rendered.join(", ")
        ),
    }
}

fn explicit_shrinks_measure_support(name: &str, arity: usize) -> Vec<String> {
    debug_assert!(arity > 1);
    let ty = std::iter::repeat_n("Nat", arity)
        .collect::<Vec<_>>()
        .join(" × ");
    let mut relation = "Nat.lt_wfRel".to_string();
    for _ in 1..arity {
        relation = format!("Prod.lex Nat.lt_wfRel ({relation})");
    }
    vec![
        format!("private structure {name} where"),
        format!("  val : {ty}"),
        String::new(),
        format!("private instance : WellFoundedRelation {name} :="),
        format!("  invImage {name}.val ({relation})"),
    ]
}

fn explicit_shrinks_decreasing(
    fd: &FnDef,
    entries: &[crate::ast::Spanned<crate::ir::hir::ResolvedExpr>],
    ctx: &CodegenContext,
    indent: &str,
) -> Vec<String> {
    let mut ids = HashSet::new();
    for entry in entries {
        super::super::decl_order::collect_resolved_fn_refs(entry, &mut ids);
    }
    let helpers: Vec<String> = ids
        .into_iter()
        .map(|id| super::super::expr::user_fn_path(id, ctx))
        .collect();
    let simplify = if helpers.is_empty() {
        "try simp_all".to_string()
    } else {
        format!("try simp_all [{}]", helpers.join(", "))
    };
    let evidence = explicit_shrinks_script(fd, ctx)
        .and_then(|script| super::super::proof_steps::termination_support(script, ctx).ok())
        .map(|(_, name)| {
            let args = fd
                .params
                .iter()
                .map(|(n, _)| {
                    format!(
                        "(by first | exact {} | exact default)",
                        aver_name_to_lean(n)
                    )
                })
                .collect::<Vec<_>>()
                .join(" ");
            let guard =
                explicit_shrinks_script(fd, ctx).is_some_and(|s| s.obligation.premise.is_some());
            let when = if guard {
                " (by first | assumption | (simp_all <;> omega))"
            } else {
                ""
            };
            // Lean omits a fixed parameter that the decreasing goal does not
            // read, and then any value of its type gives the same condition.
            // Where the type has none to offer, the tactics below must prove
            // the smaller goal themselves or the build fails.
            format!("{indent}    try have h_aver_decrease := {name} {args}{when}")
        });
    let mut lines = vec![
        format!("{indent}decreasing_by"),
        format!("{indent}  all_goals"),
        format!("{indent}    simp_wf"),
    ];
    lines.extend(evidence);
    lines.extend([
        format!("{indent}    {simplify}"),
        format!("{indent}    first"),
        format!(
            "{indent}    | ((repeat first | apply Prod.Lex.right | apply Prod.Lex.left); omega)"
        ),
        // Which entry gets smaller may depend on the values.
        format!("{indent}    | (simp only [Prod.lex_def, sizeOf_nat]; omega)"),
    ]);
    lines
}

fn explicit_shrinks_script<'a>(
    fd: &FnDef,
    ctx: &'a CodegenContext,
) -> Option<&'a crate::ir::proof_steps::Script> {
    let id = crate::codegen::common::fn_id_for_decl(ctx, fd)?;
    ctx.proof_ir
        .law_theorems
        .iter()
        .find(|t| {
            t.fn_id == id
                && t.termination.is_some()
                && t.using.as_ref().is_some_and(|names| !names.is_empty())
        })?
        .steps
        .as_ref()
}

fn explicit_shrinks_support(fd: &FnDef, ctx: &CodegenContext) -> String {
    explicit_shrinks_script(fd, ctx)
        .and_then(|script| super::super::proof_steps::termination_support(script, ctx).ok())
        .map(|(code, _)| code)
        .unwrap_or_default()
}

fn emit_explicit_shrinks_mutual_group(fns: &[&FnDef], ctx: &CodegenContext) -> Option<String> {
    let contracts: Option<Vec<_>> = fns
        .iter()
        .map(|fd| {
            let contract = crate::codegen::common::find_fn_contract_for_fn(ctx, fd)?;
            match contract.recursion.as_ref()? {
                crate::ir::RecursionContract::ExplicitShrinks { entries, .. } => Some(entries),
                _ => None,
            }
        })
        .collect();
    let contracts = contracts?;
    let arity = contracts.first()?.len();
    let measure_type = (arity > 1).then(|| {
        format!(
            "{}ShrinksMeasure",
            aver_name_to_lean(&fns.first().expect("nonempty mutual group").name)
        )
    });
    let mut lines = Vec::new();
    if let Some(name) = &measure_type {
        lines.extend(explicit_shrinks_measure_support(name, arity));
        lines.push(String::new());
    }
    lines.extend(fns.iter().map(|fd| explicit_shrinks_support(fd, ctx)));
    lines.push("mutual".to_string());
    for (fd, entries) in fns.iter().zip(contracts) {
        let ret_type = if fd.return_type.is_empty() {
            "Unit".to_string()
        } else {
            type_annotation_to_lean(&fd.return_type)
        };
        lines.push(format!(
            "  def {} {} : {} :=",
            aver_name_to_lean(&fd.name),
            emit_fn_params(&fd.params),
            ret_type
        ));
        for line in emit_fn_body_for(fd, &fd.body, ctx).lines() {
            lines.push(format!("  {line}"));
        }
        lines.push(format!(
            "  termination_by {}",
            explicit_shrinks_measure(entries, ctx, measure_type.as_deref())
        ));
        lines.extend(explicit_shrinks_decreasing(fd, entries, ctx, "  "));
        lines.push(String::new());
    }
    lines.push("end".to_string());
    Some(lines.join("\n"))
}

/// Native (fuel-free) emission for a graduated single-fn string-position
/// SKIP scanner (the skipWs shape). Gated upstream by
/// [`detect_simple_string_pos_skip_literal`], so the whole body is
/// `match charAtAv s pos { none => pos; some c => match c { <lit> =>
/// self(s, pos+1) …; _ => pos } }` and every recursive call sits under
/// the outer `charAtAv s pos = some c` guard on the SAME `(s, pos)`.
///
/// Two moves make Lean accept the native def:
///  1. The outer `charAtAv` match is named (`match hc_scan : …`). Lean
///     drops the discriminant equation under a plain `match`, so
///     `decreasing_by` would otherwise not see `charAtAv s pos = some c`.
///     The general match emitter only names Ident/Attr subjects (not the
///     `charAtAv` FnCall), so we inject the binder on the sole outer
///     `match String.charAtAv` line here.
///  2. `decreasing_by` cites the prelude's `String.charAt_some_bounds`
///     to turn that equation into `pos.toNat < s.toList.length`, then
///     `omega` closes the strict decrease of `s.toList.length - pos.toNat`.
///
/// Result: a real `<fn>.induct`, which the `fun_induction` law rung
/// (unavailable to the fuel wrapper's non-recursive `.induct`) uses to
/// close universal progress laws.
fn emit_native_string_pos_skip_fn(fd: &FnDef, ctx: &CodegenContext) -> Option<String> {
    let fn_name = aver_name_to_lean(&fd.name);
    let params = emit_fn_params(&fd.params);
    let ret_type = if fd.return_type.is_empty() {
        "Unit".to_string()
    } else {
        type_annotation_to_lean(&fd.return_type)
    };
    let s = aver_name_to_lean(&fd.params[0].0);
    let pos = aver_name_to_lean(&fd.params[1].0);

    // Native self-calls (no fuel rewrite); Lean's wf compiler handles the
    // recursion once `termination_by`/`decreasing_by` are supplied.
    let body_str = emit_fn_body_for(fd, &fd.body, ctx);
    // FAIL-CLOSED: the `decreasing_by` reads `charAtAv s pos = some c` off a
    // named discriminant, so the sole outer `match String.charAtAv` must be
    // renamed to `match hc_scan : String.charAtAv`. Verify the substitution
    // target occurs EXACTLY once before injecting: zero occurrences (no-op
    // rename) or several (only the first renamed) both yield a native def
    // whose `decreasing_by` cannot see the bound and hard-errors. On any
    // other count, decline graduation and let the caller stay fueled — a
    // fuel wrapper always builds, a mis-injected native def does not.
    if body_str.matches("match String.charAtAv").count() != 1 {
        return None;
    }
    // Name the sole outer `charAtAv` discriminant so its `= some c`
    // equation reaches `decreasing_by`.
    let body_named = body_str.replacen(
        "match String.charAtAv",
        "match hc_scan : String.charAtAv",
        1,
    );

    let mut lines = Vec::new();
    if let Some(desc) = &fd.desc {
        lines.push(format!("/-- {} -/", sanitize_doc(desc)));
    }
    lines.push(format!("def {} {} : {} :=", fn_name, params, ret_type));
    lines.push(body_named);
    lines.push(format!(
        "termination_by ({}.toList.length - {}.toNat)",
        s, pos
    ));
    lines.push("decreasing_by".to_string());
    lines.push("  all_goals (".to_string());
    lines.push(format!(
        "    obtain ⟨h0, hlt⟩ := String.charAt_some_bounds {} {} _ hc_scan",
        s, pos
    ));
    lines.push("    omega)".to_string());
    Some(lines.join("\n"))
}

/// Emit a Lean fn body.
fn emit_fn_body(body: &crate::ir::hir::ResolvedFnBody, ctx: &CodegenContext) -> String {
    use crate::ir::hir::ResolvedStmt;
    let stmts = body.stmts();
    let mut lines = Vec::new();
    for (i, stmt) in stmts.iter().enumerate() {
        let is_last = i == stmts.len() - 1;
        match stmt {
            ResolvedStmt::Binding { name, value, .. } => {
                lines.push(format!(
                    "  let {} := {}",
                    aver_name_to_lean(name),
                    super::expr::emit_expr(value, ctx)
                ));
            }
            ResolvedStmt::Expr(expr) => {
                if is_last {
                    lines.push(format!("  {}", super::expr::emit_expr(expr, ctx)));
                } else {
                    lines.push(format!("  let _ := {}", super::expr::emit_expr(expr, ctx)));
                }
            }
        }
    }
    lines.join("\n")
}

pub(super) fn emit_fn_body_for(fd: &FnDef, body: &FnBody, ctx: &CodegenContext) -> String {
    let fn_id = crate::codegen::common::fn_id_for_emitted_decl(ctx, fd)
        .expect("Lean function emission requires a registered FnId");
    let rfd = ctx
        .resolved_program
        .fn_by_id(fn_id)
        .expect("Lean source declaration requires a resolved-program twin");

    // `?` reaches Lean as the `match` the steps read too.
    let expanded = crate::codegen::proof_lower::try_match::expand(body);
    let body = expanded.as_ref().unwrap_or(body);
    let is_canonical_source = ctx
        .fn_defs
        .iter()
        .chain(ctx.modules.iter().flat_map(|module| module.fn_defs.iter()))
        .any(|source| std::ptr::eq(source, fd) && std::ptr::eq(source.body.as_ref(), body));
    let rewritten_body;
    let resolved_body = if is_canonical_source {
        rfd.body.as_ref()
    } else {
        let active = ctx.active_module_scope();
        rewritten_body = ctx.resolve_rewritten_fn_body(body, active.as_deref());
        &rewritten_body
    };
    // Named match equations exist for well-founded recursion only: the
    // `decreasing_by` script needs `h_NN : ident = pattern` to relate the
    // recursive argument to the matched constructor. A nonrecursive body is
    // emitted the same way whether or not a law is stated about it, so
    // writing a law never changes the definition it is about, and every proof
    // that opens the function sees the same plain matcher (#1404). A rung that
    // wants a constructor equation introduces one on the tactic side (`split`
    // supplies `heq : ident = pattern` per branch on a plain `match`).
    let previous = ctx
        .lean_match_equations
        .replace(ctx.recursive_fns.contains(&fn_id));
    let emitted = emit_fn_body(resolved_body, ctx);
    ctx.lean_match_equations.set(previous);
    emitted
}

/// Emit mutual recursion group wrapped in `mutual ... end`.
pub fn emit_mutual_group(fns: &[&FnDef], ctx: &CodegenContext) -> String {
    let mut lines = Vec::new();
    lines.push("mutual".to_string());
    for fd in fns {
        if !is_pure_fn(fd) {
            continue;
        }
        if let Some(desc) = &fd.desc {
            lines.push(format!("  /-- {} -/", sanitize_doc(desc)));
        }
        let fn_name = aver_name_to_lean(&fd.name);
        let params = emit_fn_params(&fd.params);
        let ret_type = if fd.return_type.is_empty() {
            "Unit".to_string()
        } else {
            type_annotation_to_lean(&fd.return_type)
        };
        // #17: All functions in mutual blocks need `partial` for termination
        lines.push(format!(
            "  partial def {} {} : {} :=",
            fn_name, params, ret_type
        ));
        let body = emit_fn_body_for(fd, &fd.body, ctx);
        // Indent body by 2 more spaces
        for line in body.lines() {
            lines.push(format!("  {}", line));
        }
        lines.push(String::new());
    }
    lines.push("end".to_string());
    lines.join("\n")
}

/// Select the native mutual definition once for both emission and law equations.
/// A rejected group keeps its fuel semantics and must remain opaque to reasons.
pub(in crate::codegen::lean) fn emit_native_mutual_group(
    fns: &[&FnDef],
    ctx: &CodegenContext,
) -> Option<String> {
    if let Some(code) = super::int_phase::emit_native_int_phase_group(fns, ctx) {
        return Some(code);
    }
    if !fns
        .iter()
        .all(|fd| is_pure_fn(fd) && matches!(contract_lex_params_rank(ctx, fd), Some(([], _))))
    {
        return None;
    }
    emit_native_mutual_sizeof_group(fns, ctx)
        .or_else(|| emit_native_mutual_lex_list_wf_group(fns, ctx))
}

/// Proof-mode mutual recursion emission with optional group-level termination.
pub fn emit_mutual_group_proof(fns: &[&FnDef], ctx: &CodegenContext) -> String {
    if let Some(code) = emit_explicit_shrinks_mutual_group(fns, ctx) {
        return code;
    }
    if let Some(code) = emit_native_mutual_group(fns, ctx) {
        return code;
    }
    // Distinguish mutual SCC shapes by the Lex params vector:
    //   `[p]` rank 0  → MutualIntCountdown
    //   `[s, pos]`    → MutualStringPosAdvance
    //   `[]` rank >=1 → MutualSizeOfRanked
    let all_int_countdown = fns.iter().all(|fd| {
        matches!(
            contract_lex_params_rank(ctx, fd),
            Some((params, 0)) if params.len() == 1
        )
    });
    if all_int_countdown {
        return emit_fuelized_mutual_int_countdown_group(fns, ctx);
    }

    let all_string_pos = fns.iter().all(|fd| {
        matches!(
            contract_lex_params_rank(ctx, fd),
            Some((params, _)) if params.len() == 2
        )
    });
    if all_string_pos {
        return emit_fuelized_mutual_string_pos_group(fns, ctx);
    }

    let all_sizeof = fns.iter().all(|fd| {
        matches!(
            contract_lex_params_rank(ctx, fd),
            Some((params, _)) if params.is_empty()
        )
    });
    if all_sizeof {
        return emit_fuelized_mutual_sizeof_group(fns, ctx);
    }

    let mut lines = Vec::new();
    lines.push("mutual".to_string());
    for fd in fns {
        if !is_pure_fn(fd) {
            continue;
        }
        if let Some(desc) = &fd.desc {
            lines.push(format!("  /-- {} -/", sanitize_doc(desc)));
        }
        let fn_name = aver_name_to_lean(&fd.name);
        let params = emit_fn_params(&fd.params);
        let ret_type = if fd.return_type.is_empty() {
            "Unit".to_string()
        } else {
            type_annotation_to_lean(&fd.return_type)
        };
        lines.push(format!("  def {} {} : {} :=", fn_name, params, ret_type));
        let body = emit_fn_body_for(fd, &fd.body, ctx);
        for line in body.lines() {
            lines.push(format!("  {}", line));
        }
        match contract_lex_params_rank(ctx, fd) {
            Some((params, 0)) if params.len() == 1 => {
                // MutualIntCountdown — every member counts down the
                // shared first-Int param. (The IR's param name is
                // canonical; we don't fall back to fd.params here.)
                let lean_first = aver_name_to_lean(&params[0]);
                lines.push(format!("  termination_by Int.natAbs {}", lean_first));
                lines.push("  decreasing_by".to_string());
                lines.push("    omega".to_string());
            }
            Some((params, rank)) if params.len() == 2 => {
                // MutualStringPosAdvance — (s, pos) shape; rank
                // distinguishes SCC members.
                let lean_s = aver_name_to_lean(&params[0]);
                let lean_pos = aver_name_to_lean(&params[1]);
                lines.push(format!(
                    "  termination_by (({}.data.length) - ({}.toNat), {})",
                    lean_s, lean_pos, rank
                ));
                lines.push("  decreasing_by".to_string());
                lines.push("    simp_wf".to_string());
            }
            Some(([], _)) => {
                // MutualSizeOfRanked — handled inside the SCC's
                // dedicated emitter; no termination_by suffix here.
            }
            _ => {}
        }
        lines.push(String::new());
    }

    lines.push("end".to_string());
    lines.join("\n")
}
