//! Declared-sample checks for `shrinks` termination laws.
//!
//! These checks are deliberately only examples.  They run through `aver
//! verify`'s ordinary budgeted VM path and never contribute evidence to the
//! proof kernel.  The kernel independently derives and closes the universal
//! obligations from the function definitions.

use std::collections::{HashMap, HashSet};

use crate::ast::{
    BinOp, Expr, FnDef, Literal, MatchArm, Pattern, SourceSpan, Spanned, Stmt, TailCallData,
    TopLevel, VerifyBlock, VerifyKind, VerifyLaw,
};
use crate::ast_rewrite::rewrite_idents_scoped;

#[derive(Clone)]
struct Obligation {
    line: usize,
    label: String,
    actual: Spanned<Expr>,
    expected: Spanned<Expr>,
}

struct Spec<'a> {
    function: &'a FnDef,
    law: &'a VerifyLaw,
}

/// Build the runtime examples for one `shrinks` law.  An incomplete `given`
/// assignment means “untested”: free universally quantified parameters are
/// never invented by the verifier.
pub fn sample_blocks(items: &[TopLevel], block: &VerifyBlock) -> Vec<VerifyBlock> {
    let VerifyKind::Law(law) = &block.kind else {
        return Vec::new();
    };
    let Some(entries) = &law.shrinks else {
        return Vec::new();
    };
    let functions: HashMap<&str, &FnDef> = items
        .iter()
        .filter_map(|item| match item {
            TopLevel::FnDef(function) => Some((function.name.as_str(), function)),
            _ => None,
        })
        .collect();
    let Some(function) = functions.get(block.fn_name.as_str()).copied() else {
        return Vec::new();
    };
    let given_names: HashSet<&str> = law.givens.iter().map(|given| given.name.as_str()).collect();
    if law.givens.is_empty()
        || function
            .params
            .iter()
            .any(|(name, _)| !given_names.contains(name.as_str()))
    {
        return Vec::new();
    }

    let explicit_names: HashSet<String> = items
        .iter()
        .filter_map(|item| match item {
            TopLevel::Verify(candidate) => match &candidate.kind {
                VerifyKind::Law(candidate_law) if candidate_law.shrinks.is_some() => {
                    Some(candidate.fn_name.clone())
                }
                _ => None,
            },
            _ => None,
        })
        .collect();
    let explicit_functions: Vec<&FnDef> = functions
        .values()
        .copied()
        .filter(|candidate| explicit_names.contains(&candidate.name))
        .collect();
    let empty_prefixes = HashSet::new();
    let Some(group) =
        crate::call_graph::ordered_fn_components(&explicit_functions, &empty_prefixes)
            .into_iter()
            .find(|group| group.iter().any(|member| member.name == function.name))
    else {
        return Vec::new();
    };
    let group_names: HashSet<String> = group.iter().map(|member| member.name.clone()).collect();
    let specs: HashMap<String, Spec<'_>> = group
        .into_iter()
        .filter_map(|member| {
            let member_law = items.iter().find_map(|item| match item {
                TopLevel::Verify(candidate) if candidate.fn_name == member.name => {
                    match &candidate.kind {
                        VerifyKind::Law(candidate_law) if candidate_law.shrinks.is_some() => {
                            Some(candidate_law.as_ref())
                        }
                        _ => None,
                    }
                }
                _ => None,
            })?;
            Some((
                member.name.clone(),
                Spec {
                    function: member,
                    law: member_law,
                },
            ))
        })
        .collect();
    if specs.len() != group_names.len() {
        return Vec::new();
    }

    let mut obligations = Vec::new();
    for (index, entry) in entries.iter().enumerate() {
        let condition = binary(BinOp::Lte, int(0), entry.clone(), entry.line);
        obligations.push(measured_obligation(
            block.line,
            format!("{}.entry{}.nonnegative", law.name, index + 1),
            condition,
            entry.clone(),
            entry.clone(),
        ));
    }

    let mut substitutions = Vec::<(String, Spanned<Expr>)>::new();
    let mut call_index = 0usize;
    for statement in function.body.stmts() {
        match statement {
            Stmt::Binding(name, _, value) => {
                let value = substitute_many(value, &substitutions);
                obligations.extend(walk(&value, entries, &specs, &mut call_index));
                substitutions.push((name.clone(), value));
            }
            Stmt::Expr(body) => {
                let body = substitute_many(body, &substitutions);
                obligations.extend(walk(&body, entries, &specs, &mut call_index));
            }
        }
    }

    obligations
        .into_iter()
        .map(|obligation| materialize(block, law, obligation))
        .collect()
}

fn walk(
    expression: &Spanned<Expr>,
    current: &[Spanned<Expr>],
    specs: &HashMap<String, Spec<'_>>,
    call_index: &mut usize,
) -> Vec<Obligation> {
    match &expression.node {
        Expr::FnCall(callee, args) => {
            let mut obligations = walk(callee, current, specs, call_index);
            for arg in args {
                obligations.extend(walk(arg, current, specs, call_index));
            }
            if let Some(name) = dotted_name(callee)
                && let Some(spec) = specs.get(&name)
            {
                obligations.extend(call_obligations(
                    expression.line,
                    args,
                    current,
                    spec,
                    call_index,
                ));
            }
            obligations
        }
        Expr::TailCall(boxed) => {
            let TailCallData { target, args, .. } = boxed.as_ref();
            let mut obligations = Vec::new();
            for arg in args {
                obligations.extend(walk(arg, current, specs, call_index));
            }
            if let Some(spec) = specs.get(target) {
                obligations.extend(call_obligations(
                    expression.line,
                    args,
                    current,
                    spec,
                    call_index,
                ));
            }
            obligations
        }
        Expr::Match { subject, arms } => {
            let mut obligations = walk(subject, current, specs, call_index);
            for (selected, arm) in arms.iter().enumerate() {
                for mut obligation in walk(&arm.body, current, specs, call_index) {
                    obligation.actual = wrap_match(subject, arms, selected, obligation.actual);
                    obligation.expected = wrap_match(subject, arms, selected, obligation.expected);
                    obligations.push(obligation);
                }
            }
            obligations
        }
        Expr::BinOp(_, left, right) => {
            let mut obligations = walk(left, current, specs, call_index);
            obligations.extend(walk(right, current, specs, call_index));
            obligations
        }
        Expr::Neg(inner) | Expr::Attr(inner, _) | Expr::ErrorProp(inner) => {
            walk(inner, current, specs, call_index)
        }
        Expr::Constructor(_, Some(inner)) => walk(inner, current, specs, call_index),
        Expr::List(items) | Expr::Tuple(items) | Expr::IndependentProduct(items, _) => items
            .iter()
            .flat_map(|item| walk(item, current, specs, call_index))
            .collect(),
        Expr::MapLiteral(entries) => entries
            .iter()
            .flat_map(|(key, value)| {
                let mut obligations = walk(key, current, specs, call_index);
                obligations.extend(walk(value, current, specs, call_index));
                obligations
            })
            .collect(),
        Expr::RecordCreate { fields, .. } => fields
            .iter()
            .flat_map(|(_, value)| walk(value, current, specs, call_index))
            .collect(),
        Expr::RecordUpdate { base, updates, .. } => {
            let mut obligations = walk(base, current, specs, call_index);
            obligations.extend(
                updates
                    .iter()
                    .flat_map(|(_, value)| walk(value, current, specs, call_index)),
            );
            obligations
        }
        Expr::InterpolatedStr(parts) => parts
            .iter()
            .flat_map(|part| match part {
                crate::ast::StrPart::Literal(_) => Vec::new(),
                crate::ast::StrPart::Parsed(value) => walk(value, current, specs, call_index),
            })
            .collect(),
        Expr::Literal(_) | Expr::Ident(_) | Expr::Resolved { .. } | Expr::Constructor(_, None) => {
            Vec::new()
        }
    }
}

fn call_obligations(
    line: usize,
    args: &[Spanned<Expr>],
    current: &[Spanned<Expr>],
    callee: &Spec<'_>,
    call_index: &mut usize,
) -> Vec<Obligation> {
    if args.len() != callee.function.params.len() {
        return Vec::new();
    }
    *call_index += 1;
    let place = format!("call{}@{}", *call_index, line);
    let substitutions: Vec<(String, Spanned<Expr>)> = callee
        .function
        .params
        .iter()
        .map(|(name, _)| name.clone())
        .zip(args.iter().cloned())
        .collect();
    let next: Vec<Spanned<Expr>> = callee
        .law
        .shrinks
        .as_ref()
        .into_iter()
        .flatten()
        .map(|entry| substitute_many(entry, &substitutions))
        .collect();
    if next.len() != current.len() {
        return Vec::new();
    }
    let mut obligations = Vec::new();
    if let Some(guard) = &callee.law.when {
        let guard = substitute_many(guard, &substitutions);
        obligations.push(measured_obligation(
            line,
            format!("{}.guard", place),
            guard,
            current[0].clone(),
            next[0].clone(),
        ));
    }

    let mut prefix_same = boolean(true);
    for (index, (before, after)) in current.iter().zip(&next).enumerate() {
        obligations.push(measured_obligation(
            line,
            format!("{}.entry{}.nonnegative", place, index + 1),
            binary(BinOp::Lte, int(0), after.clone(), line),
            before.clone(),
            after.clone(),
        ));
        let changed = binary(BinOp::Neq, after.clone(), before.clone(), line);
        let antecedent = bool_and(prefix_same.clone(), changed, line);
        let decreases = binary(BinOp::Lt, after.clone(), before.clone(), line);
        let condition = bool_or(bool_not(antecedent, line), decreases, line);
        obligations.push(measured_obligation(
            line,
            format!("{}.entry{}", place, index + 1),
            condition,
            before.clone(),
            after.clone(),
        ));
        prefix_same = bool_and(
            prefix_same,
            binary(BinOp::Eq, after.clone(), before.clone(), line),
            line,
        );
    }
    let before = current.last().cloned().unwrap_or_else(|| int(0));
    let after = next.last().cloned().unwrap_or_else(|| int(0));
    obligations.push(measured_obligation(
        line,
        format!("{}.unchanged", place),
        bool_not(prefix_same, line),
        before,
        after,
    ));
    obligations
}

fn measured_obligation(
    line: usize,
    label: String,
    condition: Spanned<Expr>,
    before: Spanned<Expr>,
    after: Spanned<Expr>,
) -> Obligation {
    Obligation {
        line,
        label,
        actual: tuple(vec![condition, before.clone(), after.clone()], line),
        expected: tuple(vec![boolean(true), before, after], line),
    }
}

fn materialize(block: &VerifyBlock, source: &VerifyLaw, obligation: Obligation) -> VerifyBlock {
    let mut law = source.clone();
    law.name = format!("{}.{}", source.name, obligation.label);
    law.lhs = obligation.actual;
    law.rhs = obligation.expected;
    law.because.clear();
    law.using = None;
    law.induction = None;
    law.by_plan = None;
    law.shrinks = None;
    let samples = super::expand::expand_law_cases(&law, super::expand::ExpansionMode::Declared);
    law.sample_guards = samples
        .iter()
        .filter_map(|sample| sample.guard.clone())
        .collect();

    let mut result = block.clone();
    result.line = obligation.line;
    result.cases = samples
        .iter()
        .map(|sample| (sample.lhs.clone(), sample.rhs.clone()))
        .collect();
    result.case_givens = samples
        .iter()
        .map(|sample| sample.bindings.clone())
        .collect();
    result.case_spans = result
        .cases
        .iter()
        .map(|_| SourceSpan {
            line: obligation.line,
            col: 1,
            end_line: obligation.line,
            end_col: 1,
        })
        .collect();
    result.case_ids = vec![None; result.cases.len()];
    result.case_hostile_origins = vec![false; result.cases.len()];
    result.case_hostile_profiles = vec![Vec::new(); result.cases.len()];
    result.case_reverse_order = vec![false; result.cases.len()];
    result.kind = VerifyKind::Law(Box::new(law));
    result
}

fn wrap_match(
    subject: &Spanned<Expr>,
    arms: &[MatchArm],
    selected: usize,
    expression: Spanned<Expr>,
) -> Spanned<Expr> {
    let line = subject.line;
    let fallback = tuple(vec![boolean(true), int(0), int(0)], line);
    let arms = arms
        .iter()
        .enumerate()
        .map(|(index, arm)| MatchArm {
            pattern: arm.pattern.clone(),
            body: crate::ast::Shared::new(if index == selected {
                expression.clone()
            } else {
                fallback.clone()
            }),
            binding_slots: std::sync::OnceLock::new(),
        })
        .collect();
    Spanned::new(
        Expr::Match {
            subject: crate::ast::Shared::new(subject.clone()),
            arms: crate::ast::shared::vec(arms),
        },
        line,
    )
}

fn substitute_many(
    expression: &Spanned<Expr>,
    substitutions: &[(String, Spanned<Expr>)],
) -> Spanned<Expr> {
    rewrite_idents_scoped(expression, |name| {
        substitutions
            .iter()
            .rev()
            .find(|(candidate, _)| candidate == name)
            .map(|(_, value)| value.clone())
    })
}

fn dotted_name(expression: &Spanned<Expr>) -> Option<String> {
    match &expression.node {
        Expr::Ident(name) => Some(name.clone()),
        Expr::Attr(base, field) => Some(format!("{}.{}", dotted_name(base)?, field)),
        _ => None,
    }
}

fn binary(
    operator: BinOp,
    left: Spanned<Expr>,
    right: Spanned<Expr>,
    line: usize,
) -> Spanned<Expr> {
    Spanned::new(
        Expr::BinOp(
            operator,
            crate::ast::Shared::new(left),
            crate::ast::Shared::new(right),
        ),
        line,
    )
}

fn bool_and(left: Spanned<Expr>, right: Spanned<Expr>, line: usize) -> Spanned<Expr> {
    call("Bool.and", vec![left, right], line)
}

fn bool_or(left: Spanned<Expr>, right: Spanned<Expr>, line: usize) -> Spanned<Expr> {
    call("Bool.or", vec![left, right], line)
}

fn bool_not(value: Spanned<Expr>, line: usize) -> Spanned<Expr> {
    call("Bool.not", vec![value], line)
}

fn call(name: &str, args: Vec<Spanned<Expr>>, line: usize) -> Spanned<Expr> {
    let mut parts = name.split('.');
    let first = Spanned::new(Expr::Ident(parts.next().unwrap_or(name).to_string()), line);
    let callee = parts.fold(first, |base, field| {
        Spanned::new(
            Expr::Attr(crate::ast::Shared::new(base), field.to_string()),
            line,
        )
    });
    Spanned::new(
        Expr::FnCall(
            crate::ast::Shared::new(callee),
            crate::ast::shared::vec(args),
        ),
        line,
    )
}

fn tuple(items: Vec<Spanned<Expr>>, line: usize) -> Spanned<Expr> {
    Spanned::new(Expr::Tuple(crate::ast::shared::vec(items)), line)
}

fn boolean(value: bool) -> Spanned<Expr> {
    Spanned::bare(Expr::Literal(Literal::Bool(value)))
}

fn int(value: i64) -> Spanned<Expr> {
    Spanned::bare(Expr::Literal(Literal::Int(value)))
}

#[allow(dead_code)]
fn _pattern_is_kept_for_exhaustive_import(_: &Pattern) {}
