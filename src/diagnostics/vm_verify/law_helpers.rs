//! Case-indexed helpers. Leaves are the original, substituted case expressions:
//! no given is evaluated early or shared between the guard and either side.

use super::*;
use crate::ast::{BinOp, Literal, MatchArm, Pattern, Shared, Type};
use crate::nan_value::NanValue;

// Bound both the number of cases and their combined expression size. A single
// large expression stays intact, just as it did in its per-case helper.
const MAX_CASES: usize = 128;
const MAX_NODES: usize = 4096;
// Local operands are one byte. Reserve room for the index and lowering's
// temporaries instead of combining otherwise valid cases into an oversized
// function. This bounds ranges; it never excludes a pattern or a given.
const MAX_LOCALS: usize = 192;
const INDEX: &str = "__verify_case_index";

#[derive(Clone, Default)]
struct Dispatch {
    index: usize,
    prefix_steps: u64,
    suffix_steps: u64,
}

#[derive(Clone)]
pub(super) struct VerifyHelper {
    pub(super) name: String,
    dispatch: Option<Dispatch>,
}

impl VerifyHelper {
    pub(super) fn plain(name: String) -> Self {
        Self {
            name,
            dispatch: None,
        }
    }

    pub(super) fn call(
        &self,
        machine: &mut vm::VM,
        limit: u64,
        case_steps: &mut u64,
    ) -> Result<Value, VerifyCallFailure> {
        let argument = self
            .dispatch
            .as_ref()
            .map(|d| NanValue::new_int(d.index as i64, &mut machine.arena));
        let (prefix, suffix) = self
            .dispatch
            .as_ref()
            .map_or((0, 0), |d| (d.prefix_steps, d.suffix_steps));
        // Selection is bookkeeping, not work performed by the case. Retain the
        // same per-side budget, and report only the original expression's cost.
        let allowance = if limit == 0 { 0 } else { prefix + suffix };
        machine.set_step_limit(Some(limit.saturating_add(allowance)));
        let result = machine
            .run_named_function(&self.name, argument.as_slice())
            .map(|v| v.to_value(&machine.arena));
        // `?` and runtime failures leave without traversing the dispatch joins.
        let overhead = prefix
            + if matches!(&result, Ok(v) if !matches!(v, Value::Err(_))) {
                suffix
            } else {
                0
            };
        *case_steps = (*case_steps).max(machine.last_step_count().saturating_sub(overhead));
        machine.set_step_limit(Some(limit));
        result.map_err(|error| match VerifyCallFailure::from(error) {
            VerifyCallFailure::StepLimit { .. } => VerifyCallFailure::StepLimit { limit },
            other => other,
        })
    }
}

fn eligible(block: &VerifyBlock, index: usize) -> bool {
    !block.trace
        && block.process_verification.is_none()
        && !block
            .case_hostile_origins
            .get(index)
            .copied()
            .unwrap_or(false)
        && !block
            .case_reverse_order
            .get(index)
            .copied()
            .unwrap_or(false)
        && block
            .case_hostile_profiles
            .get(index)
            .is_none_or(Vec::is_empty)
        && guard_for_case(block, index).is_none()
}

fn guard(block: &VerifyBlock, index: usize) -> Option<&Spanned<Expr>> {
    match &block.kind {
        VerifyKind::Law(law) => law.sample_guards.get(index),
        VerifyKind::Cases => None,
    }
}

fn size(expr: &Spanned<Expr>) -> (usize, usize) {
    let (mut nodes, mut locals) = (0, 0);
    crate::codegen::expr_walk::any(expr, &mut |expr| {
        nodes += 1;
        match &expr.node {
            Expr::Match { arms, .. } => {
                // Count every arm's fresh binders, even when two arms reuse
                // a spelling, and allow a temporary for the subject.
                locals += 1 + arms
                    .iter()
                    .map(|arm| arm.pattern.binder_names().len())
                    .sum::<usize>();
            }
            Expr::ErrorProp(_) => locals += 1,
            _ => {}
        }
        false
    });
    (nodes, locals)
}

/// Select a range in the host, then select its case with a balanced binary
/// tree. Every leaf retains its source locations and its original Result
/// wrapper; in particular `?` exits this helper exactly as before.
fn add_side(
    items: &mut Vec<TopLevel>,
    name: String,
    line: usize,
    cases: &[(usize, &Spanned<Expr>)],
    wrapped: bool,
) -> Vec<(usize, VerifyHelper)> {
    fn tree(
        cases: &[(usize, &Spanned<Expr>)],
        line: usize,
        wrapped: bool,
        prefix: u64,
        suffix: u64,
        dispatches: &mut Vec<Dispatch>,
    ) -> Spanned<Expr> {
        if let [(index, expr)] = cases {
            dispatches.push(Dispatch {
                index: *index,
                prefix_steps: prefix,
                suffix_steps: suffix,
            });
            return wrap_verify_expr((*expr).clone(), line, wrapped);
        }
        let middle = cases.len() / 2;
        let index = Spanned::new(Expr::Ident(INDEX.into()), line);
        index.set_ty(Type::Int);
        let pivot = Spanned::new(Expr::Literal(Literal::Int(cases[middle].0 as i64)), line);
        pivot.set_ty(Type::Int);
        let condition = Spanned::new(
            Expr::BinOp(BinOp::Lt, Shared::new(index), Shared::new(pivot)),
            line,
        );
        condition.set_ty(Type::Bool);
        // Typed index selection emits LOAD_LOCAL_CONST, LT_INT, JUMP_IF_FALSE.
        // The true arm also executes one JUMP on normal return. A regression
        // test compares these costs against separately compiled case helpers.
        let left = tree(
            &cases[..middle],
            line,
            wrapped,
            prefix + 3,
            suffix + 1,
            dispatches,
        );
        let right = tree(
            &cases[middle..],
            line,
            wrapped,
            prefix + 3,
            suffix,
            dispatches,
        );
        Spanned::new(
            Expr::Match {
                subject: Shared::new(condition),
                arms: Shared::new(vec![
                    MatchArm::new(Pattern::Literal(Literal::Bool(true)), left),
                    MatchArm::new(Pattern::Literal(Literal::Bool(false)), right),
                ]),
            },
            line,
        )
    }

    let mut dispatches = Vec::with_capacity(cases.len());
    let body = tree(cases, line, wrapped, 0, 0, &mut dispatches);
    let mut helper = make_verify_helper(name.clone(), line, body, false);
    if let TopLevel::FnDef(def) = &mut helper {
        def.params = vec![(INDEX.into(), "Int".into())];
    }
    items.push(helper);
    dispatches
        .into_iter()
        .map(|d| {
            (
                d.index,
                VerifyHelper {
                    name: name.clone(),
                    dispatch: Some(d),
                },
            )
        })
        .collect()
}

pub(super) fn indexed_cases(
    items: &mut Vec<TopLevel>,
    block: &VerifyBlock,
    block_index: usize,
) -> Vec<Option<VmVerifyCaseFns>> {
    let mut result = vec![None; block.cases.len()];
    let mut start = 0;
    while start < block.cases.len() {
        if !eligible(block, start) {
            start += 1;
            continue;
        }
        let mut end = start;
        let (mut nodes, mut locals) = (0, 0);
        while end < block.cases.len() && end - start < MAX_CASES && eligible(block, end) {
            let (left, right) = &block.cases[end];
            let (next_nodes, next_locals) = [Some(left), Some(right), guard(block, end)]
                .into_iter()
                .flatten()
                .map(size)
                .fold((0, 0), |(n, l), (more_n, more_l)| (n + more_n, l + more_l));
            if end > start && (nodes + next_nodes > MAX_NODES || locals + next_locals > MAX_LOCALS)
            {
                break;
            }
            nodes += next_nodes;
            locals += next_locals;
            end += 1;
        }
        let prefix = if start == 0 && end == block.cases.len() {
            format!("__verify_{}_{}", block.fn_name, block_index)
        } else {
            format!(
                "__verify_{}_{}_range_{}_{}",
                block.fn_name, block_index, start, end
            )
        };
        let left: Vec<_> = (start..end).map(|i| (i, &block.cases[i].0)).collect();
        let right: Vec<_> = (start..end).map(|i| (i, &block.cases[i].1)).collect();
        let guards: Vec<_> = (start..end)
            .filter_map(|i| guard(block, i).map(|g| (i, g)))
            .collect();
        let left = add_side(items, format!("{prefix}_left"), block.line, &left, true);
        let right = add_side(items, format!("{prefix}_right"), block.line, &right, true);
        for ((i, left), (_, right)) in left.into_iter().zip(right) {
            result[i] = Some(VmVerifyCaseFns {
                left,
                right,
                guard: None,
            });
        }
        if !guards.is_empty() {
            for (i, guard) in add_side(items, format!("{prefix}_guard"), block.line, &guards, false)
            {
                result[i].as_mut().unwrap().guard = Some(guard);
            }
        }
        start = end;
    }
    result
}

#[cfg(test)]
mod tests;
