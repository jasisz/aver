//! Parameterized helpers for ordinary value-given laws. Eligibility is checked
//! against the parser's expanded cases; all other cases keep their old helpers.

use super::*;
use crate::ast::VerifyLaw;
use crate::ast_rewrite::rewrite_idents_scoped;
use crate::ir::hir::resolve::ResolveCtx;
use crate::nan_value::NanValue;

#[derive(Clone)]
pub(super) struct LawCaseArguments {
    values: Vec<Option<String>>,
    // Given indices in first-use order, separately for lhs, rhs and guard.
    used: Rc<[Vec<usize>; 3]>,
}

pub(super) struct LawHelpers {
    prefix: String,
    params: Vec<(String, String)>,
    used: Rc<[Vec<usize>; 3]>,
    values: Vec<VerifyHelpers>,
    sides: Option<(String, String, Option<String>)>,
    requires_plain_values: bool,
}

impl LawHelpers {
    pub(super) fn new(block: &VerifyBlock, block_idx: usize) -> Option<Self> {
        let VerifyKind::Law(law) = &block.kind else {
            return None;
        };
        if block.trace
            || block.process_verification.is_some()
            || law.givens.is_empty()
            || law.givens.len() > u8::MAX as usize
        {
            return None;
        }
        let mut names = std::collections::HashSet::new();
        for given in &law.givens {
            // Operation annotations end in a lower-case method, unlike named
            // value types. This also covers program-defined capabilities.
            if given.type_name.contains("Fn(")
                || given
                    .type_name
                    .rsplit('.')
                    .next()?
                    .starts_with(char::is_lowercase)
                || !names.insert(&given.name)
            {
                return None;
            }
        }
        let templates = [Some(&law.lhs), Some(&law.rhs), law.when.as_ref()];
        if templates
            .iter()
            .flatten()
            .any(|expr| unsupported_template(expr))
        {
            return None;
        }
        let used = templates.map(|expr| {
            let mut used = Vec::new();
            if let Some(expr) = expr {
                rewrite_idents_scoped(expr, |name| {
                    if let Some(index) = law.givens.iter().position(|g| g.name == name)
                        && !used.contains(&index)
                    {
                        used.push(index);
                    }
                    None
                });
            }
            used
        });
        Some(Self {
            prefix: format!("__verify_{}_{}_law", block.fn_name, block_idx),
            params: law
                .givens
                .iter()
                .map(|g| (g.name.clone(), g.type_name.clone()))
                .collect(),
            used: Rc::new(used),
            values: law
                .givens
                .iter()
                .map(|_| VerifyHelpers::default())
                .collect(),
            sides: None,
            requires_plain_values: templates.iter().flatten().any(|expr| {
                crate::codegen::expr_walk::any(expr, &mut |expr| {
                    matches!(&expr.node, Expr::Match { .. } | Expr::ErrorProp(_))
                })
            }),
        })
    }

    pub(super) fn case(
        &mut self,
        items: &mut Vec<TopLevel>,
        block: &VerifyBlock,
        index: usize,
        ctx: &ResolveCtx<'_>,
        data_helpers: &mut VerifyHelpers,
    ) -> Option<VmVerifyCaseFns> {
        let VerifyKind::Law(law) = &block.kind else {
            return None;
        };
        if block
            .case_hostile_origins
            .get(index)
            .copied()
            .unwrap_or(false)
            || block
                .case_reverse_order
                .get(index)
                .copied()
                .unwrap_or(false)
            || block
                .case_hostile_profiles
                .get(index)
                .is_some_and(|p| !p.is_empty())
            || guard_for_case(block, index).is_some()
        {
            return None;
        }
        let bindings = block.case_givens.get(index)?;
        if bindings.len() != self.params.len()
            || bindings
                .iter()
                .zip(&self.params)
                .any(|((name, value), (param, _))| name != param || unsupported_value(value, law))
        {
            return None;
        }
        // A conditional or early return may never reach some given uses.
        // Hoisting only closed data cannot introduce a failing computation,
        // a diverging call, or work proportional to a user function's run.
        if self.requires_plain_values && bindings.iter().any(|(_, v)| !plain_value(v, ctx)) {
            return None;
        }
        let substitute = |expr: &Spanned<Expr>| {
            rewrite_idents_scoped(expr, |name| {
                bindings
                    .iter()
                    .find(|(n, _)| n == name)
                    .map(|(_, v)| v.clone())
            })
        };
        let (left, right) = &block.cases[index];
        if substitute(&law.lhs) != *left
            || substitute(&law.rhs) != *right
            || law.when.as_ref().map(substitute).as_ref() != law.sample_guards.get(index)
        {
            return None;
        }

        let (left, right, guard) = self.sides.get_or_insert_with(|| {
            let mut add = |suffix: &str, expr: &Spanned<Expr>, wrapped| {
                let name = format!("{}_{}", self.prefix, suffix);
                let mut helper =
                    make_verify_helper(name.clone(), block.line, expr.clone(), wrapped);
                if let TopLevel::FnDef(def) = &mut helper {
                    def.params = self.params.clone();
                }
                items.push(helper);
                name
            };
            (
                add("left", &law.lhs, true),
                add("right", &law.rhs, true),
                law.when.as_ref().map(|expr| add("guard", expr, false)),
            )
        });
        let values = bindings
            .iter()
            .enumerate()
            .map(|(given, (_, expr))| {
                // Unused givens still identify their cases in the report, but
                // no side ever calls their value helper, so emit none.
                self.used.iter().any(|used| used.contains(&given)).then(|| {
                    let name = format!("{}_given_{}_{}", self.prefix, given, index);
                    if plain_value(expr, ctx) {
                        // Closed data cannot report a runtime failure at its
                        // construction site. Share its code across source
                        // locations (especially copied `because` domains),
                        // retaining types in the key and the original source
                        // AST in the helper. Case reports keep their own ASTs.
                        let mut key_expr = expr.clone();
                        clear_locations(&mut key_expr);
                        data_helpers.add_with_key(
                            items,
                            name,
                            block.line,
                            expr.clone(),
                            (0, false, format!("{key_expr:?}")),
                        )
                    } else {
                        self.values[given].add(items, name, block.line, expr.clone(), false)
                    }
                })
            })
            .collect();
        Some(VmVerifyCaseFns {
            left: left.clone(),
            right: right.clone(),
            guard: guard.clone(),
            arguments: Some(LawCaseArguments {
                values,
                used: self.used.clone(),
            }),
        })
    }
}

fn clear_locations(expr: &mut Spanned<Expr>) {
    expr.line = 0;
    crate::codegen::expr_walk::for_each_child_mut(expr, &mut clear_locations);
}

fn unsupported_template(expr: &Spanned<Expr>) -> bool {
    crate::codegen::expr_walk::any(expr, &mut |expr| match &expr.node {
        // Keep scheduling-sensitive products on the original path.
        Expr::IndependentProduct(..) => true,
        // These operations have syntax-directed literal discharge. Replacing
        // a literal by a parameter can change their return type/lowering.
        Expr::FnCall(callee, _) => dotted_path_from_expr(&callee.node).is_some_and(|name| {
            matches!(
                name.as_str(),
                "Int.div"
                    | "Int.mod"
                    | "Int.toBigEndian"
                    | "Int.toLittleEndian"
                    | "Bits.shiftLeft"
                    | "Bits.shiftRight"
                    | "Bits.low"
                    | "Bits.popCount"
                    | "Vector.new"
                    | "BranchPath.child"
                    | "BranchPath.parse"
                    | "Random.int"
                    | "Time.sleep"
            )
        }),
        _ => false,
    })
}

/// Closed data only: no user calls, lookups, field reads, or computation hidden
/// inside a container. Resolve constructors through the program's symbols;
/// an uppercase module function is still a function, not a data constructor.
fn plain_value(expr: &Spanned<Expr>, ctx: &ResolveCtx<'_>) -> bool {
    let constructor = |name: &str| {
        matches!(
            name,
            "Option.None" | "Option.Some" | "Result.Ok" | "Result.Err"
        ) || ctx.resolve_user_ctor(name).is_some()
    };
    match &expr.node {
        Expr::Literal(_) => true,
        Expr::Neg(inner) => matches!(
            &inner.node,
            Expr::Literal(
                crate::ast::Literal::Int(_)
                    | crate::ast::Literal::BigInt(_)
                    | crate::ast::Literal::Float(_)
            )
        ),
        Expr::List(values) | Expr::Tuple(values) => values.iter().all(|v| plain_value(v, ctx)),
        Expr::RecordCreate { fields, .. } => fields.iter().all(|(_, v)| plain_value(v, ctx)),
        Expr::Constructor(name, payload) => {
            constructor(name) && payload.as_ref().is_none_or(|v| plain_value(v, ctx))
        }
        Expr::FnCall(callee, args) => {
            match dotted_path_from_expr(&callee.node).as_deref() {
                // Vectors have no literal syntax. This exact builtin only
                // copies a list's elements into a vector; a literal list of
                // closed data cannot call user code or fail its shape checks.
                Some("Vector.fromList") => matches!(args.as_slice(), [arg]
                    if matches!(&arg.node, Expr::List(_)) && plain_value(arg, ctx)),
                Some(name) => constructor(name) && args.iter().all(|v| plain_value(v, ctx)),
                None => false,
            }
        }
        Expr::Attr(..) | Expr::Ident(_) => {
            dotted_path_from_expr(&expr.node).is_some_and(|name| constructor(&name))
        }
        _ => false,
    }
}

fn unsupported_value(expr: &Spanned<Expr>, law: &VerifyLaw) -> bool {
    // A replacement is not recursively substituted by the parser. Keep
    // dependent/capturing domains and early propagation on the original path.
    crate::codegen::expr_walk::any(expr, &mut |expr| match &expr.node {
        Expr::ErrorProp(_) | Expr::IndependentProduct(..) => true,
        Expr::Ident(name) | Expr::Resolved { name, .. } => {
            law.givens.iter().any(|g| g.name == *name)
        }
        _ => false,
    })
}

/// Cache native values for one case only. The rooted call API keeps them alive
/// and updates their addresses when the VM collects. Keeping their native
/// nominal identities matters: display Values use short, ambiguous type names.
pub(super) struct CaseValues<'a> {
    plan: Option<&'a LawCaseArguments>,
    values: Vec<NanValue>,
    costs: Vec<Option<u64>>,
}

impl<'a> CaseValues<'a> {
    pub(super) fn new(plan: Option<&'a LawCaseArguments>) -> Self {
        Self {
            plan,
            values: vec![NanValue::UNIT; plan.map_or(0, |p| p.values.len())],
            costs: vec![None; plan.map_or(0, |p| p.values.len())],
        }
    }

    pub(super) fn call(
        &mut self,
        machine: &mut vm::VM,
        name: &str,
        side: usize,
        limit: u64,
        case_steps: &mut u64,
    ) -> Result<Value, VerifyCallFailure> {
        let Some(plan) = self.plan else {
            return machine
                .run_named_function(name, &[])
                .map(|v| v.to_value(&machine.arena))
                .map_err(VerifyCallFailure::from);
        };
        let mut steps = 0u64;
        let result = (|| {
            for &index in &plan.used[side] {
                if self.costs[index].is_none() {
                    machine.set_step_limit(Some(limit.saturating_sub(steps)));
                    let value = machine.run_named_function_with_roots(
                        plan.values[index]
                            .as_ref()
                            .expect("used given has a helper"),
                        &[],
                        &mut self.values,
                    );
                    let cost = machine.last_step_count();
                    steps = steps.saturating_add(cost);
                    self.values[index] = value?;
                    self.costs[index] = Some(cost);
                } else {
                    steps = steps.saturating_add(self.costs[index].unwrap());
                }
            }
            if steps >= limit {
                return Err(VerifyCallFailure::StepLimit { limit });
            }
            let args: Vec<_> = (0..plan.values.len())
                .map(|index| {
                    if plan.used[side].contains(&index) {
                        self.values[index]
                    } else {
                        NanValue::UNIT
                    }
                })
                .collect();
            machine.set_step_limit(Some(limit - steps));
            let value = machine
                .run_named_function_with_roots(name, &args, &mut self.values)
                .map(|v| v.to_value(&machine.arena))
                .map_err(VerifyCallFailure::from);
            steps = steps.saturating_add(machine.last_step_count());
            value
        })();
        machine.set_step_limit(Some(limit));
        *case_steps = (*case_steps).max(steps);
        result.map_err(|error| match error {
            VerifyCallFailure::StepLimit { .. } => VerifyCallFailure::StepLimit { limit },
            other => other,
        })
    }
}

#[cfg(test)]
mod tests;
