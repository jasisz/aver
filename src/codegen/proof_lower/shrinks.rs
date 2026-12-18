//! Lower an explicit `shrinks` law to the proposition the proof kernel checks.
//!
//! The source supplies only a guard and measure entries.  Call sites, branch
//! scopes, eager bindings, non-negativity, guard preservation and strict
//! lexicographic descent are derived from the canonical definitions here and
//! independently derived again by the Aver kernel.

use std::collections::HashMap;

use crate::ast::{BinOp, Literal, Spanned, TopLevel, Type, VerifyKind, VerifyLaw};
use crate::codegen::proof_lower::ProofLowerInputs;
use crate::ir::FnId;
use crate::ir::hir::{ResolvedCallee, ResolvedExpr, ResolvedMatchArm};
use crate::ir::proof_ir::TerminationLaw;
use crate::ir::proof_steps::Def;
use crate::ir::proof_steps::term::{self, Term};

#[derive(Clone)]
struct Spec {
    id: FnId,
    def: Def,
    guard: Option<Term>,
    entries: Vec<Term>,
}

pub(super) struct Lowered {
    pub quantifiers: Vec<crate::ir::Quantifier>,
    pub premise: Option<crate::ir::Predicate>,
    pub claim: Term,
    pub termination: TerminationLaw,
}

pub(super) fn lower(
    inputs: &ProofLowerInputs,
    fn_id: FnId,
    law: &VerifyLaw,
) -> Result<Lowered, String> {
    let key = &inputs.symbol_table.fn_entry(fn_id).key;
    if !inputs.recursive_fns.contains(&fn_id) {
        return Err(format!("{} does not recurse", key.name));
    }
    let scope = key.scope_str();
    let laws = laws_in_scope(inputs, scope);
    let explicit: std::collections::HashSet<String> = laws
        .iter()
        .filter(|(_, law)| law.shrinks.is_some())
        .map(|(name, _)| name.clone())
        .collect();
    let component = component(inputs, fn_id, scope, &explicit)?;
    let mut specs = Vec::new();
    for member in &component {
        let member_key = &inputs.symbol_table.fn_entry(*member).key;
        let matches: Vec<&VerifyLaw> = laws
            .iter()
            .filter(|(name, law)| name == &member_key.name && law.shrinks.is_some())
            .map(|(_, law)| *law)
            .collect();
        let member_law = match matches.as_slice() {
            [] => {
                return Err(format!(
                    "mutually recursive function '{}' needs its own shrinks law",
                    member_key.name
                ));
            }
            [only] => *only,
            _ => {
                return Err(format!(
                    "mutually recursive function '{}' has more than one shrinks law",
                    member_key.name
                ));
            }
        };
        let Some(entries) = &member_law.shrinks else {
            unreachable!()
        };
        if entries.len() != law.shrinks.as_ref().map_or(0, Vec::len) {
            return Err(format!(
                "shrinks entry count mismatch in the recursive group: '{}' has {}, '{}' has {}",
                key.name,
                law.shrinks.as_ref().map_or(0, Vec::len),
                member_key.name,
                entries.len()
            ));
        }
        if component.len() > 1
            && !matches!(
                entries.last().map(|e| &e.node),
                Some(crate::ast::Expr::Literal(Literal::Int(_)))
            )
        {
            return Err(format!(
                "mutually recursive function '{}' must write its step number as the last shrinks entry",
                member_key.name
            ));
        }
        let def = super::steps::raw_def(inputs, *member)
            .ok_or_else(|| format!("cannot read pure definition '{}'", member_key.name))?;
        let member_scope = member_key.scope_str();
        specs.push(Spec {
            id: *member,
            def,
            guard: member_law
                .when
                .as_ref()
                .map(|e| term::canon(&inputs.resolve_expr(e, member_scope))),
            entries: entries
                .iter()
                .map(|e| term::canon(&inputs.resolve_expr(e, member_scope)))
                .collect(),
        });
    }

    let current = specs
        .iter()
        .find(|spec| spec.id == fn_id)
        .ok_or_else(|| format!("no shrinks specification for '{}'", key.name))?;
    let claim = condition(current, &specs)?;
    let quantifiers = current
        .def
        .params
        .iter()
        .zip(&current.def.param_types)
        .map(|(name, ty)| crate::ir::Quantifier {
            name: name.clone(),
            binder_type: crate::ir::QuantifierType::Plain(type_source(ty)),
        })
        .collect();
    let premise = current.guard.clone().map(|expr| crate::ir::Predicate {
        free_vars: current
            .def
            .params
            .iter()
            .zip(&current.def.param_types)
            .map(|(name, ty)| {
                (
                    name.clone(),
                    crate::ir::QuantifierType::Plain(type_source(ty)),
                )
            })
            .collect(),
        expr,
    });
    Ok(Lowered {
        quantifiers,
        premise,
        claim,
        termination: TerminationLaw {
            guard: current.guard.clone(),
            entries: current.entries.clone(),
            group: component,
            refusal: None,
        },
    })
}

fn type_source(ty: &Type) -> String {
    ty.display()
}

fn component(
    inputs: &ProofLowerInputs,
    fn_id: FnId,
    scope: Option<&str>,
    explicit: &std::collections::HashSet<String>,
) -> Result<Vec<FnId>, String> {
    // Structural and explicit termination can coexist in one source SCC.
    // The explicit subgroup is the SCC left after retaining only functions
    // that opt into `shrinks`; calls through independently terminating
    // structural helpers do not force those helpers to restate the same
    // numeric measure. The kernel derives this same subgroup from the
    // contracts carried in the script.
    let fns: Vec<_> = inputs
        .pure_fns_in_scope(scope)
        .into_iter()
        .filter(|fd| explicit.contains(&fd.name))
        .collect();
    let name = &inputs.symbol_table.fn_entry(fn_id).key.name;
    let group = crate::call_graph::ordered_fn_components(&fns, inputs.module_prefixes)
        .into_iter()
        .find(|group| group.iter().any(|fd| fd.name == *name))
        .ok_or_else(|| format!("cannot find recursive component of '{name}'"))?;
    group
        .into_iter()
        .map(|fd| {
            let key = match scope {
                Some(prefix) => crate::ir::FnKey::in_module(prefix.to_string(), &fd.name),
                None => crate::ir::FnKey::entry(&fd.name),
            };
            inputs
                .symbol_table
                .fn_id_of(&key)
                .ok_or_else(|| format!("cannot resolve function '{}'", fd.name))
        })
        .collect()
}

fn laws_in_scope<'a>(
    inputs: &'a ProofLowerInputs,
    scope: Option<&str>,
) -> Vec<(String, &'a VerifyLaw)> {
    match scope {
        None => inputs
            .entry_items
            .iter()
            .filter_map(|item| match item {
                TopLevel::Verify(vb) => match &vb.kind {
                    VerifyKind::Law(law) => Some((vb.fn_name.clone(), law.as_ref())),
                    VerifyKind::Cases => None,
                },
                _ => None,
            })
            .collect(),
        Some(prefix) => inputs
            .dep_modules
            .iter()
            .find(|module| module.prefix == prefix)
            .into_iter()
            .flat_map(|module| module.verify_blocks.iter())
            .filter_map(|vb| match &vb.kind {
                VerifyKind::Law(law) => Some((vb.fn_name.clone(), law.as_ref())),
                VerifyKind::Cases => None,
            })
            .collect(),
    }
}

fn condition(current: &Spec, specs: &[Spec]) -> Result<Term, String> {
    let by_id: HashMap<FnId, &Spec> = specs.iter().map(|spec| (spec.id, spec)).collect();
    let mut subst = Vec::new();
    let mut checks = Vec::new();
    for (name, value) in &current.def.lets {
        let value = term::subst(value, &subst)?;
        checks.push(walk(&value, current, &by_id)?);
        subst.insert(0, (name.clone(), value));
    }
    let body = term::subst(&current.def.body, &subst)?;
    checks.push(walk(&body, current, &by_id)?);
    let mut all = nonnegative(&current.entries);
    all.extend(checks);
    Ok(and_all(all))
}

fn walk(t: &Term, current: &Spec, specs: &HashMap<FnId, &Spec>) -> Result<Term, String> {
    match &t.node {
        ResolvedExpr::Call(ResolvedCallee::Fn(id), args) if specs.contains_key(id) => {
            let callee = specs[id];
            if args.len() != callee.def.params.len() {
                return Err(format!(
                    "{} is called with the wrong number of arguments",
                    callee.def.name
                ));
            }
            let map: Vec<(String, Term)> = callee
                .def
                .params
                .iter()
                .cloned()
                .zip(args.iter().cloned())
                .collect();
            let next_entries: Vec<Term> = callee
                .entries
                .iter()
                .map(|entry| term::subst(entry, &map))
                .collect::<Result<_, _>>()?;
            let mut obligations: Vec<Term> = args
                .iter()
                .map(|arg| walk(arg, current, specs))
                .collect::<Result<_, _>>()?;
            if let Some(guard) = &callee.guard {
                obligations.push(term::subst(guard, &map)?);
            }
            obligations.extend(nonnegative(&next_entries));
            obligations.push(lex_less(&next_entries, &current.entries));
            Ok(and_all(obligations))
        }
        ResolvedExpr::Match { subject, arms } => {
            let subject_check = walk(subject, current, specs)?;
            let mut any_arm = false;
            let lowered: Vec<ResolvedMatchArm> = arms
                .iter()
                .map(|arm| {
                    let body = walk(&arm.body, current, specs)?;
                    any_arm |= term::bool_value(&body) != Some(true);
                    Ok(ResolvedMatchArm {
                        pattern: arm.pattern.clone(),
                        body: crate::ast::Shared::new(body),
                        binding_slots: std::sync::OnceLock::new(),
                    })
                })
                .collect::<Result<_, String>>()?;
            let branch_check = if any_arm {
                let out = Spanned::bare(ResolvedExpr::Match {
                    subject: crate::ast::Shared::new(term::canon(subject)),
                    arms: crate::ast::shared::vec(lowered),
                });
                out.set_ty(Type::Bool);
                out
            } else {
                term::boolean(true)
            };
            Ok(and_all(vec![subject_check, branch_check]))
        }
        _ => {
            let children = term::children(t)
                .into_iter()
                .map(|child| walk(child, current, specs))
                .collect::<Result<_, _>>()?;
            Ok(and_all(children))
        }
    }
}

fn nonnegative(entries: &[Term]) -> Vec<Term> {
    entries
        .iter()
        .map(|entry| term::binop(BinOp::Lte, term::int(&0.into()), entry.clone()))
        .collect()
}

fn lex_less(next: &[Term], before: &[Term]) -> Term {
    debug_assert_eq!(next.len(), before.len());
    let mut suffix = term::boolean(false);
    for (smaller, larger) in next.iter().zip(before).rev() {
        let strictly = term::binop(BinOp::Lt, smaller.clone(), larger.clone());
        let same = term::binop(BinOp::Eq, smaller.clone(), larger.clone());
        suffix = term::bool_or(strictly, term::bool_and(same, suffix));
    }
    suffix
}

fn and_all(items: Vec<Term>) -> Term {
    let mut items: Vec<Term> = items
        .into_iter()
        .filter(|item| term::bool_value(item) != Some(true))
        .collect();
    let Some(mut out) = items.pop() else {
        return term::boolean(true);
    };
    while let Some(item) = items.pop() {
        out = term::bool_and(item, out);
    }
    out
}
