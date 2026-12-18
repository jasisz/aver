//! Strong induction through nested containers. Every use of its hypothesis
//! carries a `subterm` proof checked independently by both kernels.

use super::env::Env;
use crate::ast::{BinOp, Type};
use crate::ir::hir::{ResolvedCallee, ResolvedExpr};
use crate::ir::proof_steps::{
    Eqn, Obligation, Proof, structural,
    term::{self, Term, canon},
};

fn sized(t: &Term) -> Option<Term> {
    match &t.node {
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
            if b == "__proof_size" && xs.len() == 1 =>
        {
            Some(canon(&xs[0]))
        }
        _ => None,
    }
}

impl Env<'_> {
    pub(crate) fn below_size_bound(&mut self, goal: &Term) -> Option<Proof> {
        if !self.length_ih.as_ref()?.structural {
            return None;
        }
        let ResolvedExpr::BinOp(BinOp::Lt, size, bound) = &goal.node else {
            return None;
        };
        let small = sized(size)?;
        let equations: Vec<_> = self.hyps.iter().map(|(_, e)| e.clone()).collect();
        let labels: Vec<_> = self.hyps.iter().map(|(h, _)| h.clone()).collect();
        for (h, e) in self.hyps.clone().into_iter().rev() {
            if e.rhs != term::boolean(true) {
                continue;
            }
            if e.lhs == *goal {
                return Some(Proof::Hyp(h));
            }
            let ResolvedExpr::BinOp(BinOp::Lte | BinOp::Lt, size, n) = &e.lhs.node else {
                continue;
            };
            if n != bound {
                continue;
            }
            let Some(large) = sized(size) else {
                continue;
            };
            if !structural::below(&small, &large, &equations) {
                continue;
            }
            let fact = structural::order(small.clone(), large.clone());
            let part = self.fresh_hyp();
            let body = crate::ir::proof_steps::linear::from_hyps(
                goal,
                true,
                &[(h, e.lhs, true), (part.clone(), fact.clone(), true)],
            )?;
            return Some(Proof::Have {
                name: part,
                fact,
                proof: Box::new(Proof::Subterm {
                    smaller: small,
                    larger: large,
                    hyps: labels,
                }),
                body: Box::new(body),
            });
        }
        None
    }

    /// An inner list induction carries its own size bound, so its tail and
    /// head remain below the outer tree even after the list is generalised.
    pub(crate) fn nested_list_induction(
        &mut self,
        on: &Term,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Proof> {
        let ih = self.length_ih.as_ref()?;
        if !ih.structural || ih.nested_lists.len() >= 2 {
            return None;
        }
        let Type::List(elem) = on.ty()?.clone() else {
            return None;
        };
        let mut taken: Vec<String> = ih.law.types.iter().map(|(n, _)| n.clone()).collect();
        collect_names(lhs, &mut taken);
        collect_names(rhs, &mut taken);
        collect_names(on, &mut taken);
        for (name, eq) in &self.hyps {
            taken.push(name.clone());
            collect_names(&eq.lhs, &mut taken);
            collect_names(&eq.rhs, &mut taken);
        }
        let v = match &on.node {
            ResolvedExpr::Ident(v) => v.clone(),
            _ => fresh("__proofList", &taken),
        };
        if ih.nested_lists.contains(&v) {
            return None;
        }
        let premise = ih.law.premise.as_ref()?;
        let first = match &premise.node {
            ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs) if b == "Bool.and" => &xs[0],
            _ => premise,
        };
        let ResolvedExpr::BinOp(BinOp::Lt, _, bound) = &first.node else {
            return None;
        };
        let fact = term::binop(
            BinOp::Lt,
            structural::measure(true, on.clone()),
            (**bound).clone(),
        );
        let from = self.below_size_bound(&fact)?;
        let name = self.fresh_hyp();
        let alias = term::var(&v);
        alias.set_ty(Type::List(elem));
        let general_lhs = term::replace(lhs, on, &alias).ok()?;
        let general_rhs = term::replace(rhs, on, &alias).ok()?;
        let mut types = self.length_ih.as_ref()?.law.types.clone();
        collect_types(&general_lhs, &mut types);
        collect_types(&general_rhs, &mut types);
        collect_types(on, &mut types);
        if !types.iter().any(|(n, _)| n == &v) {
            types.push((v.clone(), alias.ty()?.clone()));
        }
        let ob = Obligation {
            key: String::new(),
            ends: None,
            givens: types.iter().map(|(n, _)| n.clone()).collect(),
            lists: vec![v.clone()],
            ints: Vec::new(),
            finite: Vec::new(),
            types,
            premise: None,
            refined: Vec::new(),
            lhs: general_lhs,
            rhs: general_rhs,
        };
        let saved = self.hyps.clone();
        // Generalise an exact computed view in the hypotheses as well as in
        // the claim. Facts that then vary with the list are dropped; the
        // independently proved size bound below is the one fact carried to
        // the tail.
        self.hyps = self
            .hyps
            .iter()
            .map(|(n, e)| {
                Some((
                    n.clone(),
                    Eqn::new(
                        term::replace(&e.lhs, on, &alias).ok()?,
                        term::replace(&e.rhs, on, &alias).ok()?,
                    ),
                ))
            })
            .collect::<Option<Vec<_>>>()?;
        self.hyps.retain(|(_, e)| {
            let mut vars = Vec::new();
            term::free_vars(&e.lhs, &mut vars);
            term::free_vars(&e.rhs, &mut vars);
            !vars.contains(&v)
        });
        let general_fact = term::replace(&fact, on, &alias).ok()?;
        self.hyps
            .push((name.clone(), Eqn::new(general_fact, term::boolean(true))));
        self.length_ih.as_mut()?.nested_lists.push(v.clone());
        let out = self.list_induction_over(&v, &[], &[], &ob, depth);
        self.length_ih.as_mut()?.nested_lists.pop();
        self.hyps = saved;
        out.ok().and_then(|body| {
            let Proof::InductList {
                var,
                carried,
                nil,
                head,
                tail,
                general,
                ihs,
                cons,
                ..
            } = body
            else {
                return None;
            };
            Some(Proof::Have {
                name,
                fact,
                proof: Box::new(from),
                body: Box::new(Proof::InductList {
                    on: on.clone(),
                    var,
                    lhs: canon(lhs),
                    rhs: canon(rhs),
                    carried,
                    nil,
                    head,
                    tail,
                    general,
                    ihs,
                    cons,
                }),
            })
        })
    }
}

fn fresh(base: &str, taken: &[String]) -> String {
    if !taken.iter().any(|n| n == base) {
        return base.to_string();
    }
    (1..)
        .map(|n| format!("{base}{n}"))
        .find(|n| !taken.contains(n))
        .expect("an unused proof binder")
}

fn collect_names(t: &Term, out: &mut Vec<String>) {
    term::free_vars(t, out);
    for c in term::children(t) {
        collect_names(c, out);
    }
}

fn collect_types(t: &Term, out: &mut Vec<(String, Type)>) {
    if let ResolvedExpr::Ident(n) = &t.node
        && let Some(ty) = t.ty()
        && !out.iter().any(|(m, _)| m == n)
    {
        out.push((n.clone(), ty.clone()));
    }
    for c in term::children(t) {
        collect_types(c, out);
    }
}

/// A fact about a call can be useful where only that call occurs: e.g. a
/// bound on f(child) inside a sum. The induction still proves its premise.
pub(super) fn fact_instances(t: &Term, law: &crate::ir::proof_steps::LawRef, out: &mut Vec<Term>) {
    fn calls<'a>(t: &'a Term, out: &mut Vec<&'a Term>) {
        if matches!(t.node, ResolvedExpr::Call(ResolvedCallee::Fn(_), _)) {
            out.push(t);
        }
        for c in term::children(t) {
            calls(c, out);
        }
    }
    if matches!(t.node, ResolvedExpr::Match { .. }) {
        return;
    }
    let mut anchors = Vec::new();
    calls(&law.lhs, &mut anchors);
    for anchor in anchors {
        let mut found = Vec::new();
        if super::rewrite::matches(anchor, t, &law.givens, &mut found)
            && let Some(subst) = super::rewrite::ordered(&law.givens, found)
            && let Ok(fact) = term::subst(&law.lhs, &subst)
            && !out.contains(&fact)
        {
            out.push(fact);
        }
    }
    for c in term::children(t) {
        fact_instances(c, law, out);
    }
}
