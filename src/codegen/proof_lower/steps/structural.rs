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
        let ResolvedExpr::Ident(v) = &on.node else {
            return None;
        };
        if !matches!(on.ty(), Some(Type::List(_))) || ih.nested_lists.contains(v) {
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
        let mut types = self.length_ih.as_ref()?.law.types.clone();
        collect_types(lhs, &mut types);
        collect_types(rhs, &mut types);
        collect_types(on, &mut types);
        let ob = Obligation {
            key: String::new(),
            givens: types.iter().map(|(n, _)| n.clone()).collect(),
            lists: vec![v.clone()],
            ints: Vec::new(),
            finite: Vec::new(),
            types,
            premise: None,
            refined: Vec::new(),
            lhs: lhs.clone(),
            rhs: rhs.clone(),
        };
        let saved = self.hyps.clone();
        // A constructor equation involving this list is not true for all
        // its tails. Its proved size bound is the fact the induction carries.
        self.hyps.retain(|(_, e)| {
            let mut vars = Vec::new();
            term::free_vars(&e.lhs, &mut vars);
            term::free_vars(&e.rhs, &mut vars);
            !vars.contains(v)
        });
        self.hyps
            .push((name.clone(), Eqn::new(fact.clone(), term::boolean(true))));
        self.length_ih.as_mut()?.nested_lists.push(v.clone());
        let out = self.list_induction_over(v, &[], &[], &ob, depth);
        self.length_ih.as_mut()?.nested_lists.pop();
        self.hyps = saved;
        out.ok().map(|body| Proof::Have {
            name,
            fact,
            proof: Box::new(from),
            body: Box::new(body),
        })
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
