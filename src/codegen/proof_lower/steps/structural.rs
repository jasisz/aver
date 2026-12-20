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
    /// Use an equation IH as a rewrite at a smaller argument. Generalized
    /// variables absent from its left side keep their in-scope values;
    /// the emitted Law step records those choices and proves every premise.
    pub(crate) fn shorter_rewrite(&mut self, value: &Term) -> Option<(Proof, Term)> {
        let ih = self.length_ih.as_ref()?;
        if ih.busy || !ih.structural || term::bool_value(&ih.law.rhs) == Some(true) {
            return None;
        }
        let law = ih.law.clone();
        let mut found = Vec::new();
        if !super::rewrite::matches(&law.lhs, value, &law.givens, &mut found) {
            return None;
        }
        for n in &law.givens {
            if !found.iter().any(|(key, _)| key == n) {
                let v = term::var(n);
                let (_, ty) = law.types.iter().find(|(key, _)| key == n)?;
                v.set_ty(ty.clone());
                found.push((n.clone(), v));
            }
        }
        let subst = super::rewrite::ordered(&law.givens, found)?;
        let next = canon(&term::subst(&law.rhs, &subst).ok()?);
        if term::canon_eq(value, &next) {
            return None;
        }
        let premise = canon(&term::subst(law.premise.as_ref()?, &subst).ok()?);
        self.length_ih.as_mut()?.busy = true;
        let proof = self.shorter_premise(&premise);
        self.length_ih.as_mut()?.busy = false;
        Some((
            Proof::Law {
                law: law.key,
                subst,
                premise: Some(Box::new(proof?)),
            },
            next,
        ))
    }

    /// An equality IH is applied at both sides, so variables occurring
    /// only on its right are instantiated explicitly too. Congruence
    /// lifts the checked equality through matching expression shells;
    /// never descend under match binders. This uses the same Law and
    /// Subterm rules as predicate induction, with no equality test on
    /// the result type (which can itself be a recursive container).
    pub(crate) fn shorter_equality(&mut self, lhs: &Term, rhs: &Term) -> Option<Proof> {
        let ih = self.length_ih.as_ref()?;
        if ih.busy || term::bool_value(&ih.law.rhs) == Some(true) {
            return None;
        }
        let law = ih.law.clone();
        let (lhs, rhs) = (canon(lhs), canon(rhs));
        if lhs == rhs {
            return Some(Proof::Refl(lhs));
        }
        let mut found = Vec::new();
        if super::rewrite::matches(&law.lhs, &lhs, &law.givens, &mut found)
            && super::rewrite::matches(&law.rhs, &rhs, &law.givens, &mut found)
            && let Some(subst) = super::rewrite::ordered(&law.givens, found)
            && let Ok(premise) = term::subst(law.premise.as_ref()?, &subst)
        {
            self.length_ih.as_mut()?.busy = true;
            let proof = self.shorter_premise(&canon(&premise));
            self.length_ih.as_mut()?.busy = false;
            if let Some(proof) = proof {
                return Some(Proof::Law {
                    law: law.key,
                    subst,
                    premise: Some(Box::new(proof)),
                });
            }
        }
        if matches!(lhs.node, ResolvedExpr::Match { .. })
            || matches!(rhs.node, ResolvedExpr::Match { .. })
        {
            return None;
        }
        let left = term::children(&lhs);
        let right = term::children(&rhs);
        if left.is_empty() || left.len() != right.len() {
            return None;
        }
        let mut shell = lhs.clone();
        for (i, child) in right.iter().enumerate() {
            shell = term::with_child(&shell, i, (*child).clone());
        }
        if shell != rhs {
            return None;
        }
        let mut terms = vec![lhs.clone()];
        let mut steps = Vec::new();
        let mut current = lhs.clone();
        for (i, (a, b)) in left.iter().zip(right).enumerate() {
            if *a == b {
                continue;
            }
            let proof = self.shorter_equality(a, b)?;
            steps.push(Proof::Congr {
                ctx: term::with_child(&current, i, term::hole()),
                inner: Box::new(proof),
            });
            current = term::with_child(&current, i, b.clone());
            terms.push(current.clone());
        }
        Some(Proof::Trans { terms, steps })
    }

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

    /// The existing subterm and linear steps must justify this list before
    /// search may use it for an inner induction.
    pub(super) fn structural_list_bound(&mut self, on: &Term) -> Option<(Term, Proof)> {
        let ih = self.length_ih.as_ref()?;
        if !ih.structural {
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
        Some((fact, from))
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
        if !ih.structural || ih.busy || ih.nested_lists.len() >= 2 {
            return None;
        }
        let Type::List(elem) = on.ty()?.clone() else {
            return None;
        };
        let (fact, from) = self.structural_list_bound(on)?;
        // A predicate may still name the parent constructor. Expose only
        // facts about this exact view before replacing it with a fresh
        // list; exposing them afterwards would leave them about the old
        // vector, unrelated to the generalised head and tail.
        if let Some(proof) = self.nested_list_facts(on, lhs, rhs, depth) {
            return Some(proof);
        }
        // State the list claim after ordinary view reductions, so its
        // tail hypothesis has the same form as the recursive goal.
        let left = self.normalize(lhs, 8).ok()?;
        let right = self.normalize(rhs, 8).ok()?;
        if left.cur() != lhs || right.cur() != rhs {
            let proof = self.nested_list_induction(on, left.cur(), right.cur(), depth)?;
            let target = right.cur().clone();
            let mut left = left;
            left.push(proof, target);
            return Some(super::chain::meet(left, right));
        }
        if lhs == rhs {
            return Some(Proof::Refl(lhs.clone()));
        }
        // Induct on the differing arguments, then lift by congruence.
        // Keeping an outer constructor in the list claim would give an
        // unusable IH such as Box(map(tail, a)) = Box(map(tail, b)).
        if !matches!(lhs.node, ResolvedExpr::Match { .. })
            && !matches!(rhs.node, ResolvedExpr::Match { .. })
        {
            let ls = term::children(lhs);
            let rs = term::children(rhs);
            if !ls.is_empty() && ls.len() == rs.len() {
                let mut shell = lhs.clone();
                for (i, child) in rs.iter().enumerate() {
                    shell = term::with_child(&shell, i, (*child).clone());
                }
                if shell == *rhs
                    && ls
                        .iter()
                        .zip(&rs)
                        .all(|(a, b)| a == b || (contains(a, on) && contains(b, on)))
                {
                    let mut terms = vec![lhs.clone()];
                    let mut steps = Vec::new();
                    let mut current = lhs.clone();
                    for (i, (a, b)) in ls.iter().zip(rs).enumerate() {
                        if *a == b {
                            continue;
                        }
                        let proof = self.nested_list_induction(on, a, b, depth)?;
                        steps.push(Proof::Congr {
                            ctx: term::with_child(&current, i, term::hole()),
                            inner: Box::new(proof),
                        });
                        current = term::with_child(&current, i, b.clone());
                        terms.push(current.clone());
                    }
                    return Some(Proof::Trans { terms, steps });
                }
            }
        }
        let ih = self.length_ih.as_ref()?;
        if !ih.structural || ih.nested_lists.len() >= 2 {
            return None;
        }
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
        // the claim.
        let general: Vec<(String, Eqn)> = self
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
        let general_fact = term::replace(&fact, on, &alias).ok()?;
        // Boolean facts that vary with the list are carried by ordinary list
        // induction, and each use at the tail must prove them again: a fact
        // the claim does not need then costs the proof. So the claim alone
        // first, then with them. Other equalities are not induction premises.
        let varies = |e: &Eqn| {
            let mut vars = Vec::new();
            term::free_vars(&e.lhs, &mut vars);
            term::free_vars(&e.rhs, &mut vars);
            vars.contains(&v)
        };
        let carried = general
            .iter()
            .any(|(_, e)| varies(e) && term::bool_value(&e.rhs) == Some(true));
        let mut out = Err(String::new());
        for carry in [false, true] {
            if carry && !carried {
                break;
            }
            let mark = self.mark();
            self.hyps = general
                .iter()
                .filter(|(_, e)| !varies(e) || (carry && term::bool_value(&e.rhs) == Some(true)))
                .cloned()
                .collect();
            self.hyps.push((
                name.clone(),
                Eqn::new(general_fact.clone(), term::boolean(true)),
            ));
            self.length_ih.as_mut()?.nested_lists.push(v.clone());
            out = self.list_induction_over(&v, &[], &[], &ob, depth);
            self.length_ih.as_mut()?.nested_lists.pop();
            if out.is_ok() {
                break;
            }
            self.rewind(mark);
        }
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
            let body = Proof::Have {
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
            };
            Some(body)
        })
    }

    fn nested_list_facts(
        &mut self,
        on: &Term,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Proof> {
        let saved = self.hyps.clone();
        let mark = self.mark();
        let normal_fuel = self.normal_fuel;
        let outer_ih = self.length_ih.clone();
        let mut cuts = Vec::new();
        for (hyp, eq) in &saved {
            if term::bool_value(&eq.rhs) != Some(true)
                || contains(&eq.lhs, on)
                || !matches!(eq.lhs.node, ResolvedExpr::Call(ResolvedCallee::Fn(_), _))
            {
                continue;
            }
            let Some(view) = self.definition_fact(&eq.lhs, on) else {
                continue;
            };
            if !contains(&view.to, on) {
                continue;
            }
            let proof = Proof::Trans {
                terms: vec![view.to.clone(), canon(&eq.lhs), term::boolean(true)],
                steps: vec![
                    Proof::Symm(Box::new(view.proof.clone())),
                    Proof::Hyp(hyp.clone()),
                ],
            };
            let mut lines = Vec::new();
            super::split_and(&view.to, proof, &mut lines);
            for (line, proof) in lines {
                if !contains(&line, on) || self.hyp_for(&line).is_some() {
                    continue;
                }
                self.keep_needs(&view);
                let name = self.fresh_hyp();
                self.hyps
                    .push((name.clone(), Eqn::new(line.clone(), term::boolean(true))));
                cuts.push((name, line, proof));
            }
        }
        let result = if cuts.is_empty() {
            None
        } else {
            self.nested_list_induction(on, lhs, rhs, depth)
        };
        self.hyps = saved;
        if result.is_none() {
            self.rewind(mark);
            self.normal_fuel = normal_fuel;
            self.length_ih = outer_ih;
        }
        result.map(|body| {
            cuts.into_iter()
                .rev()
                .fold(body, |body, (name, fact, proof)| Proof::Have {
                    name,
                    fact,
                    proof: Box::new(proof),
                    body: Box::new(body),
                })
        })
    }
}

fn contains(t: &Term, part: &Term) -> bool {
    t == part
        || term::children(t)
            .into_iter()
            .any(|child| contains(child, part))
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
