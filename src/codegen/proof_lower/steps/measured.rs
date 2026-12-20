//! Inside an induction on a measure ([`super::measure`]): the calls whose
//! measure is smaller stay closed, and the claims the kernel lets a proof
//! cite there are used as rewrites, as whole equalities, or cut in as facts.
use super::env::Env;
use super::rewrite;
use crate::ast::{BinOp, Type};
use crate::ir::hir::{ResolvedCallee, ResolvedExpr};
use crate::ir::proof_steps::{
    Eqn, LawRef, Proof, WallRule,
    term::{self, Term, canon},
};

/// Most instances of the claims cut in where evaluation stops once.
const MAX_INSTANCES: usize = 12;
/// Most rounds of such facts on one path: a fact may hold a call that only
/// the next round reads, and a claim that reads its own result never ends.
const MAX_ROUNDS: usize = 2;
/// Most rounds of hypotheses opened on one path: each case of a given opens
/// what its hypotheses say of it once.
const MAX_OPENED: usize = 8;

/// One claim at smaller measures: its law, and the call of the claim its
/// measure was read at, over the law's own givens.
#[derive(Debug, Clone)]
pub(crate) struct SmallerLaw {
    pub law: LawRef,
    pub call: Term,
}

#[derive(Debug, Clone)]
pub(crate) struct MeasureIh {
    pub laws: Vec<SmallerLaw>,
    /// The termination condition at the current arguments, when its guard
    /// holds there, and the name the whole proof has it under. It is read
    /// case by case and kept out of the hypotheses: it says something of
    /// every call of the body, and every search would go through it all.
    pub ends: Option<(String, Term)>,
    /// The calls looked at, the hypotheses in scope then, and whether the
    /// measure is smaller there.
    pub smaller: Vec<(Term, Vec<(String, Eqn)>, bool)>,
    /// While a premise is being proved no call is looked at inside.
    pub busy: bool,
    /// The facts cut in on the way to this case, and in how many rounds.
    pub cut: Vec<String>,
    pub rounds: usize,
    /// How many rounds of opened hypotheses are in scope.
    pub opened: usize,
    /// The hypotheses those rounds read.
    pub read: Vec<(String, Eqn)>,
}

type Subst = Vec<(String, Term)>;

/// Every call of a function in `t` that reads no name bound inside `t`.
fn calls(t: &Term, bound: &mut Vec<String>, out: &mut Vec<Term>) {
    if let ResolvedExpr::Match { subject, arms } = &t.node {
        calls(subject, bound, out);
        for arm in arms {
            let before = bound.len();
            bound.extend(term::pattern_binders(&arm.pattern));
            calls(&arm.body, bound, out);
            bound.truncate(before);
        }
        return;
    }
    if matches!(&t.node, ResolvedExpr::Call(ResolvedCallee::Fn(_), _)) {
        let mut free = Vec::new();
        term::free_vars(t, &mut free);
        let c = canon(t);
        if !free.iter().any(|n| bound.contains(n)) && !out.contains(&c) {
            out.push(c);
        }
    }
    for c in term::children(t) {
        calls(c, bound, out);
    }
}

/// The lines of a `Bool.and` nested to the right, without opening a line.
fn spine(t: &Term) -> Vec<Term> {
    let mut out = Vec::new();
    let mut t = canon(t);
    while let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
        && b == "Bool.and"
        && args.len() == 2
    {
        let rest = canon(&args[1]);
        out.push(canon(&args[0]));
        t = rest;
    }
    out.push(t);
    out
}

fn position(t: &Term, name: &str, path: &mut Vec<usize>) -> bool {
    if matches!(&t.node, ResolvedExpr::Ident(n) if n == name) {
        return true;
    }
    for (i, c) in term::children(t).into_iter().enumerate() {
        path.push(i);
        if position(c, name, path) {
            return true;
        }
        path.pop();
    }
    false
}

fn has_equality(ty: Option<&Type>) -> bool {
    matches!(ty, Some(Type::Int | Type::Bool | Type::Str))
}

impl Env<'_> {
    /// The values the names of the current measure equal, each with the
    /// hypothesis that says so.
    fn measure_names(&self) -> Vec<(String, Term, String)> {
        self.hyps
            .iter()
            .rev()
            .filter_map(|(h, e)| {
                if term::bool_value(&e.rhs) != Some(true) {
                    return None;
                }
                let ResolvedExpr::BinOp(BinOp::Eq, value, name) = &e.lhs.node else {
                    return None;
                };
                match &name.node {
                    ResolvedExpr::Ident(n) if n.starts_with("__measure_") => {
                        Some((n.clone(), canon(value), h.clone()))
                    }
                    _ => None,
                }
            })
            .collect()
    }

    /// The termination condition read with givens replaced, as a case that
    /// replaces them everywhere has it; what it was before.
    pub(crate) fn measure_at(
        &mut self,
        at: &[(String, Term)],
    ) -> Result<Option<(String, Term)>, String> {
        let Some(ih) = self.measure_ih.as_mut() else {
            return Ok(None);
        };
        let before = ih.ends.clone();
        if let Some((_, t)) = ih.ends.as_mut() {
            *t = canon(&term::subst(t, at)?);
        }
        Ok(before)
    }

    /// What the termination condition gives in this case: its conjuncts
    /// down the arms the hypotheses choose, each with its proof.
    fn ending_facts(&mut self) -> Vec<(Term, Proof)> {
        let Some((name, condition)) = self.measure_ih.as_ref().and_then(|ih| ih.ends.clone())
        else {
            return Vec::new();
        };
        let mut todo = Vec::new();
        super::split_and(&condition, Proof::Hyp(name), &mut todo);
        let mut out = Vec::new();
        let mut steps = 0;
        while let Some((t, proof)) = todo.pop() {
            steps += 1;
            if steps > 200 {
                break;
            }
            if matches!(t.node, ResolvedExpr::Match { .. })
                && let Ok(ev) = self.whnf(&t)
                && !term::canon_eq(ev.chain.cur(), &t)
            {
                let (next, from) = ev.chain.finish();
                let proof = Proof::Trans {
                    terms: vec![next.clone(), t, term::boolean(true)],
                    steps: vec![Proof::Symm(Box::new(from)), proof],
                };
                super::split_and(&next, proof, &mut todo);
            } else if term::bool_value(&t).is_none() {
                out.push((t, proof));
            }
        }
        out
    }

    /// One line of a claim's premise at an instance.
    fn measure_line(&mut self, line: &Term) -> Option<Proof> {
        // The names of the current measure read as what they equal.
        let mut chain = super::chain::Chain::new(line);
        for (name, value, hyp) in self.measure_names() {
            loop {
                let mut path = Vec::new();
                if !position(chain.cur(), &name, &mut path) {
                    break;
                }
                let equal = Proof::Rule {
                    rule: WallRule::EqOfBeq,
                    subst: vec![("a".into(), value.clone()), ("b".into(), term::var(&name))],
                    premises: vec![Proof::Hyp(hyp.clone())],
                };
                chain.push_at(&path, Proof::Symm(Box::new(equal)), &value);
            }
        }
        let goal = chain.cur().clone();
        let proof = self.measure_fact(&goal)?;
        chain.push(proof, term::boolean(true));
        Some(chain.finish().1)
    }

    fn measure_fact(&mut self, goal: &Term) -> Option<Proof> {
        // The condition says it outright more often than not, and reading it
        // costs less than a search.
        let facts = self.ending_facts();
        if let Some((_, p)) = facts.iter().find(|(t, _)| term::canon_eq(t, goal)) {
            return Some(p.clone());
        }
        if let Some(p) = self.discharge(goal) {
            return Some(p);
        }
        // The same comparison may be written over other forms of the
        // arguments: then it follows from those facts.
        let level = self.hyps.len();
        let mut cuts = Vec::new();
        for (fact, proof) in facts {
            if self.hyp_for(&fact).is_none() {
                let name = self.fresh_hyp();
                self.hyps
                    .push((name.clone(), Eqn::new(fact.clone(), term::boolean(true))));
                cuts.push((name, fact, proof));
            }
        }
        let fuel = self.fuel;
        let found = self
            .discharge(goal)
            .or_else(|| self.prove_by_evaluation(goal, &term::boolean(true), 3).ok());
        self.fuel = fuel;
        self.hyps.truncate(level);
        Some(
            cuts.into_iter()
                .rev()
                .fold(found?, |body, (name, fact, from)| {
                    if !super::uses_hyp(&body, &name) {
                        return body;
                    }
                    Proof::Have {
                        name,
                        fact,
                        proof: Box::new(from),
                        body: Box::new(body),
                    }
                }),
        )
    }

    /// Whether the measure is smaller at the call `t`, so some claim may be
    /// cited there and the call stays closed.
    pub(crate) fn measure_covers(&mut self, t: &Term) -> bool {
        let Some(ih) = self.measure_ih.as_ref() else {
            return false;
        };
        let busy = ih.busy;
        let t = canon(t);
        let matching: Vec<(SmallerLaw, Subst)> = ih
            .laws
            .iter()
            .filter_map(|l| {
                let mut found = Vec::new();
                rewrite::matches(&l.call, &t, &l.law.givens, &mut found).then(|| (l.clone(), found))
            })
            .collect();
        // Nothing a premise needs is behind such a call, so it stays closed
        // there without asking.
        if matching.is_empty() || busy {
            return !matching.is_empty();
        }
        if let Some((_, _, known)) = ih
            .smaller
            .iter()
            // What holds under some hypotheses holds under more of them.
            .find(|(c, hs, yes)| {
                *c == t && (*hs == self.hyps || (*yes && self.hyps.starts_with(hs)))
            })
        {
            return *known;
        }
        self.set_measure_busy(true);
        let fuel = self.fuel;
        let smaller = matching.into_iter().any(|(l, subst)| {
            let Some(last) = l.law.premise.as_ref().and_then(|p| spine(p).pop()) else {
                return false;
            };
            term::subst(&last, &subst)
                .ok()
                .is_some_and(|line| self.measure_line(&canon(&line)).is_some())
        });
        self.fuel = fuel;
        self.set_measure_busy(false);
        let hyps = self.hyps.clone();
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.smaller.push((t, hyps, smaller));
        }
        smaller
    }

    fn set_measure_busy(&mut self, busy: bool) {
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.busy = busy;
        }
    }

    /// The law at `found`, the givens it leaves out read as the ones in
    /// scope, its premise proved.
    fn measure_instance(&mut self, l: &SmallerLaw, found: Subst) -> Option<(Subst, Proof)> {
        let mut found = found;
        for (n, ty) in &l.law.types {
            if !found.iter().any(|(k, _)| k == n) {
                let own = n.trim_start_matches('_').split_once('_')?.1;
                let own = own.trim_start_matches('_');
                if !self.givens.iter().any(|g| g == own) {
                    return None;
                }
                let v = term::var(own);
                v.set_ty(ty.clone());
                found.push((n.clone(), v));
            }
        }
        let subst = rewrite::ordered(&l.law.givens, found)?;
        let premise = canon(&term::subst(l.law.premise.as_ref()?, &subst).ok()?);
        let lines = spine(&premise);
        self.set_measure_busy(true);
        let fuel = self.fuel;
        let proofs: Option<Vec<Proof>> = lines.iter().map(|t| self.measure_line(t)).collect();
        self.fuel = fuel;
        self.set_measure_busy(false);
        let mut proofs = proofs?;
        let mut whole = lines.last()?.clone();
        let mut proof = proofs.pop()?;
        for (line, p) in lines.iter().rev().skip(1).zip(proofs.into_iter().rev()) {
            let t = canon(&term::bool_and(line.clone(), whole.clone()));
            proof = rewrite::both(&t, &whole, p, proof);
            whole = t;
        }
        let law = Proof::Law {
            law: l.law.key.clone(),
            subst: subst.clone(),
            premise: Some(Box::new(proof)),
        };
        Some((subst, law))
    }

    /// `t = true` by a claim that says it outright: a premise of a cited law
    /// may be what another law of the induction proves.
    pub(crate) fn measure_premise(&mut self, t: &Term) -> Option<Proof> {
        let ih = self.measure_ih.as_ref()?;
        if ih.busy {
            return None;
        }
        let t = canon(t);
        for l in ih.laws.clone() {
            let mut found = Vec::new();
            if term::bool_value(&l.law.rhs) == Some(true)
                && rewrite::matches(&l.law.lhs, &t, &l.law.givens, &mut found)
                && let Some((_, proof)) = self.measure_instance(&l, found)
            {
                return Some(proof);
            }
        }
        None
    }

    /// A claim whose left side is the call `t` itself, as a rewrite there.
    pub(crate) fn measure_rewrite(&mut self, t: &Term) -> Option<(Proof, Term)> {
        let ih = self.measure_ih.as_ref()?;
        if ih.busy {
            return None;
        }
        let t = canon(t);
        for l in ih.laws.clone() {
            if term::bool_value(&l.law.rhs) == Some(true) || rewrite::loops(&l.law).is_some() {
                continue;
            }
            let mut found = Vec::new();
            if !rewrite::matches(&l.law.lhs, &t, &l.law.givens, &mut found) {
                continue;
            }
            if let Some((subst, proof)) = self.measure_instance(&l, found) {
                let next = canon(&term::subst(&l.law.rhs, &subst).ok()?);
                if !term::canon_eq(&next, &t) {
                    return Some((proof, next));
                }
            }
        }
        None
    }

    /// `lhs = rhs` by one claim, either way round, or by the same shell
    /// around parts such a claim makes equal.
    pub(crate) fn measure_equality(&mut self, lhs: &Term, rhs: &Term) -> Option<Proof> {
        let ih = self.measure_ih.as_ref()?;
        if ih.busy {
            return None;
        }
        let laws = ih.laws.clone();
        let (lhs, rhs) = (canon(lhs), canon(rhs));
        if lhs == rhs {
            return Some(Proof::Refl(lhs));
        }
        for l in &laws {
            if term::bool_value(&l.law.rhs) == Some(true) && term::bool_value(&rhs) != Some(true) {
                continue;
            }
            for flipped in [false, true] {
                let (a, b) = if flipped { (&rhs, &lhs) } else { (&lhs, &rhs) };
                let mut found = Vec::new();
                if rewrite::matches(&l.law.lhs, a, &l.law.givens, &mut found)
                    && rewrite::matches(&l.law.rhs, b, &l.law.givens, &mut found)
                    && let Some((_, proof)) = self.measure_instance(l, found)
                {
                    return Some(if flipped {
                        Proof::Symm(Box::new(proof))
                    } else {
                        proof
                    });
                }
            }
        }
        if matches!(lhs.node, ResolvedExpr::Match { .. })
            || matches!(rhs.node, ResolvedExpr::Match { .. })
        {
            return None;
        }
        let (left, right) = (term::children(&lhs), term::children(&rhs));
        if left.is_empty() || left.len() != right.len() {
            return None;
        }
        let mut shell = lhs.clone();
        for (i, c) in right.iter().enumerate() {
            shell = term::with_child(&shell, i, (*c).clone());
        }
        if shell != rhs {
            return None;
        }
        let mut chain = super::chain::Chain::new(&lhs);
        for (i, (a, b)) in left.iter().zip(right).enumerate() {
            if *a != b {
                let proof = self.measure_equality(a, b)?;
                chain.push_at(&[i], proof, b);
            }
        }
        Some(chain.finish().1)
    }

    /// `lhs = rhs` where evaluation stopped inside an induction on a
    /// measure: by the claims at the smaller calls, by linear arithmetic for
    /// two Ints, or by the cases of the list or sum a call reads.
    pub(crate) fn close_measured(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Result<Proof, String>> {
        if self.measure_ih.as_ref()?.busy {
            return None;
        }
        if let Some(out) = self.open_hypotheses(lhs, rhs, depth) {
            return Some(out);
        }
        if let Some(out) = self.cut_in_measured(lhs, rhs, depth) {
            return Some(out);
        }
        if lhs.ty().or(rhs.ty()) == Some(&Type::Int) {
            let equal = canon(&term::binop(BinOp::Eq, lhs.clone(), rhs.clone()));
            if let Some((proof, value)) = self.decide_linearly(&equal)
                && term::bool_value(&value) == Some(true)
            {
                return Some(Ok(Proof::Rule {
                    rule: WallRule::EqOfBeq,
                    subst: vec![("a".into(), canon(lhs)), ("b".into(), canon(rhs))],
                    premises: vec![proof],
                }));
            }
        }
        if depth == 0 {
            return None;
        }
        for side in [lhs, rhs] {
            if let Some(st) = self.stuck_subject(side, true)
                && matches!(st.on.node, ResolvedExpr::Ident(_))
                && matches!(st.on.ty(), Some(Type::List(_)))
                && let Some(proof) = self.split_list_var(&st.on, lhs, rhs, depth, false)
            {
                return Some(Ok(proof));
            }
        }
        // A given of a recursive sum type opens into its constructors: the
        // calls on their fields have smaller measures.
        for side in [lhs, rhs] {
            if let Some(st) = self.stuck_subject(side, true)
                && matches!(st.on.node, ResolvedExpr::Ident(_))
                && matches!(st.on.ty(), Some(Type::Named { .. }))
            {
                return Some(self.split_once(st, lhs, rhs, depth, true));
            }
        }
        None
    }

    /// `a <= b` and `a >= b` from `a = b`, both sides evaluated as far as
    /// they go.
    fn two_orders(&mut self, a: &Term, b: &Term, equal: &Proof) -> Vec<(Term, Proof)> {
        let fuel = self.fuel;
        let (na, nb) = (self.normalize(a, 8), self.normalize(b, 8));
        self.fuel = fuel;
        let (Ok(na), Ok(nb)) = (na, nb) else {
            return Vec::new();
        };
        let ((na, pa), (nb, pb)) = (na.finish(), nb.finish());
        let mut out = Vec::new();
        for op in [BinOp::Lte, BinOp::Gte] {
            let same = canon(&term::binop(op, nb.clone(), nb.clone()));
            let Some(reflexive) = self.linear_proof(&same, true) else {
                continue;
            };
            let fact = canon(&term::binop(op, na.clone(), nb.clone()));
            let mut chain = super::chain::Chain::new(&fact);
            chain.push_at(&[0], Proof::Symm(Box::new(pa.clone())), a);
            chain.push_at(&[0], equal.clone(), b);
            chain.push_at(&[0], pb.clone(), &nb);
            chain.push(reflexive, term::boolean(true));
            out.push((fact, chain.finish().1));
        }
        out
    }

    /// The claims at the smaller calls `lhs` and `rhs` hold, cut in as
    /// facts, then `lhs = rhs` under them. `None` when there is none new.
    fn cut_in_measured(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Result<Proof, String>> {
        let ih = self.measure_ih.as_ref()?;
        if ih.busy || ih.rounds >= MAX_ROUNDS {
            return None;
        }
        let laws = ih.laws.clone();
        let cut = ih.cut.clone();
        let mut seen = Vec::new();
        for side in [lhs, rhs] {
            calls(side, &mut Vec::new(), &mut seen);
        }
        for (_, e) in self.hyps.iter().filter(|(h, _)| !cut.contains(h)) {
            calls(&e.lhs, &mut Vec::new(), &mut seen);
        }
        seen.retain(|c| self.measure_covers(c));
        if seen.is_empty() {
            return None;
        }
        let mut cuts: Vec<(String, Term, Proof)> = Vec::new();
        for l in &laws {
            let mut patterns = vec![l.call.clone()];
            for side in [&l.law.lhs, &l.law.rhs] {
                calls(side, &mut Vec::new(), &mut patterns);
            }
            // Every way to read the claim's calls as calls seen here.
            let mut ways: Vec<Subst> = vec![Vec::new()];
            for (k, p) in patterns.iter().enumerate() {
                let mut next = Vec::new();
                for way in &ways {
                    for c in &seen {
                        let mut found = way.clone();
                        if rewrite::matches(p, c, &l.law.givens, &mut found)
                            && !next.contains(&found)
                        {
                            next.push(found);
                        }
                    }
                }
                if next.is_empty() {
                    if k == 0 {
                        ways.clear();
                        break;
                    }
                    continue;
                }
                ways = next;
            }
            for way in ways {
                if cuts.len() >= MAX_INSTANCES {
                    break;
                }
                let Some((subst, proof)) = self.measure_instance(l, way) else {
                    continue;
                };
                let (Ok(a), Ok(b)) = (
                    term::subst(&l.law.lhs, &subst),
                    term::subst(&l.law.rhs, &subst),
                ) else {
                    continue;
                };
                let (a, b) = (canon(&a), canon(&b));
                // An equation of Ints is also its two orders, over what its
                // sides evaluate to: what linear arithmetic reads.
                if term::bool_value(&b) != Some(true)
                    && l.law.lhs.ty().or(l.law.rhs.ty()) == Some(&Type::Int)
                {
                    for (fact, proof) in self.two_orders(&a, &b, &proof) {
                        if self.hyp_for(&fact).is_none() && !cuts.iter().any(|(_, f, _)| *f == fact)
                        {
                            cuts.push((self.fresh_hyp(), fact, proof));
                        }
                    }
                }
                let (fact, proof) = if term::bool_value(&b) == Some(true) {
                    (a, proof)
                } else if a != b && has_equality(l.law.lhs.ty().or(l.law.rhs.ty())) {
                    let fact = term::binop(BinOp::Eq, a, b.clone());
                    let mut chain = super::chain::Chain::new(&fact);
                    chain.push_at(&[0], proof, &b);
                    chain.push(
                        Proof::Rule {
                            rule: WallRule::BeqRefl,
                            subst: vec![("a".into(), b)],
                            premises: Vec::new(),
                        },
                        term::boolean(true),
                    );
                    (canon(&fact), chain.finish().1)
                } else {
                    continue;
                };
                if self.hyp_for(&fact).is_some() || cuts.iter().any(|(_, f, _)| *f == fact) {
                    continue;
                }
                cuts.push((self.fresh_hyp(), fact, proof));
            }
        }
        if cuts.is_empty() {
            return None;
        }
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.cut.extend(cuts.iter().map(|(name, _, _)| name.clone()));
            ih.rounds += 1;
        }
        let out = self.under_facts(cuts, lhs, rhs, depth);
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.cut.truncate(cut.len());
            ih.rounds -= 1;
        }
        Some(out)
    }

    /// `lhs = rhs` with each true fact of `cuts` in scope under its name.
    fn under_facts(
        &mut self,
        cuts: Vec<(String, Term, Proof)>,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Result<Proof, String> {
        let level = self.hyps.len();
        for (name, fact, _) in &cuts {
            self.hyps
                .push((name.clone(), Eqn::new(fact.clone(), term::boolean(true))));
        }
        let out = self.prove_by_evaluation(lhs, rhs, depth);
        self.hyps.truncate(level);
        out.map(|body| {
            cuts.into_iter()
                .rev()
                .fold(body, |body, (name, fact, from)| {
                    if !super::uses_hyp(&body, &name) {
                        return body;
                    }
                    Proof::Have {
                        name,
                        fact,
                        proof: Box::new(from),
                        body: Box::new(body),
                    }
                })
        })
    }

    /// `lhs = rhs` with each call the hypotheses say is true opened as far
    /// as it goes: `good(Not(x))` says `good(x)`, which is what the premise
    /// of a claim asks for. `None` when that says nothing new.
    pub(crate) fn open_hypotheses(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Result<Proof, String>> {
        let ih = self.measure_ih.as_ref()?;
        if ih.busy || ih.opened >= MAX_OPENED {
            return None;
        }
        let before = ih.read.len();
        let unread: Vec<(String, Eqn)> = self
            .hyps
            .iter()
            .filter(|h| !ih.read.contains(h))
            .cloned()
            .collect();
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.read.extend(unread.iter().cloned());
        }
        let mut cuts: Vec<(String, Term, Proof)> = Vec::new();
        for (name, e) in unread {
            if term::bool_value(&e.rhs) != Some(true)
                || !matches!(
                    &e.lhs.node,
                    ResolvedExpr::Call(ResolvedCallee::Fn(_), _) | ResolvedExpr::Match { .. }
                )
            {
                continue;
            }
            // Under what the cases say of the givens alone: the facts say the
            // call itself is true, and would close it before it opens.
            let t = canon(&e.lhs);
            let hidden = self.hyps.clone();
            self.hyps
                .retain(|(_, e)| term::bool_value(&e.rhs).is_none());
            let ev = self.whnf(&t);
            self.hyps = hidden;
            let Ok(ev) = ev else {
                continue;
            };
            let next = ev.chain.cur().clone();
            if term::canon_eq(&next, &t) || term::bool_value(&next) == Some(true) {
                continue;
            }
            let proof = Proof::Trans {
                terms: vec![next.clone(), t, term::boolean(true)],
                steps: vec![Proof::Symm(Box::new(ev.chain.finish().1)), Proof::Hyp(name)],
            };
            let mut parts = Vec::new();
            super::split_and(&next, proof, &mut parts);
            for (fact, proof) in parts {
                let fact = canon(&fact);
                if self.hyp_for(&fact).is_none() && !cuts.iter().any(|(_, f, _)| *f == fact) {
                    cuts.push((self.fresh_hyp(), fact, proof));
                }
            }
        }
        if cuts.is_empty() {
            return None;
        }
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.opened += 1;
        }
        let out = self.under_facts(cuts, lhs, rhs, depth);
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.opened -= 1;
            ih.read.truncate(before);
        }
        Some(out)
    }
}
