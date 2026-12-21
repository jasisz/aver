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
    pub smaller: Vec<CallLookedAt>,
    /// While a premise is being proved no call is looked at inside.
    pub busy: bool,
    /// The facts cut in on the way to this case, and in how many rounds.
    pub cut: Vec<String>,
    pub rounds: usize,
    /// How many rounds of opened hypotheses are in scope.
    pub opened: usize,
    /// The hypotheses those rounds read.
    pub read: Vec<(String, Eqn)>,
    /// What the termination condition gives, and the hypotheses and the
    /// condition it was read under.
    pub facts: Option<EndingFacts>,
}

type CallLookedAt = (Term, Vec<(String, Eqn)>, bool);

type EndingFacts = (
    Vec<(String, Eqn)>,
    Option<(String, Term)>,
    Vec<(Term, Proof)>,
);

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

/// What the calls of the body give, the termination condition without the
/// bounds of the measure it begins with: a fact of its own, so that citing a
/// part of it does not repeat those.
pub(crate) const ENDS_CALLS: &str = "ends_calls";

/// The bounds a termination condition begins with, each with what follows
/// it, and what follows them all.
pub(crate) fn condition_parts(condition: &Term) -> (Vec<(Term, Term)>, Term) {
    let mut bounds = Vec::new();
    let mut t = canon(condition);
    while let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
        && b == "Bool.and"
        && args.len() == 2
        && matches!(args[0].node, ResolvedExpr::BinOp(BinOp::Lte, ..))
    {
        let rest = canon(&args[1]);
        bounds.push((canon(&args[0]), rest.clone()));
        t = rest;
    }
    (bounds, t)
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

/// Whether `t` is a builtin over a call that takes a value apart, as
/// `List.contains(refs((answer, seen)), x)` is.
fn reads_a_value(t: &Term) -> bool {
    matches!(&t.node, ResolvedExpr::Call(ResolvedCallee::Builtin(_), args)
        if args.iter().any(|a| matches!(&a.node, ResolvedExpr::Call(ResolvedCallee::Fn(_), xs)
            if xs.iter().any(|x| matches!(x.node, ResolvedExpr::Tuple(_) | ResolvedExpr::Ctor(..))))))
}

/// The statements that occur more than once in `sides`.
fn said_again(sides: &[&Term]) -> Vec<Term> {
    let mut atoms = Vec::new();
    sides.iter().for_each(|side| said_in(side, &mut atoms));
    (0..atoms.len())
        .filter(|&i| atoms[i + 1..].contains(&atoms[i]))
        .map(|i| atoms[i].clone())
        .collect()
}

/// The statements `t` joins by `Bool.and`, `Bool.or` and `Bool.not`.
fn said_in(t: &Term, out: &mut Vec<Term>) {
    match &t.node {
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), args)
            if matches!(b.as_str(), "Bool.and" | "Bool.or" | "Bool.not") =>
        {
            args.iter().for_each(|a| said_in(a, out));
        }
        _ if term::bool_value(t).is_none() && t.ty() == Some(&Type::Bool) => out.push(canon(t)),
        _ => {}
    }
}

/// Whether `t` compares a measure with itself, entry by entry.
fn compares_the_same(t: &Term) -> bool {
    match &t.node {
        ResolvedExpr::BinOp(BinOp::Lt, a, b) => term::canon_eq(a, b),
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) if b == "Bool.or" => {
            args.iter().all(compares_the_same)
        }
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) if b == "Bool.and" => {
            args.last().is_some_and(compares_the_same)
        }
        _ => term::bool_value(t) == Some(false),
    }
}

/// The path to `part` in `t`.
fn place(t: &Term, part: &Term, path: &mut Vec<usize>) -> bool {
    if *term::canon_ref(t) == *part {
        return true;
    }
    for (i, c) in term::children(t).into_iter().enumerate() {
        path.push(i);
        if place(c, part, path) {
            return true;
        }
        path.pop();
    }
    false
}

/// Whether `part` occurs in `t`.
fn mentions(t: &Term, part: &Term) -> bool {
    *term::canon_ref(t) == *part || term::children(t).into_iter().any(|c| mentions(c, part))
}

/// `value == __measure_k`: one entry of the current measure under its name.
pub(crate) fn names_the_measure(t: &Term) -> bool {
    matches!(&t.node, ResolvedExpr::BinOp(BinOp::Eq, _, name)
        if matches!(&name.node, ResolvedExpr::Ident(n) if n.starts_with("__measure_")))
}

/// Whether `t` is a `Bool.and` or a `Bool.or` of two.
fn connective(t: &Term) -> bool {
    matches!(&t.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), args)
        if matches!(b.as_str(), "Bool.and" | "Bool.or") && args.len() == 2)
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
    /// down the arms the hypotheses choose, each with its proof. Every line
    /// of a premise asks, so they are read once per case.
    fn ending_facts(&mut self) -> Vec<(Term, Proof)> {
        let Some(ih) = self.measure_ih.as_ref() else {
            return Vec::new();
        };
        if let Some((hyps, ends, facts)) = &ih.facts
            && *hyps == self.hyps
            && *ends == ih.ends
        {
            return facts.clone();
        }
        let ends = ih.ends.clone();
        let facts = self.read_ending();
        let hyps = self.hyps.clone();
        if let Some(ih) = self.measure_ih.as_mut() {
            ih.facts = Some((hyps, ends, facts.clone()));
        }
        facts
    }

    fn read_ending(&mut self) -> Vec<(Term, Proof)> {
        let Some((name, condition)) = self.measure_ih.as_ref().and_then(|ih| ih.ends.clone())
        else {
            return Vec::new();
        };
        let (bounds, calls) = condition_parts(&condition);
        let mut todo = Vec::new();
        super::split_and(&calls, Proof::Hyp(ENDS_CALLS.into()), &mut todo);
        let mut proof = Proof::Hyp(name);
        for (bound, rest) in bounds {
            let side = |rule: WallRule, proof: Proof| Proof::Rule {
                rule,
                subst: vec![("a".into(), bound.clone()), ("b".into(), rest.clone())],
                premises: vec![proof],
            };
            todo.push((bound.clone(), side(WallRule::AndElimL, proof.clone())));
            proof = side(WallRule::AndElimR, proof);
        }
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
        // Read as the termination condition is, the line is often one of the
        // facts it gives.
        if connective(line) {
            let fuel = self.fuel;
            let read = self.whnf(line);
            self.fuel = fuel;
            if let Ok(ev) = read
                && !ev.chain.is_empty()
            {
                let (form, from) = ev.chain.finish();
                let said = self
                    .ending_facts()
                    .into_iter()
                    .find(|(t, _)| term::canon_eq(t, &form));
                if let Some((_, proof)) = said {
                    return Some(Proof::Trans {
                        terms: vec![canon(line), form, term::boolean(true)],
                        steps: vec![from, proof],
                    });
                }
            }
        }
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
        // The call the claim is about, met again: no case makes it smaller.
        if compares_the_same(goal) {
            return None;
        }
        // A bound (`0 <= …`) is short to prove, and long to take out of the
        // condition, which says it after the bounds before it.
        if !connective(goal)
            && let Some(p) = self.entries(goal, false).or_else(|| {
                self.a_law_says(goal)
                    .then(|| self.discharge(goal))
                    .flatten()
            })
        {
            return Some(p);
        }
        // The condition says it outright more often than not, and reading it
        // costs less than a search.
        let facts = self.ending_facts();
        if let Some((_, p)) = facts.iter().find(|(t, _)| term::canon_eq(t, goal)) {
            return Some(p.clone());
        }
        // Entry by entry, so the search does not grow with their number.
        if let Some(p) = self.entries(goal, false) {
            return Some(p);
        }
        if (!connective(goal) || self.a_law_says(goal))
            && let Some(p) = self.discharge(goal)
        {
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
            .entries(goal, true)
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

    /// Whether a cited law states `t` outright.
    fn a_law_says(&self, t: &Term) -> bool {
        self.cited_all.iter().any(|l| {
            term::bool_value(&l.rhs) == Some(true)
                && rewrite::matches(&l.lhs, t, &l.givens, &mut Vec::new())
        })
    }

    /// `t = true` for a comparison of two measures, read entry by entry: the
    /// first entry that is smaller, the ones before it equal. `search` also
    /// looks for an entry's proof by evaluation, not by arithmetic alone.
    fn entries(&mut self, t: &Term, search: bool) -> Option<Proof> {
        let truth = term::boolean(true);
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
            && args.len() == 2
            && connective(t)
        {
            let (a, rest) = (canon(&args[0]), canon(&args[1]));
            if b == "Bool.and" {
                let first = self.entries(&a, search)?;
                let then = self.entries(&rest, search)?;
                return Some(rewrite::both(&canon(t), &rest, first, then));
            }
            let (side, hole, next, rule, subst) = match self.entries(&a, search) {
                Some(p) => (
                    p,
                    term::bool_or(term::hole(), rest.clone()),
                    term::bool_or(truth.clone(), rest.clone()),
                    WallRule::OrTrueL,
                    vec![("b".to_string(), rest)],
                ),
                None => (
                    self.entries(&rest, search)?,
                    term::bool_or(a.clone(), term::hole()),
                    term::bool_or(a.clone(), truth.clone()),
                    WallRule::OrTrueR,
                    vec![("a".to_string(), a)],
                ),
            };
            return Some(Proof::Trans {
                terms: vec![canon(t), canon(&next), truth],
                steps: vec![
                    Proof::Congr {
                        ctx: hole,
                        inner: Box::new(side),
                    },
                    Proof::Rule {
                        rule,
                        subst,
                        premises: Vec::new(),
                    },
                ],
            });
        }
        if let Some(v) = term::eval_closed(t) {
            return (term::bool_value(&v) == Some(true)).then(|| Proof::Compute {
                lhs: canon(t),
                rhs: truth,
            });
        }
        if let Some((proof, value)) = self.decide_linearly(t) {
            return (term::bool_value(&value) == Some(true)).then_some(proof);
        }
        if search { self.discharge(t) } else { None }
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
        // `a == b` where a claim says `a` is `b`.
        let ResolvedExpr::BinOp(BinOp::Eq, a, b) = &t.node else {
            return None;
        };
        if !self.has_equality(b.ty()) {
            return None;
        }
        let proof = self.measure_equality(a, b)?;
        let b = (**b).clone();
        Some(Proof::Trans {
            terms: vec![
                t.clone(),
                canon(&term::binop(BinOp::Eq, b.clone(), b.clone())),
                term::boolean(true),
            ],
            steps: vec![
                Proof::Congr {
                    ctx: term::binop(BinOp::Eq, term::hole(), b.clone()),
                    inner: Box::new(proof),
                },
                Proof::Rule {
                    rule: WallRule::BeqRefl,
                    subst: vec![("a".into(), b)],
                    premises: Vec::new(),
                },
            ],
        })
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
        if let Some(out) = self.one_name(lhs, rhs, depth, false) {
            return Some(out);
        }
        // A pair opens into its parts: one case, so nothing is lost by it.
        for side in [lhs, rhs] {
            if depth > 0
                && let Some(st) = self.stuck_subject(side, true)
                && matches!(st.on.node, ResolvedExpr::Ident(_))
                && matches!(st.on.ty(), Some(Type::Tuple(_)))
            {
                return Some(self.split_once(st, lhs, rhs, depth, true));
            }
        }
        if let Some(out) = self.open_hypotheses(lhs, rhs, depth) {
            return Some(out);
        }
        if let Some(out) = self.cut_in_measured(lhs, rhs, depth) {
            return Some(out);
        }
        if let Some(proof) = self.meets_a_claim(lhs, rhs) {
            return Some(Ok(proof));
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
        // The call the induction follows goes on inside an argument, before
        // anything else there is split.
        if let Some(out) = self.follow_the_call(lhs, rhs, depth) {
            return Some(out);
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
        self.said_twice(lhs, rhs, depth).map(Ok)
    }

    /// `lhs = true` where a hypothesis says the same of other arguments, and
    /// those that differ are calls which evaluation makes equal: a claim
    /// about two recursions at once speaks of a call of each, and the goal
    /// may have gone past one of them.
    fn meets_a_claim(&mut self, lhs: &Term, rhs: &Term) -> Option<Proof> {
        if term::bool_value(rhs) != Some(true) {
            return None;
        }
        let goal = canon(lhs);
        let ResolvedExpr::Call(ResolvedCallee::Fn(f), args) = &goal.node else {
            return None;
        };
        let ends = |id: &crate::ir::identity::FnId| {
            self.termination_laws.iter().any(|l| l.ends == Some(*id))
        };
        let call_of = |t: &Term| match &t.node {
            ResolvedExpr::Call(ResolvedCallee::Fn(id), _) => Some(*id),
            _ => None,
        };
        let mut found = Vec::new();
        for (name, e) in self.hyps.iter().rev() {
            if term::bool_value(&e.rhs) != Some(true) {
                continue;
            }
            let ResolvedExpr::Call(ResolvedCallee::Fn(g), known) = &e.lhs.node else {
                continue;
            };
            if g != f || known.len() != args.len() {
                continue;
            }
            let differ: Vec<(usize, Term, Term)> = args
                .iter()
                .zip(known.iter())
                .enumerate()
                .filter(|(_, (a, b))| !term::canon_eq(a, b))
                .map(|(i, (a, b))| (i, a.clone(), b.clone()))
                .collect();
            if !differ.is_empty()
                && differ
                    .iter()
                    .all(|(_, _, b)| call_of(b).is_some_and(|id| ends(&id)))
            {
                found.push((name.clone(), differ));
            }
        }
        for (name, differ) in found {
            let (fuel, named) = (self.fuel, self.next_hyp_count());
            let mut chain = super::chain::Chain::new(&goal);
            let met = differ
                .iter()
                .all(|(i, a, b)| match self.prove_by_evaluation(a, b, 0) {
                    Ok(proof) => {
                        chain.push_at(&[*i], proof, b);
                        true
                    }
                    Err(_) => false,
                });
            if met {
                chain.push(Proof::Hyp(name), term::boolean(true));
                return Some(chain.finish().1);
            }
            self.fuel = fuel;
            self.rewind_hyp_count(named);
        }
        None
    }

    /// `lhs = rhs` with a call inside of a function some claim is about, where
    /// no claim applies yet, read one opening further, or by the Bool its
    /// body waits for.
    fn follow_the_call(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Result<Proof, String>> {
        for side in [lhs, rhs] {
            let mut found = Vec::new();
            calls(side, &mut Vec::new(), &mut found);
            for call in found {
                let ResolvedExpr::Call(ResolvedCallee::Fn(id), _) = &call.node else {
                    continue;
                };
                if call == *term::canon_ref(side)
                    || !self.termination_laws.iter().any(|l| l.ends == Some(*id))
                    || self.measure_covers(&call)
                {
                    continue;
                }
                let fuel = self.fuel;
                let Ok(ev) = self.whnf(&call) else {
                    self.fuel = fuel;
                    continue;
                };
                let reads = match &ev.chain.cur().node {
                    ResolvedExpr::Match { subject, .. } if subject.ty() == Some(&Type::Bool) => {
                        Some(canon(subject))
                    }
                    _ => None,
                };
                let waits = ev
                    .blocked
                    .clone()
                    .or(reads)
                    .filter(|g| self.hyp_for(g).is_none());
                if let Some(on) = waits
                    && matches!(on.node, ResolvedExpr::Ident(_))
                {
                    self.fuel = fuel;
                    return Some(
                        self.split_or_undo(&on, lhs, rhs, depth)
                            .ok_or_else(|| self.stopped_at(lhs, rhs)),
                    );
                }
                if ev.chain.is_empty() || matches!(ev.chain.cur().node, ResolvedExpr::Match { .. })
                {
                    self.fuel = fuel;
                    continue;
                }
                let (to, step) = ev.chain.finish();
                let mut sides = Vec::new();
                for t in [lhs, rhs] {
                    let mut chain = super::chain::Chain::new(t);
                    let mut path = Vec::new();
                    while place(chain.cur(), &call, &mut path) {
                        chain.push_at(&path, step.clone(), &to);
                        path.clear();
                    }
                    sides.push(chain);
                }
                let right = sides.pop()?;
                let mut left = sides.pop()?;
                return Some(
                    self.prove_by_evaluation(left.cur(), right.cur(), depth)
                        .map(|proof| {
                            left.push(proof, right.cur().clone());
                            super::chain::meet(left, right)
                        }),
                );
            }
        }
        None
    }

    /// A statement that says one thing more than once is settled by what
    /// that is, whatever it means.
    pub(crate) fn said_twice(&mut self, lhs: &Term, rhs: &Term, depth: usize) -> Option<Proof> {
        let on = said_again(&[lhs, rhs])
            .into_iter()
            .find(|on| self.hyp_for(on).is_none())?;
        self.split_or_undo(&on, lhs, rhs, depth)
    }

    /// `lhs = rhs` where a hypothesis says two names are equal: the first
    /// is read as the second on both sides, as evaluation reads it. With
    /// `only_to_repeat`, only where a statement then occurs twice.
    pub(crate) fn one_name(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
        only_to_repeat: bool,
    ) -> Option<Result<Proof, String>> {
        let (from, to, equal) = self.hyps.iter().find_map(|(h, e)| {
            let ResolvedExpr::BinOp(BinOp::Eq, a, b) = &e.lhs.node else {
                return None;
            };
            let (ResolvedExpr::Ident(x), ResolvedExpr::Ident(y)) = (&a.node, &b.node) else {
                return None;
            };
            let read = |t: &Term| position(t, x, &mut Vec::new());
            if term::bool_value(&e.rhs) != Some(true)
                || x == y
                || y.starts_with("__measure_")
                || !self.has_equality(a.ty().or(b.ty()))
                || !(read(lhs) || read(rhs))
            {
                return None;
            }
            let equal = Proof::Rule {
                rule: WallRule::EqOfBeq,
                subst: vec![("a".into(), canon(a)), ("b".into(), canon(b))],
                premises: vec![Proof::Hyp(h.clone())],
            };
            Some((x.clone(), canon(b), equal))
        })?;
        let mut sides = Vec::new();
        for side in [lhs, rhs] {
            let mut chain = super::chain::Chain::new(side);
            let mut path = Vec::new();
            while position(chain.cur(), &from, &mut path) {
                chain.push_at(&path, equal.clone(), &to);
                path.clear();
            }
            sides.push(chain.finish());
        }
        let (right, from_right) = sides.pop()?;
        let (left, from_left) = sides.pop()?;
        if only_to_repeat && said_again(&[&left, &right]).is_empty() {
            return None;
        }
        // What is known of the first is known of the second.
        let mut cuts = Vec::new();
        for (h, e) in self.hyps.clone() {
            if term::bool_value(&e.rhs) != Some(true)
                || matches!(e.lhs.node, ResolvedExpr::BinOp(BinOp::Eq, ..))
                || !position(&e.lhs, &from, &mut Vec::new())
            {
                continue;
            }
            let mut path = Vec::new();
            let mut chain = super::chain::Chain::new(&e.lhs);
            while position(chain.cur(), &from, &mut path) {
                chain.push_at(&path, equal.clone(), &to);
                path.clear();
            }
            let (fact, read) = chain.finish();
            if self.hyp_for(&fact).is_none() && !cuts.iter().any(|(_, f, _)| *f == fact) {
                let proof = Proof::Trans {
                    terms: vec![fact.clone(), canon(&e.lhs), term::boolean(true)],
                    steps: vec![Proof::Symm(Box::new(read)), Proof::Hyp(h)],
                };
                cuts.push((self.fresh_hyp(), fact, proof));
            }
        }
        Some(
            self.under_facts(cuts, &left, &right, depth)
                .map(|same| Proof::Trans {
                    terms: vec![canon(lhs), left, right, canon(rhs)],
                    steps: vec![from_left, same, Proof::Symm(Box::new(from_right))],
                }),
        )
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

    /// Whether `fact` is what a `shrinks` law asks of a call of its
    /// function. The kernel opens the call where that stands among the
    /// hypotheses, which no step of the proof names.
    pub(crate) fn opens_a_call(&self, fact: &Term) -> bool {
        self.termination_laws_used().iter().any(|l| {
            l.when()
                .is_some_and(|w| rewrite::matches(w, fact, &l.givens, &mut Vec::new()))
        })
    }

    /// Whether `==` at `ty` says the two are equal.
    fn has_equality(&self, ty: Option<&Type>) -> bool {
        ty.is_some_and(|ty| self.inputs.symbol_table.beq_is_equality(ty))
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
                } else if a != b && self.has_equality(l.law.lhs.ty().or(l.law.rhs.ty())) {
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
        self.read_in_this_case(&mut cuts);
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

    /// A fact that speaks of a call whose value this case knows, read with
    /// that value too.
    fn read_in_this_case(&mut self, cuts: &mut Vec<(String, Term, Proof)>) {
        let values: Vec<Term> = self
            .hyps
            .iter()
            .filter(|(_, e)| {
                matches!(
                    e.rhs.node,
                    ResolvedExpr::Tuple(_) | ResolvedExpr::Ctor(..) | ResolvedExpr::List(_)
                ) && matches!(e.lhs.node, ResolvedExpr::Call(..))
            })
            .map(|(_, e)| canon(&e.lhs))
            .collect();
        if values.is_empty() {
            return;
        }
        for (name, fact, _) in cuts.clone() {
            if !values.iter().any(|v| mentions(&fact, v)) {
                continue;
            }
            let fuel = self.fuel;
            let read = self.normalize(&fact, 8);
            self.fuel = fuel;
            let Ok(chain) = read else {
                continue;
            };
            let (form, from) = chain.finish();
            if term::bool_value(&form).is_some()
                || form == fact
                || self.hyp_for(&form).is_some()
                || cuts.iter().any(|(_, f, _)| *f == form)
            {
                continue;
            }
            let proof = Proof::Trans {
                terms: vec![form.clone(), fact, term::boolean(true)],
                steps: vec![Proof::Symm(Box::new(from)), Proof::Hyp(name)],
            };
            cuts.push((self.fresh_hyp(), form, proof));
        }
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
                    if !super::uses_hyp(&body, &name) && !self.opens_a_call(&fact) {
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
            // A given this case knows is said so in what speaks of a call
            // at it: the premise of a claim is read at the value.
            if let (ResolvedExpr::Ident(x), Some(_)) = (&e.lhs.node, term::bool_value(&e.rhs)) {
                self.said_at_the_value(&name, x, &e, &mut cuts);
                continue;
            }
            if term::bool_value(&e.rhs) != Some(true)
                || !(matches!(
                    &e.lhs.node,
                    ResolvedExpr::Call(ResolvedCallee::Fn(_), _) | ResolvedExpr::Match { .. }
                ) || reads_a_value(&e.lhs))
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
            let mut parts = Vec::new();
            // A line that lets a call open is kept whole too: evaluated, it
            // falls into its own lines.
            if let ResolvedExpr::Call(ResolvedCallee::Fn(id), _) = &t.node
                && let Some((unfold, body)) = self.wrapper_unfold(&t)
            {
                let proof = Proof::Trans {
                    terms: vec![body.clone(), t.clone(), term::boolean(true)],
                    steps: vec![Proof::Symm(Box::new(unfold)), Proof::Hyp(name.clone())],
                };
                let mut lines = Vec::new();
                super::split_and(&body, proof, &mut lines);
                lines.retain(|(line, _)| self.opens_a_call(line));
                if !lines.is_empty() {
                    self.mark_used(*id);
                    parts.extend(lines);
                }
            }
            let proof = Proof::Trans {
                terms: vec![next.clone(), t, term::boolean(true)],
                steps: vec![Proof::Symm(Box::new(ev.chain.finish().1)), Proof::Hyp(name)],
            };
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

    /// Each fact about a call that names the given `x`, with the value the
    /// hypothesis `split` says it has.
    fn said_at_the_value(
        &mut self,
        split: &str,
        x: &str,
        e: &Eqn,
        cuts: &mut Vec<(String, Term, Proof)>,
    ) {
        let hole = term::hole();
        if let Some(ty) = e.lhs.ty() {
            hole.set_ty(ty.clone());
        }
        for (name, known) in self.hyps.clone() {
            let ResolvedExpr::Call(ResolvedCallee::Fn(_), args) = &known.lhs.node else {
                continue;
            };
            if term::bool_value(&known.rhs) != Some(true)
                || !args
                    .iter()
                    .any(|a| matches!(&a.node, ResolvedExpr::Ident(n) if n == x))
            {
                continue;
            }
            let (Ok(ctx), Ok(fact)) = (
                term::subst(&known.lhs, &[(x.to_string(), hole.clone())]),
                term::subst(&known.lhs, &[(x.to_string(), canon(&e.rhs))]),
            ) else {
                continue;
            };
            let fact = canon(&fact);
            if self.hyp_for(&fact).is_some() || cuts.iter().any(|(_, f, _)| *f == fact) {
                continue;
            }
            let proof = Proof::Trans {
                terms: vec![fact.clone(), canon(&known.lhs), term::boolean(true)],
                steps: vec![
                    Proof::Symm(Box::new(Proof::Congr {
                        ctx,
                        inner: Box::new(Proof::Hyp(split.to_string())),
                    })),
                    Proof::Hyp(name),
                ],
            };
            let said = self.fresh_hyp();
            // Its parts are in scope already.
            if let Some(ih) = self.measure_ih.as_mut() {
                ih.read
                    .push((said.clone(), Eqn::new(fact.clone(), term::boolean(true))));
            }
            cuts.push((said, fact, proof));
        }
    }
}
