//! Rewriting with equations: cited laws and wall rules, oriented left to
//! right, applied at the outermost-leftmost position whose premises the
//! producer can prove (closed computation, a hypothesis, or a range fact
//! derived from one).

use crate::ast::BinOp;
use crate::ir::hir::{BuiltinIntrinsic, ResolvedCallee, ResolvedExpr, ResolvedStrPart};
use crate::ir::proof_steps::term::{self, Term, canon};
use crate::ir::proof_steps::{Eqn, LawRef, Proof, WallRule};

use super::chain::Chain;
use super::env::Env;

/// The most evaluation steps proving one premise by evaluation may take
/// ([`Env::discharge`]).
const DISCHARGE_FUEL: usize = 100;

/// Same node apart from children.
fn head_eq(a: &Term, b: &Term) -> bool {
    use ResolvedExpr as E;
    match (&a.node, &b.node) {
        (E::Literal(x), E::Literal(y)) => {
            x == y || term::int_value(a).is_some() && term::int_value(a) == term::int_value(b)
        }
        (E::Ident(x), E::Ident(y)) => x == y,
        (E::Attr(_, f), E::Attr(_, g)) => f == g,
        (E::Call(c, xs), E::Call(d, ys)) => c == d && xs.len() == ys.len(),
        (E::BinOp(o, ..), E::BinOp(p, ..)) => o == p,
        (E::Neg(_), E::Neg(_)) => true,
        (E::Ctor(c, xs), E::Ctor(d, ys)) => c == d && xs.len() == ys.len(),
        (E::List(xs), E::List(ys)) | (E::Tuple(xs), E::Tuple(ys)) => xs.len() == ys.len(),
        (
            E::RecordCreate {
                type_name: s,
                fields: f,
                ..
            },
            E::RecordCreate {
                type_name: t,
                fields: g,
                ..
            },
        ) => s == t && f.iter().map(|x| &x.0).eq(g.iter().map(|x| &x.0)),
        (E::InterpolatedStr(p), E::InterpolatedStr(q)) => {
            p.len() == q.len()
                && p.iter().zip(q).all(|pair| match pair {
                    (ResolvedStrPart::Literal(x), ResolvedStrPart::Literal(y)) => x == y,
                    (ResolvedStrPart::Parsed(_), ResolvedStrPart::Parsed(_)) => true,
                    _ => false,
                })
        }
        _ => false,
    }
}

/// First-order matching of `pat` (variables `vars`) against `t`.
pub(crate) fn matches(
    pat: &Term,
    t: &Term,
    vars: &[String],
    out: &mut Vec<(String, Term)>,
) -> bool {
    if let ResolvedExpr::Ident(n) | ResolvedExpr::Resolved { name: n, .. } = &pat.node
        && vars.contains(n)
    {
        if let Some((_, bound)) = out.iter().find(|(k, _)| k == n) {
            return term::canon_eq(bound, t);
        }
        out.push((n.clone(), canon(t)));
        return true;
    }
    if term::int_value(pat).is_some() || term::int_value(t).is_some() {
        return term::int_value(pat).is_some() && term::int_value(pat) == term::int_value(t);
    }
    if matches!(pat.node, ResolvedExpr::Match { .. }) {
        return false;
    }
    if !head_eq(pat, t) {
        return false;
    }
    let (ps, ts) = (term::children(pat), term::children(t));
    ps.len() == ts.len() && ps.iter().zip(ts).all(|(p, c)| matches(p, c, vars, out))
}

pub(crate) fn ordered(vars: &[String], found: Vec<(String, Term)>) -> Option<Vec<(String, Term)>> {
    vars.iter()
        .map(|v| found.iter().find(|(k, _)| k == v).cloned())
        .collect()
}

/// An equation the rewriter may apply left to right.
#[derive(Clone)]
pub(crate) enum Equation {
    Law(Box<LawRef>),
    Wall(WallRule),
    /// The whole-body equation (arm 0) of a definition.
    Unfold(crate::ir::identity::FnId),
    /// `lhs = rhs` for two closed terms, which compute shows: a builtin
    /// on literals (`List.len([]) = 0`).
    Closed(Box<(Term, Term)>),
}

/// `t = true` for `t = Bool.and(a, b)`, from `pa : a = true` and
/// `pb : b = true`: `Bool.and(a, b)` is `Bool.and(true, b)` by `pa`, which
/// is `b`, which is `true` by `pb`.
pub(crate) fn both(t: &Term, b: &Term, pa: Proof, pb: Proof) -> Proof {
    let truth = term::boolean(true);
    Proof::Trans {
        terms: vec![
            t.clone(),
            canon(&term::bool_and(truth.clone(), b.clone())),
            b.clone(),
            truth,
        ],
        steps: vec![
            Proof::Congr {
                ctx: term::bool_and(term::hole(), b.clone()),
                inner: Box::new(pa),
            },
            Proof::Rule {
                rule: WallRule::AndTrueL,
                subst: vec![("b".into(), b.clone())],
                premises: Vec::new(),
            },
            pb,
        ],
    }
}

impl Env<'_> {
    /// Try a cited equality before unfolding erases the constructor it
    /// mentions. Read only known case equations into the goal; do not
    /// evaluate function calls or feed the law's result back to rewriting.
    /// A later retry under newly exposed facts can then discharge its guard.
    pub(super) fn cited_before_unfold(&mut self, lhs: &Term, rhs: &Term) -> Option<Proof> {
        if !self
            .cited_all
            .iter()
            .any(|law| head_eq(&law.lhs, lhs) || head_eq(&law.rhs, lhs))
        {
            return None;
        }
        fn replace(t: &Term, on: &Term, value: &Term, hyp: &str) -> Chain {
            let mut chain = Chain::new(t);
            if term::canon_eq(t, on) {
                chain.push(Proof::Hyp(hyp.into()), value.clone());
            } else if !matches!(t.node, ResolvedExpr::Match { .. }) {
                for (i, child) in term::children(t).into_iter().enumerate() {
                    let sub = replace(child, on, value, hyp);
                    if !sub.is_empty() {
                        let (to, proof) = sub.finish();
                        chain.push_at(&[i], proof, &to);
                    }
                }
            }
            chain
        }
        let mut sides = [Chain::new(lhs), Chain::new(rhs)];
        for (hyp, eq) in self.hyps.iter().rev() {
            if !matches!(
                eq.rhs.node,
                ResolvedExpr::Ctor(..)
                    | ResolvedExpr::List(_)
                    | ResolvedExpr::Tuple(_)
                    | ResolvedExpr::Literal(_)
            ) && !matches!(&eq.rhs.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), _)
                    if b == "List.prepend")
            {
                continue;
            }
            for side in &mut sides {
                let sub = replace(side.cur(), &eq.lhs, &eq.rhs, hyp);
                if !sub.is_empty() {
                    let (to, proof) = sub.finish();
                    side.push(proof, to);
                }
            }
        }
        let [mut left, right] = sides;
        let mark = self.mark();
        let normal = self.normal_fuel;
        let Some(proof) = self.direct_equal(left.cur(), right.cur()) else {
            self.rewind(mark);
            self.normal_fuel = normal;
            return None;
        };
        left.push(proof, right.cur().clone());
        Some(super::chain::meet(left, right))
    }

    /// A needed induction premise can be a conjunct of a known predicate
    /// after one cited equation. Apply that equation once at the known
    /// fact, then project its conjunction; do not split the unknown child
    /// merely to unfold the predicate which is already known to hold.
    pub(super) fn cited_conjunct(&mut self, wanted: &Term, unconditional: bool) -> Option<Proof> {
        fn may_project(t: &Term, wanted: &Term) -> bool {
            if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs) = &t.node
                && b == "Bool.and"
                && xs.len() == 2
            {
                return xs.iter().any(|x| may_project(x, wanted));
            }
            matches!(
                t.node,
                ResolvedExpr::Ident(_) | ResolvedExpr::Resolved { .. }
            ) || head_eq(t, wanted)
        }
        for law in self.cited_all.clone() {
            if unconditional && law.premise.is_some() {
                continue;
            }
            if !matches!(&law.rhs.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
                if b == "Bool.and" && xs.len() == 2)
            {
                continue;
            }
            // The normalization search runs at every child. An unrelated
            // conclusion cannot project this goal, regardless of the parent.
            if unconditional && !may_project(&law.rhs, wanted) {
                continue;
            }
            for (hyp, eq) in self.hyps.clone().into_iter().rev() {
                if term::bool_value(&eq.rhs) != Some(true) {
                    continue;
                }
                let Some((step, to)) =
                    self.try_equation(&Equation::Law(Box::new(law.clone())), &eq.lhs)
                else {
                    continue;
                };
                let from = Proof::Trans {
                    terms: vec![canon(&to), canon(&eq.lhs), term::boolean(true)],
                    steps: vec![Proof::Symm(Box::new(step)), Proof::Hyp(hyp)],
                };
                let mut lines = Vec::new();
                super::split_and(&to, from, &mut lines);
                if let Some((_, proof)) = lines
                    .into_iter()
                    .find(|(line, _)| term::canon_eq(line, wanted))
                {
                    self.use_law(law);
                    return Some(proof);
                }
            }
        }
        None
    }

    /// Complete missing arguments from a known premise or one of its
    /// conjuncts, then check every premise at the existing one-level limit.
    pub(super) fn cited_parent_fact(&mut self, wanted: &Term) -> Option<Proof> {
        if self.proving_cited_when {
            return None;
        }
        for law in self.cited_all.clone() {
            if term::bool_value(&law.rhs) != Some(true) {
                continue;
            }
            let Some(when) = &law.premise else {
                continue;
            };
            let mut found = Vec::new();
            if !matches(&law.lhs, wanted, &law.givens, &mut found)
                || ordered(&law.givens, found.clone()).is_some()
            {
                continue;
            }
            let mut patterns = vec![when.clone()];
            let parts = super::when_lines(when);
            if parts.len() > 1 {
                patterns.extend(parts.into_iter().map(|(part, _)| part));
            }
            for pattern in patterns {
                for (name, eq) in self.hyps.clone().into_iter().rev() {
                    if term::bool_value(&eq.rhs) != Some(true) {
                        continue;
                    }
                    let mut complete = found.clone();
                    if !matches(&pattern, &eq.lhs, &law.givens, &mut complete) {
                        continue;
                    }
                    let Some(subst) = ordered(&law.givens, complete) else {
                        continue;
                    };
                    if law.fact.is_some() && !self.equality_types_fit(&law, &subst) {
                        continue;
                    }
                    let premise = if pattern == *when {
                        Proof::Hyp(name)
                    } else {
                        let Ok(instance) = term::subst(when, &subst) else {
                            continue;
                        };
                        self.proving_cited_when = true;
                        let proof = self.discharge_when(&law, &instance);
                        self.proving_cited_when = false;
                        let Some(proof) = proof else { continue };
                        proof
                    };
                    self.use_law(law.clone());
                    return Some(Proof::Law {
                        law: law.key,
                        subst,
                        premise: Some(Box::new(premise)),
                    });
                }
            }
        }
        None
    }

    /// Prove `t = true`, for a Bool `t`.
    pub(crate) fn discharge(&mut self, t: &Term) -> Option<Proof> {
        self.discharge_here(t).or_else(|| self.measure_premise(t))
    }

    fn discharge_here(&mut self, t: &Term) -> Option<Proof> {
        let t = canon(t);
        if let Some(v) = term::eval_closed(&t)
            && term::bool_value(&v) == Some(true)
        {
            return Some(Proof::Compute {
                lhs: t,
                rhs: term::boolean(true),
            });
        }
        if let Some((name, v)) = self.hyp_for(&t)
            && term::bool_value(&v) == Some(true)
        {
            return Some(Proof::Hyp(name));
        }
        // A conjunct of a true hypothesis.
        for (name, e) in self.hyps.clone() {
            if term::bool_value(&e.rhs) != Some(true) {
                continue;
            }
            if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &e.lhs.node
                && b == "Bool.and"
                && args.len() == 2
            {
                for (i, rule) in [(0, WallRule::AndElimL), (1, WallRule::AndElimR)] {
                    if *term::canon_ref(&args[i]) == t {
                        return Some(Proof::Rule {
                            rule,
                            subst: vec![
                                ("a".into(), args[0].clone()),
                                ("b".into(), args[1].clone()),
                            ],
                            premises: vec![Proof::Hyp(name.clone())],
                        });
                    }
                }
            }
        }
        // The negation of a side of a disjunction stated false.
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
            && b == "Bool.not"
            && args.len() == 1
            && let Some(side) = self.disjunct_of_hyp(&args[0])
        {
            let negated = canon(&term::bool_not(term::boolean(false)));
            return Some(Proof::Trans {
                terms: vec![t.clone(), negated.clone(), term::boolean(true)],
                steps: vec![
                    Proof::Congr {
                        ctx: term::bool_not(term::hole()),
                        inner: Box::new(side),
                    },
                    Proof::Compute {
                        lhs: negated,
                        rhs: term::boolean(true),
                    },
                ],
            });
        }
        // A fact inside a hypothesis that calls a predicate.
        if let Some(proof) = self.view_for(&t) {
            return Some(proof);
        }
        // Premises of cited helpers need the same parent facts as ordinary
        // evaluation, under the same one-level premise-search limit.
        if self.open_nested
            && let Some(proof) = self
                .cited_conjunct(&t, true)
                .or_else(|| self.cited_parent_fact(&t))
        {
            return Some(proof);
        }
        // `0 <= e && e < n`: a range fact.
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
            && b == "Bool.and"
            && args.len() == 2
            && let ResolvedExpr::BinOp(BinOp::Lte, z, e) = &args[0].node
            && term::int_value(z) == Some(0.into())
            && let ResolvedExpr::BinOp(BinOp::Lt, e2, n) = &args[1].node
            && term::canon_eq(e, e2)
            && let Some(n) = term::int_value(n)
            && let Some(p) = self.range(e, &n, 0)
        {
            return Some(p);
        }
        // A conjunction, one conjunct at a time.
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
            && b == "Bool.and"
            && args.len() == 2
        {
            return self.discharge_conjuncts(&t).ok();
        }
        // A comparison the decided comparisons in scope settle linearly.
        if let Some(proof) = self.linear_proof(&t, true) {
            return Some(proof);
        }
        // Inside an induction on a list's length, a predicate that does not
        // recurse and is no `match`, opened one level and its lines proved
        // as facts: they are what the hypotheses at the shorter lists state.
        if self.length_ih.is_some()
            && let Some(p) = self.opened_fact(&t)
        {
            return Some(p);
        }
        if let Some(p) = self.discharge_by_picking(&t) {
            return Some(p);
        }
        // A comparison of lengths the comparisons of lengths in scope
        // settle once they are in normal form.
        if let Some(p) = self.discharge_by_lengths(&t) {
            return Some(p);
        }
        // A cited ordinary law may establish the Bool premise itself.
        // Keep this to one backchaining level; its premises are checked
        // by the existing discharge paths, never assumed or rewritten in
        // a loop. The arithmetic premise search shares the same guard. A
        // premise found this way can send a proof that closes without it
        // down a longer way, so only the second search asks.
        if self.open_nested && !self.proving_cited_when {
            self.proving_cited_when = true;
            let proof = self.cited_bool_premise(&t);
            self.proving_cited_when = false;
            if proof.is_some() {
                return proof;
            }
        }
        // Last, a comparison evaluated, within a short budget:
        // `List.len(List.prepend(x, l)) > 0` is `List.len(l) + 1 > 0`,
        // which linear arithmetic settles.
        self.discharge_by_evaluation(&t)
    }

    fn cited_bool_premise(&mut self, t: &Term) -> Option<Proof> {
        for law in self.cited_all.clone() {
            if term::bool_value(&law.rhs) != Some(true) {
                continue;
            }
            let mut found = Vec::new();
            if !matches(&law.lhs, t, &law.givens, &mut found) {
                continue;
            }
            let Some(subst) = ordered(&law.givens, found) else {
                continue;
            };
            let premise = match &law.premise {
                None => None,
                Some(when) => {
                    let Ok(when) = term::subst(when, &subst) else {
                        continue;
                    };
                    let Some(proof) = self.discharge_when(&law, &when) else {
                        continue;
                    };
                    Some(Box::new(proof))
                }
            };
            self.use_law(law.clone());
            return Some(Proof::Law {
                law: law.key,
                subst,
                premise,
            });
        }
        None
    }

    /// `t = true` for a call `t` of a predicate that does not recurse and
    /// whose body is no `match`: its body at the call's arguments, proved
    /// as a fact ([`Self::discharge`]).
    fn opened_fact(&mut self, t: &Term) -> Option<Proof> {
        let ResolvedExpr::Call(ResolvedCallee::Fn(id), args) = &t.node else {
            return None;
        };
        if self.inputs.recursive_fns.contains(id) {
            return None;
        }
        let def = self.def(*id)?;
        if matches!(def.body.node, ResolvedExpr::Match { .. }) {
            return None;
        }
        let args: Vec<Term> = args.iter().map(canon).collect();
        let body = canon(&term::subst(&def.body, &def.outer(&args).ok()?).ok()?);
        let lines = self.discharge(&body)?;
        self.mark_used(*id);
        Some(Proof::Trans {
            terms: vec![t.clone(), body, term::boolean(true)],
            steps: vec![
                Proof::Unfold {
                    fn_id: *id,
                    arm: 0,
                    args,
                    binders: Vec::new(),
                    premise: None,
                },
                lines,
            ],
        })
    }

    /// Prove what the cited law `law` assumes at an instance, `when`: its
    /// premise there. A law with no given of a refined type has only its
    /// own `when`, proved as [`Self::discharge`] proves any fact. Otherwise
    /// each line about such a given is proved on its own, then the law's
    /// own `when`, and the conjunction is put back together one level at a
    /// time ([`both`]), so the proof of the law's own `when` is where the
    /// Lean export, whose theorem takes only that, reads it from.
    pub(crate) fn discharge_when(&mut self, law: &LawRef, when: &Term) -> Option<Proof> {
        if law.refined.is_empty() {
            return self.discharge(when);
        }
        self.discharge_lines(&canon(when), law.refined.len(), law.when().is_some())
    }

    /// [`Self::discharge_when`] for a premise that starts with `lines`
    /// lines about givens of refined types.
    fn discharge_lines(&mut self, t: &Term, lines: usize, then_when: bool) -> Option<Proof> {
        if lines == 0 {
            return self.discharge(t);
        }
        if lines == 1 && !then_when {
            return self.discharge_refined(t);
        }
        let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node else {
            return None;
        };
        if b != "Bool.and" || args.len() != 2 {
            return None;
        }
        let (a, b) = (canon(&args[0]), canon(&args[1]));
        let pa = self.discharge_refined(&a)?;
        let pb = self.discharge_lines(&b, lines - 1, then_when)?;
        Some(both(t, &b, pa, pb))
    }

    /// Prove `t = true` where `t` states what a refined type holds of a
    /// value: as any fact, or by evaluating it (the check of a smart
    /// constructor may be any Bool term, `allInRange(xs)`).
    fn discharge_refined(&mut self, t: &Term) -> Option<Proof> {
        match self.discharge(t) {
            Some(p) => Some(p),
            None => self.evaluates_true(t),
        }
    }

    /// `t = true` for an Int comparison `t` that evaluation, within
    /// [`DISCHARGE_FUEL`] steps of the fuel left, brings to `true`.
    fn discharge_by_evaluation(&mut self, t: &Term) -> Option<Proof> {
        if !matches!(
            t.node,
            ResolvedExpr::BinOp(
                BinOp::Lt | BinOp::Lte | BinOp::Gt | BinOp::Gte | BinOp::Eq | BinOp::Neq,
                ..
            )
        ) {
            return None;
        }
        self.evaluates_true(t)
    }

    /// `t = true` for a Bool term `t` that evaluation, within
    /// [`DISCHARGE_FUEL`] steps of the fuel left, brings to `true`.
    fn evaluates_true(&mut self, t: &Term) -> Option<Proof> {
        // Not again inside that evaluation: one premise's evaluation does
        // not spend its budget on the premises of the laws it meets.
        if self.discharging {
            return None;
        }
        let fuel = self.fuel;
        let cap = fuel.min(DISCHARGE_FUEL);
        self.fuel = cap;
        let wide = self.wide_linear;
        self.discharging = true;
        self.wide_linear = true;
        let ev = self.whnf(t);
        self.discharging = false;
        self.wide_linear = wide;
        self.fuel = fuel - (cap - self.fuel);
        let ev = ev.ok()?;
        if term::bool_value(ev.chain.cur()) != Some(true) || ev.chain.is_empty() {
            return None;
        }
        Some(ev.chain.finish().1)
    }

    /// Prove `t = true` for a conjunction (`Bool.and`, nested) one conjunct
    /// at a time, each as [`Self::discharge`] proves a single fact, then
    /// put the conjunction back together: `Bool.and(a, b)` is
    /// `Bool.and(true, b)` by `a = true`, which is `b`, which is `true`.
    /// The first conjunct no proof is found for comes back.
    pub(crate) fn discharge_conjuncts(&mut self, t: &Term) -> Result<Proof, Box<Term>> {
        let t = canon(t);
        let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node else {
            return self.discharge(&t).ok_or(Box::new(t));
        };
        if b != "Bool.and" || args.len() != 2 {
            return self.discharge(&t).ok_or(Box::new(t));
        }
        let (a, b) = (canon(&args[0]), canon(&args[1]));
        let pa = match self.discharge(&a) {
            Some(p) => p,
            None => return Err(Box::new(self.first_open_conjunct(&a))),
        };
        let pb = match self.discharge(&b) {
            Some(p) => p,
            None => return Err(Box::new(self.first_open_conjunct(&b))),
        };
        Ok(both(&t, &b, pa, pb))
    }

    /// Every conjunct of `t`, innermost, that [`Self::discharge`] does not
    /// prove.
    pub(crate) fn open_conjuncts(&mut self, t: &Term) -> Vec<Term> {
        let t = canon(t);
        if self.discharge(&t).is_some() {
            return Vec::new();
        }
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node
            && b == "Bool.and"
            && args.len() == 2
        {
            let mut out = self.open_conjuncts(&args[0]);
            out.extend(self.open_conjuncts(&args[1]));
            if !out.is_empty() {
                return out;
            }
        }
        vec![t]
    }

    /// The innermost conjunct of `t` that [`Self::discharge`] does not prove.
    pub(crate) fn first_open_conjunct(&mut self, t: &Term) -> Term {
        match self.discharge_conjuncts(t) {
            Ok(_) => canon(t),
            Err(open) => *open,
        }
    }

    fn range(&mut self, e: &Term, n: &num_bigint::BigInt, depth: usize) -> Option<Proof> {
        let want = term::bool_and(
            term::binop(BinOp::Lte, term::int(&0.into()), e.clone()),
            term::binop(BinOp::Lt, e.clone(), term::int(n)),
        );
        if let Some((name, v)) = self.hyp_for(&want)
            && term::bool_value(&v) == Some(true)
        {
            return Some(Proof::Hyp(name));
        }
        if depth > 16 {
            return None;
        }
        // `a % n` for a literal `n > 0`: the remainder's own range.
        if let ResolvedExpr::Call(ResolvedCallee::Intrinsic(BuiltinIntrinsic::IntModEuclid), args) =
            &e.node
            && args.len() == 2
            && term::int_value(&args[1]).as_ref() == Some(n)
            && *n > 0.into()
        {
            return Some(Proof::Rule {
                rule: WallRule::ModRange,
                subst: vec![("a".into(), args[0].clone()), ("k".into(), args[1].clone())],
                premises: vec![Proof::Compute {
                    lhs: canon(&term::binop(
                        BinOp::Gt,
                        args[1].clone(),
                        term::int(&0.into()),
                    )),
                    rhs: term::boolean(true),
                }],
            });
        }
        let ResolvedExpr::Call(ResolvedCallee::Intrinsic(BuiltinIntrinsic::IntDivEuclid), args) =
            &e.node
        else {
            return None;
        };
        let k = term::int_value(&args[1])?;
        if k <= 0.into() {
            return None;
        }
        let m = n * &k;
        let inner = self.range(&args[0], &m, depth + 1)?;
        let subst = vec![
            ("a".to_string(), args[0].clone()),
            ("k".to_string(), args[1].clone()),
            ("m".to_string(), term::int(&m)),
            ("n".to_string(), term::int(n)),
        ];
        let (premises, _) = WallRule::DivRange.instantiate(&subst)?;
        Some(Proof::Rule {
            rule: WallRule::DivRange,
            subst,
            premises: vec![
                inner,
                Proof::Compute {
                    lhs: premises[1].lhs.clone(),
                    rhs: term::boolean(true),
                },
            ],
        })
    }

    /// Whether a builtin fact may be instantiated at `subst`: where its
    /// givens hold the type variable whose `==` must be equality
    /// ([`crate::ir::proof_steps::facts::KEY_TYPE_VAR`]), the terms there
    /// state that type and it is one whose `==` is equality. The kernel
    /// refuses the fact at any other type (a list of Float), so the steps
    /// do not write it there.
    pub(crate) fn equality_types_fit(&self, law: &LawRef, subst: &[(String, Term)]) -> bool {
        use crate::ast::Type;
        fn bound(expected: &Type, actual: &Type, out: &mut Vec<Type>) {
            match (expected, actual) {
                (Type::Var(n), _) if n == crate::ir::proof_steps::facts::KEY_TYPE_VAR => {
                    out.push(actual.clone())
                }
                (Type::List(e), Type::List(a))
                | (Type::Option(e), Type::Option(a))
                | (Type::Vector(e), Type::Vector(a)) => bound(e, a, out),
                (Type::Map(ek, ev), Type::Map(ak, av)) => {
                    bound(ek, ak, out);
                    bound(ev, av, out);
                }
                _ => {}
            }
        }
        fn mentions(t: &Type) -> bool {
            match t {
                Type::Var(n) => n == crate::ir::proof_steps::facts::KEY_TYPE_VAR,
                Type::List(e) | Type::Option(e) | Type::Vector(e) => mentions(e),
                Type::Map(k, v) => mentions(k) || mentions(v),
                _ => false,
            }
        }
        let mut stated = Vec::new();
        let mut needed = false;
        for (g, ty) in &law.types {
            if !mentions(ty) {
                continue;
            }
            needed = true;
            if let Some(actual) = subst.iter().find(|(n, _)| n == g).and_then(|(_, v)| v.ty()) {
                bound(ty, actual, &mut stated);
            }
        }
        !needed
            || (!stated.is_empty()
                && stated
                    .iter()
                    .all(|t| self.inputs.symbol_table.beq_is_equality(t)))
    }

    pub(crate) fn try_equation(&mut self, eq: &Equation, t: &Term) -> Option<(Proof, Term)> {
        match eq {
            Equation::Law(law) => {
                let mut found = Vec::new();
                // The law as written, or with its list literals written as
                // cells, the way evaluation has written them in `t`.
                let celled = !matches(&law.lhs, t, &law.givens, &mut found);
                if celled {
                    found.clear();
                    let (_, cells) = super::eval::as_cells(&law.lhs)?;
                    if !matches(&cells, t, &law.givens, &mut found) {
                        return None;
                    }
                }
                let subst = ordered(&law.givens, found)?;
                if law.fact.is_some() && !self.equality_types_fit(law, &subst) {
                    return None;
                }
                let bridge = match celled {
                    false => None,
                    true => {
                        let instance = canon(&term::subst(&law.lhs, &subst).ok()?);
                        let (bridge, cells) = super::eval::as_cells(&instance)?;
                        if cells != *term::canon_ref(t) {
                            return None;
                        }
                        Some((instance, bridge))
                    }
                };
                let premise = match &law.premise {
                    Some(when) => {
                        let when = term::subst(when, &subst).ok()?;
                        match self.discharge_when(law, &when) {
                            Some(p) => Some(Box::new(p)),
                            None => {
                                let open = self.open_conjuncts(&when);
                                self.note_open_premise(law, &subst, &open);
                                if law.fact.is_none()
                                    && let [line] = open.as_slice()
                                {
                                    self.note_open_when(line);
                                }
                                return None;
                            }
                        }
                    }
                    None => None,
                };
                let rhs = term::subst(&law.rhs, &subst).ok()?;
                let proof = Proof::Law {
                    law: law.key.clone(),
                    subst,
                    premise,
                };
                let proof = match bridge {
                    None => proof,
                    Some((instance, bridge)) => Proof::Trans {
                        terms: vec![canon(t), instance, canon(&rhs)],
                        steps: vec![Proof::Symm(Box::new(bridge)), proof],
                    },
                };
                Some((proof, rhs))
            }
            Equation::Unfold(id) => {
                let ResolvedExpr::Call(ResolvedCallee::Fn(f), args) = &t.node else {
                    return None;
                };
                if f != id {
                    return None;
                }
                let def = self.def(*id)?;
                let outer = def.outer(args).ok()?;
                let body = term::subst(&def.body, &outer).ok()?;
                self.mark_used(*id);
                Some((
                    Proof::Unfold {
                        fn_id: *id,
                        arm: 0,
                        args: args.to_vec(),
                        binders: Vec::new(),
                        premise: None,
                    },
                    body,
                ))
            }
            Equation::Closed(eq) => matches(&eq.0, t, &[], &mut Vec::new()).then(|| {
                (
                    Proof::Compute {
                        lhs: canon(t),
                        rhs: eq.1.clone(),
                    },
                    eq.1.clone(),
                )
            }),
            Equation::Wall(rule) => {
                let (premises, concl) = rule.schema();
                let vars: Vec<String> = rule.binders().iter().map(|s| s.to_string()).collect();
                let mut found = Vec::new();
                if !matches(&concl.lhs, t, &vars, &mut found) {
                    return None;
                }
                let subst = ordered(&vars, found)?;
                let mut proofs = Vec::new();
                for p in premises {
                    let p = Eqn::new(
                        term::subst(&p.lhs, &subst).ok()?,
                        term::subst(&p.rhs, &subst).ok()?,
                    );
                    if term::bool_value(&p.rhs) != Some(true) {
                        return None;
                    }
                    proofs.push(self.discharge(&p.lhs)?);
                }
                Some((
                    Proof::Rule {
                        rule: *rule,
                        subst: subst.clone(),
                        premises: proofs,
                    },
                    term::subst(&concl.rhs, &subst).ok()?,
                ))
            }
        }
    }

    /// The leftmost-innermost closed arithmetic subterm, computed.
    fn compute_somewhere(t: &Term, path: &mut Vec<usize>) -> Option<(Vec<usize>, Term)> {
        for (i, c) in term::children(t).into_iter().enumerate() {
            path.push(i);
            if let Some(found) = Self::compute_somewhere(c, path) {
                return Some(found);
            }
            path.pop();
        }
        if !term::is_literal(t)
            && matches!(
                t.node,
                ResolvedExpr::BinOp(..) | ResolvedExpr::Call(ResolvedCallee::Intrinsic(_), _)
            )
            && let Some(v) = term::eval_closed(t)
        {
            return Some((path.clone(), v));
        }
        None
    }

    /// Record the law a rewrite step `p` cites (a cited law or a builtin
    /// fact) among the laws the script carries.
    fn note_law_used(&mut self, p: &Proof) {
        let key = match p {
            Proof::Law { law, .. } => law,
            Proof::Trans { steps, .. } => match steps.last() {
                Some(Proof::Law { law, .. }) => law,
                _ => return,
            },
            _ => return,
        };
        if let Some(law) = self
            .rewrite_laws
            .iter()
            .chain(self.fact_rules.iter())
            .chain(self.auto_laws.iter())
            .find(|f| &f.key == key)
            .cloned()
        {
            self.use_law(law);
        }
    }

    /// Which class `eq` rewrites in: 0 for a cited equation, 1 for a
    /// builtin fact the law does not cite, which rewrites only where no
    /// cited equation does, 2 for an earlier law of the automatic pass,
    /// which rewrites only where neither does.
    fn rewrite_class(&self, eq: &Equation) -> u8 {
        let Equation::Law(l) = eq else {
            return 0;
        };
        if self.rewrite_laws.iter().any(|c| c.key == l.key) {
            0
        } else if self.fact_rules.iter().any(|f| f.key == l.key) {
            1
        } else if self.auto_laws.iter().any(|a| a.key == l.key) {
            2
        } else {
            0
        }
    }

    /// The outermost-leftmost position some equation rewrites. Where
    /// several rewrite the same position, a cited equation goes before a
    /// builtin fact the law does not cite, that before an earlier law of
    /// the automatic pass, and within a class the smallest result wins
    /// ([`pick_rewrite`]), so the outcome never depends on the order the
    /// laws are cited in.
    pub(crate) fn rewrite_somewhere(
        &mut self,
        eqs: &[Equation],
        t: &Term,
        path: &mut Vec<usize>,
    ) -> Result<Option<(Vec<usize>, Proof, Term)>, String> {
        let mut found: Vec<(u8, Proof, Term)> = Vec::new();
        let mut automatic = 0;
        for eq in eqs {
            let rank = self.rewrite_class(eq);
            if rank == 2
                && (found.iter().any(|(r, _, _)| *r < 2)
                    || automatic == super::eval::MAX_AUTO_CANDIDATES)
            {
                continue;
            }
            if let Some((p, to)) = self.try_equation(eq, t) {
                // A result that holds its own redex would be rewritten again
                // forever; that equation does not apply here.
                if !holds_term(&to, &canon(t)) {
                    if rank == 2 {
                        automatic += 1;
                    }
                    found.push((rank, p, to));
                }
            }
        }
        for rank in [0, 1, 2] {
            let class: Vec<&(u8, Proof, Term)> =
                found.iter().filter(|(r, _, _)| *r == rank).collect();
            if let Some(k) = pick_rewrite(class.iter().map(|(_, _, to)| to)) {
                let (_, p, to) = class[k].clone();
                self.note_law_used(&p);
                return Ok(Some((path.clone(), p, to)));
            }
        }
        for (i, c) in term::children(t).into_iter().enumerate() {
            path.push(i);
            if let Some(found) = self.rewrite_somewhere(eqs, c, path)? {
                return Ok(Some(found));
            }
            path.pop();
        }
        Ok(None)
    }

    /// Apply `eq` once at the outer term or within two child edges,
    /// even when the result contains the redex again. This is used only for
    /// an explicitly cited decomposition law: the caller removes the law
    /// immediately afterwards, so the expansion cannot repeat. The kernel
    /// checks the resulting ordinary law step like every other rewrite.
    pub(crate) fn expand_shallow_once(
        &mut self,
        eq: &Equation,
        t: &Term,
        path: &mut Vec<usize>,
    ) -> Option<(Vec<usize>, Proof, Term)> {
        if let Some((proof, to)) = self.try_equation(eq, t) {
            self.note_law_used(&proof);
            return Some((path.clone(), proof, to));
        }
        if path.len() >= 2 {
            return None;
        }
        for (i, child) in term::children(t).into_iter().enumerate() {
            path.push(i);
            let found = self.expand_shallow_once(eq, child, path);
            path.pop();
            if found.is_some() {
                return found;
            }
        }
        None
    }

    /// Rewrite `t` to normal form under the given laws and wall rules.
    pub(crate) fn rewrite(&mut self, t: &Term, eqs: &[Equation]) -> Result<Chain, String> {
        let mut chain = Chain::new(t);
        let mut seen: Vec<Term> = vec![canon(t)];
        for _ in 0..400 {
            self.burn()?;
            let cur = chain.cur().clone();
            if let Some((path, v)) = Self::compute_somewhere(&cur, &mut Vec::new()) {
                let sub = term::at(&cur, &path).clone();
                chain.push_at(
                    &path,
                    Proof::Compute {
                        lhs: sub,
                        rhs: v.clone(),
                    },
                    &v,
                );
                continue;
            }
            match self.rewrite_somewhere(eqs, &cur, &mut Vec::new())? {
                Some((path, proof, to)) => {
                    let name =
                        crate::ir::proof_steps::show::rule_name(&proof, self.inputs.symbol_table);
                    chain.push_at(&path, proof, &to);
                    let next = canon(chain.cur());
                    if seen.contains(&next) {
                        return Err(format!(
                            "rewriting comes back to `{}` after {name}: the cited laws loop",
                            crate::ir::proof_steps::show::term(&next, self.inputs.symbol_table)
                        ));
                    }
                    seen.push(next);
                }
                None => return Ok(chain),
            }
        }
        Err(format!(
            "rewriting keeps growing `{}` and never reaches a normal form",
            crate::ir::proof_steps::show::term(chain.cur(), self.inputs.symbol_table)
        ))
    }
}

/// Why a law cannot be a left-to-right rewrite rule: its right side holds
/// its left side again with only the givens renamed (a commutativity law,
/// for one), so rewriting with it applies it again to its own result
/// forever. A right side that holds the left side at smaller arguments (a
/// recursion step) is kept; rewriting refuses by name if it ever comes back
/// to a term it already had.
pub(crate) fn loops(law: &LawRef) -> Option<String> {
    fn holds_instance(pat: &Term, t: &Term, vars: &[String]) -> bool {
        let mut found = Vec::new();
        let renaming = matches(pat, t, vars, &mut found)
            && found
                .iter()
                .all(|(_, v)| matches!(&v.node, ResolvedExpr::Ident(n) if vars.contains(n)));
        renaming
            || term::children(t)
                .into_iter()
                .any(|c| holds_instance(pat, c, vars))
    }
    if let ResolvedExpr::Ident(n) = &law.lhs.node
        && law.givens.contains(n)
    {
        return Some(format!(
            "law {} has a bare given on its left side, which every term matches",
            law.key
        ));
    }
    holds_instance(&law.lhs, &law.rhs, &law.givens).then(|| {
        format!(
            "law {} rewrites a term into one it applies to again, so rewriting with it never stops; it is not used as a rewrite rule",
            law.key
        )
    })
}

/// Whether `law` only reorders its givens: its right side is its left
/// side with the givens renamed among themselves (`f(a, b) => f(b, a)`).
/// Such a law loops as a rewrite rule, but taken only where its result
/// comes first in a fixed order of terms ([`Env::rewrite_with_cited`]) it
/// brings every reordering of one term to the same one.
pub(crate) fn permutes(law: &LawRef) -> bool {
    let mut found = Vec::new();
    law.when().is_none()
        && matches(&law.lhs, &law.rhs, &law.givens, &mut found)
        && found
            .iter()
            .all(|(_, v)| matches!(&v.node, ResolvedExpr::Ident(n) if law.givens.contains(n)))
        && found
            .iter()
            .any(|(n, v)| !matches!(&v.node, ResolvedExpr::Ident(m) if m == n))
}

/// The number of nodes of `t`.
fn size(t: &Term) -> usize {
    1 + term::children(t).into_iter().map(size).sum::<usize>()
}

/// Which of several rewrites of one term to take: the one whose result is
/// smallest, the first among those of one size. Any of them is a sound
/// step, so the choice only decides which normal form rewriting reaches;
/// the smallest result is the one that drops the most (`List.concat(a, [])`
/// to `a` before reassociating it). `None` when there is none.
pub(crate) fn pick_rewrite<'t>(results: impl Iterator<Item = &'t Term>) -> Option<usize> {
    results
        .enumerate()
        .min_by_key(|(i, t)| (size(t), *i))
        .map(|(i, _)| i)
}

/// Whether `part` occurs in `t`.
fn holds_term(t: &Term, part: &Term) -> bool {
    *term::canon_ref(t) == *part || term::children(t).into_iter().any(|c| holds_term(c, part))
}

fn is_int_term(t: &Term) -> bool {
    matches!(t.ty(), Some(crate::ast::Type::Int)) || term::int_value(t).is_some()
}

/// Steps proving `a = b` when the two differ only in Int parts that are the
/// same polynomial: a ring step at each such part, under congruence. `None`
/// when they differ anywhere else; no steps when they are the same term.
pub(crate) fn ring_bridge(a: &Term, b: &Term) -> Option<Vec<(Proof, Term)>> {
    let (a, b) = (canon(a), canon(b));
    if a == b {
        return Some(Vec::new());
    }
    if (is_int_term(&a) || is_int_term(&b)) && crate::ir::proof_steps::ring::same_polynomial(&a, &b)
    {
        return Some(vec![(
            Proof::Ring {
                lhs: a,
                rhs: b.clone(),
            },
            b,
        )]);
    }
    if !head_eq(&a, &b) || matches!(a.node, ResolvedExpr::Match { .. }) {
        return None;
    }
    let n = term::children(&a).len();
    if n != term::children(&b).len() || n == 0 {
        return None;
    }
    let mut steps = Vec::new();
    let mut cur = a.clone();
    for i in 0..n {
        let (x, y) = (
            term::children(&cur)[i].clone(),
            term::children(&b)[i].clone(),
        );
        let inner = ring_bridge(&x, &y)?;
        for (proof, to) in inner {
            let ctx = term::context_at(&cur, &[i]);
            let next = canon(&term::plug(&ctx, &to));
            steps.push((
                Proof::Congr {
                    ctx,
                    inner: Box::new(proof),
                },
                next.clone(),
            ));
            cur = next;
        }
    }
    (cur == b).then_some(steps)
}

impl Env<'_> {
    /// Steps proving `a = b` when the two differ only in Int parts that
    /// are one polynomial or that linear arithmetic shows equal (`d % 256`
    /// and `d` for `0 <= d < 256`), by `int.eq.of_beq`, under congruence.
    /// `None` when they differ anywhere else.
    pub(crate) fn linear_bridge(&mut self, a: &Term, b: &Term) -> Option<Vec<(Proof, Term)>> {
        let (a, b) = (canon(a), canon(b));
        if let Some(steps) = ring_bridge(&a, &b) {
            return Some(steps);
        }
        if is_int_term(&a) && is_int_term(&b) {
            let eq = canon(&term::binop(crate::ast::BinOp::Eq, a.clone(), b.clone()));
            let (premise, value) = self.decide_linearly(&eq)?;
            if term::bool_value(&value) != Some(true) {
                return None;
            }
            let proof = Proof::Rule {
                rule: WallRule::EqOfBeq,
                subst: vec![("a".into(), a), ("b".into(), b.clone())],
                premises: vec![premise],
            };
            return Some(vec![(proof, b)]);
        }
        if !head_eq(&a, &b) || matches!(a.node, ResolvedExpr::Match { .. }) {
            return None;
        }
        let n = term::children(&a).len();
        if n != term::children(&b).len() || n == 0 {
            return None;
        }
        let mut steps = Vec::new();
        let mut cur = a.clone();
        for i in 0..n {
            let (x, y) = (
                term::children(&cur)[i].clone(),
                term::children(&b)[i].clone(),
            );
            for (proof, to) in self.linear_bridge(&x, &y)? {
                let ctx = term::context_at(&cur, &[i]);
                let next = canon(&term::plug(&ctx, &to));
                steps.push((
                    Proof::Congr {
                        ctx,
                        inner: Box::new(proof),
                    },
                    next.clone(),
                ));
                cur = next;
            }
        }
        (cur == b).then_some(steps)
    }

    /// Join the two residual terms by single cited law instances beneath
    /// matching non-binding heads. Recursion follows the finite term tree;
    /// no result is fed back into a rewrite search.
    pub(crate) fn cited_bridge(&mut self, a: &Term, b: &Term) -> Option<Vec<(Proof, Term)>> {
        let (a, b) = (canon(a), canon(b));
        if a == b {
            return Some(Vec::new());
        }
        if let Some(proof) = self.direct_equal(&a, &b) {
            return Some(vec![(proof, b)]);
        }
        if !head_eq(&a, &b) || matches!(a.node, ResolvedExpr::Match { .. }) {
            return None;
        }
        let n = term::children(&a).len();
        if n == 0 || n != term::children(&b).len() {
            return None;
        }
        let mut steps = Vec::new();
        let mut cur = a;
        for i in 0..n {
            let (x, y) = (
                term::children(&cur)[i].clone(),
                term::children(&b)[i].clone(),
            );
            for (proof, to) in self.cited_bridge(&x, &y)? {
                let ctx = term::context_at(&cur, &[i]);
                let next = canon(&term::plug(&ctx, &to));
                steps.push((
                    Proof::Congr {
                        ctx,
                        inner: Box::new(proof),
                    },
                    next.clone(),
                ));
                cur = next;
            }
        }
        (cur == b).then_some(steps)
    }

    /// `x = y` by one instance of a cited law, either way round: one side
    /// of the law, or both sides together, fixes every given, and the
    /// other side of the instance is the other side of the
    /// equation up to Int parts that are the same polynomial. Its `when`
    /// is discharged as any premise is. Commutativity applies this way
    /// too, since nothing is rewritten again.
    pub(crate) fn direct_equal(&mut self, x: &Term, y: &Term) -> Option<Proof> {
        let (x, y) = (canon(x), canon(y));
        for law in self.cited_all.clone() {
            for flip in [false, true] {
                let (pl, pr) = if flip {
                    (&law.rhs, &law.lhs)
                } else {
                    (&law.lhs, &law.rhs)
                };
                // Match both sides together first: f(word, one) = f(word,
                // two) cannot determine both lists from either side alone.
                // This is one checked law application, never a rewrite loop.
                let mut candidates = Vec::new();
                let mut both = Vec::new();
                if matches(pl, &x, &law.givens, &mut both)
                    && matches(pr, &y, &law.givens, &mut both)
                    && let Some(subst) = ordered(&law.givens, both)
                {
                    candidates.push(subst);
                }
                // Either side may also fix all givens; the other is bridged.
                for (anchor, target) in [(pl, &x), (pr, &y)] {
                    let mut found = Vec::new();
                    if !matches(anchor, target, &law.givens, &mut found) {
                        continue;
                    }
                    let Some(subst) = ordered(&law.givens, found) else {
                        continue;
                    };
                    if !candidates.contains(&subst) {
                        candidates.push(subst);
                    }
                }
                for subst in candidates {
                    let (Ok(il), Ok(ir)) = (term::subst(pl, &subst), term::subst(pr, &subst))
                    else {
                        continue;
                    };
                    let (il, ir) = (canon(&il), canon(&ir));
                    let (Some(before), Some(after)) = (ring_bridge(&x, &il), ring_bridge(&ir, &y))
                    else {
                        continue;
                    };
                    let premise = match &law.premise {
                        None => None,
                        Some(when) => {
                            let when = term::subst(when, &subst).ok()?;
                            match self.discharge_when(&law, &when) {
                                Some(p) => Some(Box::new(p)),
                                None => {
                                    let open = self.open_conjuncts(&when);
                                    self.note_open_premise(&law, &subst, &open);
                                    if law.fact.is_none()
                                        && let [line] = open.as_slice()
                                    {
                                        self.note_open_when(line);
                                    }
                                    continue;
                                }
                            }
                        }
                    };
                    let mut step = Proof::Law {
                        law: law.key.clone(),
                        subst,
                        premise,
                    };
                    if flip {
                        step = Proof::Symm(Box::new(step));
                    }
                    self.use_law(law.clone());
                    let mut chain = super::chain::Chain::new(&x);
                    for (p, to) in before {
                        chain.push(p, to);
                    }
                    chain.push(step, ir.clone());
                    for (p, to) in after {
                        chain.push(p, to);
                    }
                    return Some(chain.finish().1);
                }
            }
        }
        None
    }
}
