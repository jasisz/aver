//! A proof written with smaller terms. A chain of equalities writes every
//! term between two steps out in full, so a large claim is written again at
//! each step. Two things make that cheaper, with the same steps:
//!
//! - steps every case of a split starts with are taken once, before it;
//! - a run of steps inside one argument of a term is one step that goes to
//!   the argument and proves the chain there.
//!
//! Only existing steps are used, and the kernel checks the result like any
//! other proof.

use super::uses_hyp;
use crate::ir::FnId;
use crate::ir::proof_steps::{Proof, Term, term};

#[cfg(test)]
#[path = "compact_tests.rs"]
mod tests;

/// `p` with fewer repeated terms. A function in `guarded` opens only where
/// its `shrinks` condition stands among the hypotheses, so a step that opens
/// one stays under what the proof states before it.
pub(super) fn compact(p: Proof, guarded: &[FnId]) -> Proof {
    runs(starts(p, guarded))
}

fn opens(p: &Proof, guarded: &[FnId]) -> bool {
    let mut found = matches!(p, Proof::Unfold { fn_id, .. } if guarded.contains(fn_id));
    super::each_part(p, &mut |q| found = found || opens(q, guarded));
    found
}

/// `p` with the steps all cases of a split start with taken before it.
fn starts(mut p: Proof, guarded: &[FnId]) -> Proof {
    each_part_mut(&mut p, &mut |q| {
        let inner = std::mem::replace(q, Proof::Hyp(String::new()));
        *q = starts(inner, guarded);
    });
    match p {
        Proof::Trans { terms, steps } => {
            let (terms, steps) = flat(terms, steps);
            Proof::Trans { terms, steps }
        }
        Proof::Have {
            name,
            fact,
            proof,
            body,
        } => {
            let mut bodies = vec![*body];
            let start = common_start(
                &mut bodies,
                &|q| uses_hyp(q, &name) || opens(q, guarded),
                &[],
            );
            let body = Box::new(bodies.remove(0));
            then(
                start,
                Proof::Have {
                    name,
                    fact,
                    proof,
                    body,
                },
            )
        }
        Proof::Cases {
            on,
            hyp,
            if_true,
            if_false,
        } => {
            let mut bodies = vec![*if_true, *if_false];
            let start = common_start(
                &mut bodies,
                &|q| uses_hyp(q, &hyp) || opens(q, guarded),
                &[],
            );
            let if_false = Box::new(bodies.remove(1));
            let if_true = Box::new(bodies.remove(0));
            then(
                start,
                Proof::Cases {
                    on,
                    hyp,
                    if_true,
                    if_false,
                },
            )
        }
        Proof::Split { on, hyp, mut cases } => {
            let binders: Vec<String> = cases.iter().flat_map(|c| c.binders.clone()).collect();
            let mut bodies: Vec<Proof> = cases
                .iter_mut()
                .map(|c| std::mem::replace(&mut c.proof, Proof::Hyp(String::new())))
                .collect();
            let start = common_start(
                &mut bodies,
                // A literal split names its last hypotheses by the binders.
                &|q| {
                    uses_hyp(q, &hyp) || binders.iter().any(|b| uses_hyp(q, b)) || opens(q, guarded)
                },
                &binders,
            );
            for (case, body) in cases.iter_mut().zip(bodies) {
                case.proof = body;
            }
            then(start, Proof::Split { on, hyp, cases })
        }
        p => p,
    }
}

/// The steps every body starts with, taken off each of them, and the term
/// the bodies end at. A step that reads what the split adds stays inside.
fn common_start(
    bodies: &mut [Proof],
    reads: &dyn Fn(&Proof) -> bool,
    binders: &[String],
) -> Option<(Vec<Term>, Vec<Proof>, Term)> {
    let mentions = |t: &Term| {
        let mut free = Default::default();
        term::free_vars(t, &mut free);
        binders.iter().any(|b| free.contains(b))
    };
    let mut chains = bodies.iter().filter_map(|p| match p {
        Proof::Trans { terms, steps } => Some((terms, steps)),
        _ => None,
    });
    let (terms, steps) = chains.next()?;
    let chains: Vec<_> = chains.collect();
    // Every other body must be one whose left side is written in it.
    if bodies
        .iter()
        .any(|p| !matches!(p, Proof::Trans { .. } | Proof::Absurd { .. }))
    {
        return None;
    }
    let most = chains
        .iter()
        .map(|(_, s)| s.len())
        .chain([steps.len()])
        .min()?
        - 1;
    let k = (0..most)
        .take_while(|&i| {
            !reads(&steps[i])
                && !mentions(&terms[i + 1])
                && chains
                    .iter()
                    .all(|(t, s)| s[i] == steps[i] && t[i + 1] == terms[i + 1])
        })
        .count();
    if k == 0 {
        return None;
    }
    let start = (
        terms[..=k].to_vec(),
        steps[..k].to_vec(),
        terms.last()?.clone(),
    );
    for body in bodies {
        match body {
            Proof::Trans { terms, steps } => {
                terms.drain(..k);
                steps.drain(..k);
                if steps.len() == 1 {
                    *body = steps.remove(0);
                }
            }
            Proof::Absurd { lhs, .. } => *lhs = start.0[k].clone(),
            _ => {}
        }
    }
    Some(start)
}

fn then(start: Option<(Vec<Term>, Vec<Proof>, Term)>, last: Proof) -> Proof {
    match start {
        None => last,
        Some((mut terms, mut steps, end)) => {
            terms.push(end);
            steps.push(last);
            Proof::Trans { terms, steps }
        }
    }
}

/// `p` with every run of steps in one argument written there.
fn runs(mut p: Proof) -> Proof {
    if let Proof::Trans { terms, steps } = p {
        let (terms, steps) = flat(terms, steps);
        p = at_arguments(terms, steps);
    }
    each_part_mut(&mut p, &mut |q| {
        let inner = std::mem::replace(q, Proof::Hyp(String::new()));
        *q = runs(inner);
    });
    p
}

/// A chain that is a step of a chain, written as steps of the outer one.
fn flat(terms: Vec<Term>, steps: Vec<Proof>) -> (Vec<Term>, Vec<Proof>) {
    let mut rest = terms.into_iter();
    let mut out_terms: Vec<Term> = rest.next().into_iter().collect();
    let mut out_steps = Vec::new();
    for (step, to) in steps.into_iter().zip(rest) {
        match step {
            Proof::Trans { terms, steps } => {
                let (terms, steps) = flat(terms, steps);
                out_terms.extend(terms.into_iter().skip(1));
                out_steps.extend(steps);
            }
            step => {
                out_terms.push(to);
                out_steps.push(step);
            }
        }
    }
    (out_terms, out_steps)
}

/// The argument a step rewrites in, when it does not rewrite the whole term.
fn argument(step: &Proof) -> Option<usize> {
    fn holds_hole(t: &Term) -> bool {
        *t == term::hole() || term::children(t).into_iter().any(holds_hole)
    }
    let Proof::Congr { ctx, .. } = step else {
        return None;
    };
    term::children(ctx).into_iter().position(holds_hole)
}

fn at_arguments(terms: Vec<Term>, steps: Vec<Proof>) -> Proof {
    let places: Vec<Option<usize>> = steps.iter().map(argument).collect();
    let mut steps: Vec<Option<Proof>> = steps.into_iter().map(Some).collect();
    let mut out_terms = vec![terms[0].clone()];
    let mut out_steps = Vec::new();
    let mut i = 0;
    while i < steps.len() {
        let mut end = i + 1;
        if let Some(place) = places[i] {
            while end < steps.len() && places[end] == Some(place) {
                end += 1;
            }
            if end - i > 1 {
                let inner = Proof::Trans {
                    terms: terms[i..=end]
                        .iter()
                        .map(|t| term::children(t)[place].clone())
                        .collect(),
                    steps: steps[i..end]
                        .iter_mut()
                        .filter_map(Option::take)
                        .map(|step| inside(step, place))
                        .collect(),
                };
                out_steps.push(Proof::Congr {
                    ctx: term::with_child(&terms[i], place, term::hole()),
                    inner: Box::new(inner),
                });
                out_terms.push(terms[end].clone());
                i = end;
                continue;
            }
        }
        out_steps.extend(steps[i].take());
        out_terms.push(terms[end].clone());
        i = end;
    }
    if out_steps.len() == 1 {
        return out_steps.remove(0);
    }
    Proof::Trans {
        terms: out_terms,
        steps: out_steps,
    }
}

/// A step in argument `place`, as a step of that argument.
fn inside(step: Proof, place: usize) -> Proof {
    match step {
        Proof::Congr { ctx, inner } => {
            let ctx = term::children(&ctx)[place].clone();
            if ctx == term::hole() {
                *inner
            } else {
                Proof::Congr { ctx, inner }
            }
        }
        step => step,
    }
}

/// Calls `f` on each proof directly inside `p`.
fn each_part_mut(p: &mut Proof, f: &mut dyn FnMut(&mut Proof)) {
    match p {
        Proof::Symm(q) | Proof::Congr { inner: q, .. } | Proof::InductLength { body: q, .. } => {
            f(q)
        }
        Proof::Absurd { contradiction, .. } => f(contradiction),
        Proof::Arm { premise, .. } => f(premise),
        Proof::Unfold { premise, .. } | Proof::Law { premise, .. } => {
            if let Some(q) = premise {
                f(q);
            }
        }
        Proof::Trans { steps: all, .. }
        | Proof::Rule { premises: all, .. }
        | Proof::Enum { cases: all, .. } => all.iter_mut().for_each(f),
        Proof::Cases {
            if_true, if_false, ..
        } => {
            f(if_true);
            f(if_false);
        }
        Proof::Split { cases, .. } => cases.iter_mut().for_each(|c| f(&mut c.proof)),
        Proof::Have { proof, body, .. } => {
            f(proof);
            f(body);
        }
        Proof::Induct { cases, .. } => cases.iter_mut().for_each(|c| {
            f(&mut c.proof);
            c.carry.iter_mut().flatten().for_each(&mut *f);
        }),
        Proof::InductList { nil, cons, .. } | Proof::ListCases { nil, cons, .. } => {
            f(nil);
            f(cons);
        }
        Proof::Measure { claims } => claims.iter_mut().for_each(|c| f(&mut c.proof)),
        Proof::Joint { .. }
        | Proof::Refl(_)
        | Proof::Hyp(_)
        | Proof::Linear { .. }
        | Proof::UnfoldConst { .. }
        | Proof::Proj { .. }
        | Proof::Cell { .. }
        | Proof::Compute { .. }
        | Proof::Ring { .. }
        | Proof::Subterm { .. } => {}
    }
}
