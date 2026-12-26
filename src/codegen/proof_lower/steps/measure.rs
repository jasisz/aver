//! Induction on the measure of a function that has a closed `shrinks` law:
//! the claim of a law, or of several laws at once, may be cited at every
//! smaller measure. The kernel states those hypotheses and checks them
//! again; this search only offers a measure and the proofs.
use super::*;
use crate::ir::FnId;
use crate::ir::hir::{ResolvedCallee, ResolvedExpr};
use crate::ir::proof_steps::{MeasureClaim, sexpr};

/// The evaluation steps of one claim: every constructor of what it recurses
/// through is a case of one proof here.
const MEASURE_FUEL: usize = 4 * env::FUEL;

/// Most measures one claim is tried with.
const MAX_MEASURES: usize = 4;

/// One law of the induction: its place, its claim, and its measure.
struct Goal {
    law: usize,
    claim: LawRef,
    call: Term,
    entries: Vec<Term>,
}

/// Every call in `t` to a function `contracts` has a contract of, with the
/// entries of that contract at the call's arguments, outermost first.
fn measures(inputs: &ProofLowerInputs, ir: &ProofIR, t: &Term, out: &mut Vec<(Term, Vec<Term>)>) {
    if let ResolvedExpr::Call(ResolvedCallee::Fn(f), args) = &t.node
        && let Some(h) = ir
            .law_theorems
            .iter()
            .find(|l| l.fn_id == *f && l.steps.is_some() && l.termination.is_some())
            .and_then(|l| l.termination.as_ref())
        && let Some(d) = raw_def(inputs, *f)
        && d.params.len() == args.len()
    {
        let at: Vec<_> = d.params.iter().cloned().zip(args.iter().cloned()).collect();
        let entries: Option<Vec<Term>> = h
            .entries
            .iter()
            .map(|e| term::subst(e, &at).ok().map(|e| canon(&e)))
            .collect();
        if let Some(entries) = entries
            && !out.iter().any(|(_, known)| *known == entries)
        {
            out.push((canon(t), entries));
        }
    }
    // A name a `match` binds means nothing outside its arm, so a call under
    // one gives no measure of the claim.
    if let ResolvedExpr::Match { subject, .. } = &t.node {
        measures(inputs, ir, subject, out);
        return;
    }
    for c in term::children(t) {
        measures(inputs, ir, c, out);
    }
}

/// Prove law `i` alone, by induction on the measure of a call in its claim.
pub(super) fn attempt(
    inputs: &ProofLowerInputs,
    ir: &ProofIR,
    i: usize,
) -> Option<Result<Script, String>> {
    let t = &ir.law_theorems[i];
    if t.termination.is_some() || t.by_plan.is_some() || !t.reasons.is_empty() {
        return None;
    }
    let claim = law_ref(inputs, ir, t).ok()?;
    if !claim.refined.is_empty() {
        return None;
    }
    let mut found = Vec::new();
    measures(inputs, ir, &claim.lhs, &mut found);
    measures(inputs, ir, &claim.rhs, &mut found);
    if found.is_empty() {
        return None;
    }
    let mut first = None;
    for (call, entries) in found.into_iter().take(MAX_MEASURES) {
        let goal = Goal {
            law: i,
            claim: claim.clone(),
            call,
            entries,
        };
        match produce_all(inputs, ir, &[goal]) {
            Ok(mut scripts) => return scripts.pop().map(Ok),
            Err(why) => {
                first.get_or_insert(why);
            }
        }
    }
    first.map(Err)
}

/// For every law, the laws its `using` line names, by place.
pub(super) fn citations(inputs: &ProofLowerInputs, ir: &ProofIR) -> Vec<Vec<usize>> {
    ir.law_theorems
        .iter()
        .map(|c| {
            let mut out: Vec<usize> = Vec::new();
            for name in c.using.iter().flatten() {
                for (j, d) in ir.law_theorems.iter().enumerate() {
                    if names_law(inputs, c, d, name) && !out.contains(&j) {
                        out.push(j);
                    }
                }
            }
            out
        })
        .collect()
}

/// For every law, the laws that cite it and that it cites, directly or
/// through others, itself included, in the order of the theorems. Most laws
/// are alone. `cites` is [`citations`]; the groups are its strongly
/// connected components, found in one walk over all of them.
pub(super) fn citing_each_other(cites: &[Vec<usize>]) -> Vec<Vec<usize>> {
    let laws = cites.len();
    let mut groups: Vec<Vec<usize>> = (0..laws).map(|i| vec![i]).collect();
    let mut number: Vec<Option<usize>> = vec![None; laws];
    let mut low = vec![0; laws];
    let mut open = vec![false; laws];
    let mut stack: Vec<usize> = Vec::new();
    let mut met = 0;
    for root in 0..laws {
        if number[root].is_some() {
            continue;
        }
        // Each entry is a law and how many of its citations were followed.
        let mut walk = vec![(root, 0)];
        while let Some(&mut (law, ref mut followed)) = walk.last_mut() {
            if *followed == 0 && number[law].is_none() {
                number[law] = Some(met);
                low[law] = met;
                met += 1;
                open[law] = true;
                stack.push(law);
            }
            if let Some(&next) = cites[law].get(*followed) {
                *followed += 1;
                match number[next] {
                    None => walk.push((next, 0)),
                    Some(n) if open[next] => low[law] = low[law].min(n),
                    Some(_) => {}
                }
                continue;
            }
            walk.pop();
            if let Some(&(citing, _)) = walk.last() {
                low[citing] = low[citing].min(low[law]);
            }
            if number[law] == Some(low[law]) {
                let from = stack.iter().rposition(|&l| l == law).unwrap_or(0);
                let mut group = stack.split_off(from);
                group.sort_unstable();
                for &member in &group {
                    open[member] = false;
                }
                for &member in &group {
                    groups[member] = group.clone();
                }
            }
        }
    }
    groups
}

#[cfg(test)]
mod citing_tests {
    use super::citing_each_other;

    #[test]
    fn only_laws_on_a_circle_are_together() {
        // 0 and 2 cite each other, 1 cites them, 3 cites itself, 4, 5 and 6
        // go round and 4 also cites 0.
        let cites = vec![
            vec![2],
            vec![0, 2],
            vec![0],
            vec![3],
            vec![5, 0],
            vec![6],
            vec![4],
        ];
        let groups = citing_each_other(&cites);
        assert_eq!(groups[0], vec![0, 2]);
        assert_eq!(groups[1], vec![1]);
        assert_eq!(groups[2], vec![0, 2]);
        assert_eq!(groups[3], vec![3]);
        assert_eq!(groups[4], vec![4, 5, 6]);
        assert_eq!(groups[6], vec![4, 5, 6]);
    }

    /// The groups are those that following every citation by hand finds.
    #[test]
    fn the_groups_are_what_reaching_each_other_says() {
        let mut seed: u32 = 7;
        let mut next = |below: u32| {
            seed = seed.wrapping_mul(1_103_515_245).wrapping_add(12_345);
            (seed >> 16) % below
        };
        for _ in 0..300 {
            let laws = 1 + next(9) as usize;
            let cites: Vec<Vec<usize>> = (0..laws)
                .map(|_| (0..next(4)).map(|_| next(laws as u32) as usize).collect())
                .collect();
            let reached = |from: usize| {
                let mut seen = vec![false; laws];
                let mut pending = vec![from];
                while let Some(j) = pending.pop() {
                    for &k in &cites[j] {
                        if !std::mem::replace(&mut seen[k], true) {
                            pending.push(k);
                        }
                    }
                }
                seen
            };
            let groups = citing_each_other(&cites);
            for (i, group) in groups.iter().enumerate() {
                let by_hand: Vec<usize> = (0..laws)
                    .filter(|&j| j == i || (reached(i)[j] && reached(j)[i]))
                    .collect();
                assert_eq!(*group, by_hand, "law {i} of {cites:?}");
            }
        }
    }
}

/// Prove laws that cite each other, each by the measure of a call in its
/// claim: of its own function where the claim has one.
pub(super) fn attempt_together(
    inputs: &ProofLowerInputs,
    ir: &ProofIR,
    laws: &[usize],
) -> Result<Vec<Script>, String> {
    let mut choices = Vec::new();
    for &i in laws {
        let t = &ir.law_theorems[i];
        let claim = law_ref(inputs, ir, t)?;
        if t.by_plan.is_some() || !t.reasons.is_empty() || !claim.refined.is_empty() {
            return Err(format!(
                "{} cites laws that cite it, so it is proved by the measure of its recursion \
                 alone: it cannot have `by` or `because` lines, or a given of a refined type",
                claim.key
            ));
        }
        let mut found = Vec::new();
        measures(inputs, ir, &claim.lhs, &mut found);
        measures(inputs, ir, &claim.rhs, &mut found);
        let own = |call: &Term| matches!(&call.node, ResolvedExpr::Call(ResolvedCallee::Fn(f), _) if *f == t.fn_id);
        found.sort_by_key(|(call, _)| !own(call));
        if found.is_empty() {
            return Err(format!(
                "{} cites laws that cite it, and its claim calls no function with a closed \
                 `shrinks` law",
                claim.key
            ));
        }
        choices.push((i, claim, found));
    }
    let width = choices[0].2[0].1.len();
    let goals = choices
        .into_iter()
        .map(|(law, claim, found)| {
            let key = claim.key.clone();
            found
                .into_iter()
                .find(|(_, entries)| entries.len() == width)
                .map(|(call, entries)| Goal {
                    law,
                    claim,
                    call,
                    entries,
                })
                .ok_or_else(|| {
                    format!("{key} has a measure of another length than the laws it cites")
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    produce_all(inputs, ir, &goals)
}

/// One script per goal, each publishing its own law from the same proofs.
fn produce_all(
    inputs: &ProofLowerInputs,
    ir: &ProofIR,
    goals: &[Goal],
) -> Result<Vec<Script>, String> {
    let symbols = inputs.symbol_table;
    let debug = std::env::var_os("AVER_STEPS_DEBUG").is_some();
    let unproved = Proof::Refl(term::boolean(true));
    let mut script = Script {
        obligation: obligation(inputs, ir, &ir.law_theorems[goals[0].law])?,
        defs: Vec::new(),
        consts: Vec::new(),
        laws: Vec::new(),
        shrinks: Vec::new(),
        decls: Default::default(),
        sigs: Vec::new(),
        plan: None,
        proof: Proof::Measure {
            claims: goals
                .iter()
                .enumerate()
                .map(|(k, g)| MeasureClaim {
                    law: LawRef {
                        key: format!("__smaller{k}"),
                        ..g.claim.clone()
                    },
                    entries: g.entries.clone(),
                    proof: unproved.clone(),
                })
                .collect(),
        },
    };
    let statements = statements(inputs, &script, goals)?;
    let mut endings = Vec::new();
    for l in &ir.law_theorems {
        if l.termination.is_some() && l.steps.is_some() {
            endings.push(law_ref(inputs, ir, l)?);
        }
    }
    let guarded = guarded(ir);
    let mut proofs = Vec::new();
    for (g, (stated, smaller)) in goals.iter().zip(statements) {
        let t = &ir.law_theorems[g.law];
        let using = match &t.using {
            // The laws proved with it are cited at smaller measures only.
            Some(names) => Some(
                cited(inputs, ir, t, names)
                    .ok_or("a cited law has no theorem")?
                    .into_iter()
                    .filter(|l| !goals.iter().any(|g| g.claim.key == l.key))
                    .collect(),
            ),
            None => None,
        };
        let started = std::time::Instant::now();
        let part = prove_claim(inputs, g, &stated, smaller, &using, &endings);
        if debug {
            eprintln!(
                "measure: {}: {} after {:.3}s",
                law_key(inputs, t),
                part.as_ref().map_or_else(|why| why.as_str(), |_| "closed"),
                started.elapsed().as_secs_f64()
            );
        }
        let part = part.map_err(|why| format!("by the measure of its recursion: {why}"))?;
        merge_into(&mut script, &part);
        proofs.push(super::compact::compact(part.proof, &guarded));
    }
    if let Proof::Measure { claims } = &mut script.proof {
        for (c, p) in claims.iter_mut().zip(proofs) {
            c.proof = p;
        }
    }
    let mut published = Vec::new();
    for g in goals {
        let mut s = script.clone();
        s.obligation = obligation(inputs, ir, &ir.law_theorems[g.law])?;
        if s.proof.size() > MAX_PROOF_NODES * goals.len() {
            return Err(format!(
                "{} steps is more than a backend should elaborate",
                s.proof.size()
            ));
        }
        termination_data(inputs, ir, &mut s)?;
        decls::declare_types(inputs, &mut s);
        crate::proof_kernel::verdict(&sexpr::script(&s, symbols)?).inspect_err(|why| {
            if debug {
                eprintln!("measure: {}: the kernel refuses: {why}", s.obligation.key);
            }
        })?;
        published.push(s);
    }
    Ok(published)
}

/// One claim of the induction, as the kernel states it: the claim under its
/// `when` and the names of its measure, with the claims it may cite.
fn prove_claim(
    inputs: &ProofLowerInputs,
    g: &Goal,
    stated: &LawRef,
    smaller: Vec<measured::SmallerLaw>,
    using: &Option<Vec<LawRef>>,
    endings: &[LawRef],
) -> Result<Part, String> {
    let typed = |ty: crate::ast::Type| -> Vec<String> {
        stated
            .types
            .iter()
            .filter(|(_, t)| *t == ty)
            .map(|(n, _)| n.clone())
            .collect()
    };
    let ob = Obligation {
        key: g.claim.key.clone(),
        ends: None,
        givens: stated.givens.clone(),
        ints: typed(crate::ast::Type::Int),
        lists: stated
            .types
            .iter()
            .filter(|(_, t)| matches!(t, crate::ast::Type::List(_)))
            .map(|(n, _)| n.clone())
            .collect(),
        finite: Vec::new(),
        types: stated.types.clone(),
        premise: stated.premise.clone(),
        refined: Vec::new(),
        lhs: stated.lhs.clone(),
        rhs: stated.rhs.clone(),
    };
    let cuts = when_cuts(&ob);
    let known: Vec<_> = cuts
        .iter()
        .map(|c| (c.name.clone(), chain::eqn_true(&c.fact)))
        .collect();
    let mut refusal = String::new();
    // The functions such a claim is about often recurse through a container,
    // which only the search that opens nested recursion reads.
    for open_nested in [true, false] {
        let mut env = fresh_env(inputs, &ob, &known, using, &[], endings);
        env.open_nested = open_nested;
        env.fuel = MEASURE_FUEL;
        // Its lines are in scope each on its own.
        if !cuts.is_empty() {
            env.hyps.retain(|(name, _)| name != "when");
        }
        let mut ending = None;
        let ResolvedExpr::Call(ResolvedCallee::Fn(f), args) = &g.call.node else {
            return Err("the measure is not read at a call".into());
        };
        if let Some(law) = endings.iter().find(|l| l.ends == Some(*f))
            && !calls_another_ending(&env, *f, endings)
        {
            let subst: Vec<_> = law
                .givens
                .iter()
                .cloned()
                .zip(args.iter().map(canon))
                .collect();
            let premise = match &law.premise {
                None => Some(None),
                Some(p) => env
                    .discharge(&term::subst(p, &subst)?)
                    .map(|p| Some(Box::new(p))),
            };
            if let Some(premise) = premise {
                let fact = canon(&term::subst(&law.lhs, &subst)?);
                let proof = Proof::Law {
                    law: law.key.clone(),
                    subst,
                    premise,
                };
                ending = Some((fact, proof, law.clone()));
            }
        }
        env.measure_ih = Some(measured::MeasureIh {
            laws: smaller.clone(),
            ends: ending
                .as_ref()
                .map(|(fact, ..)| ("ends_here".to_string(), fact.clone())),
            smaller: Vec::new(),
            busy: false,
            cut: Vec::new(),
            rounds: 0,
            opened: 0,
            read: Vec::new(),
            facts: None,
        });
        match env.prove_by_evaluation(&ob.lhs, &ob.rhs, SPLIT_DEPTH) {
            Ok(mut proof) => {
                env.measure_ih = None;
                // That the function ends is what lets its body open, so the
                // law is cited whether or not its condition was read.
                let cited_ending = ending.as_ref().map(|(.., law)| law.clone());
                if let Some((fact, from, _)) = ending
                    && (uses_hyp(&proof, "ends_here") || uses_hyp(&proof, measured::ENDS_CALLS))
                {
                    if uses_hyp(&proof, measured::ENDS_CALLS) {
                        let (bounds, calls) = measured::condition_parts(&fact);
                        let part = bounds.into_iter().fold(
                            Proof::Hyp("ends_here".into()),
                            |proof, (a, b)| Proof::Rule {
                                rule: WallRule::AndElimR,
                                subst: vec![("a".into(), a), ("b".into(), b)],
                                premises: vec![proof],
                            },
                        );
                        proof = Proof::Have {
                            name: measured::ENDS_CALLS.into(),
                            fact: calls,
                            proof: Box::new(part),
                            body: Box::new(proof),
                        };
                    }
                    proof = Proof::Have {
                        name: "ends_here".into(),
                        fact,
                        proof: Box::new(from),
                        body: Box::new(proof),
                    };
                }
                let opens: Vec<String> = cuts
                    .iter()
                    .filter(|c| env.opens_a_call(&c.fact))
                    .map(|c| c.name.clone())
                    .collect();
                let proof = under_cuts_keeping(&cuts, proof, true, &opens);
                let mut split = Vec::new();
                split_calls(&proof, &mut split);
                for id in &split {
                    env.mark_used(*id);
                }
                let (defs, own_endings) = env.carried(&proof, &split);
                let mut laws = laws_reached(&proof, &env.laws);
                laws.extend(cited_ending);
                for law in own_endings {
                    if !laws.iter().any(|l| l.key == law.key) {
                        laws.push(law);
                    }
                }
                return Ok(Part {
                    laws,
                    proof,
                    advice: Vec::new(),
                    defs,
                    consts: env.used_consts(),
                });
            }
            Err(why) => {
                if std::env::var_os("AVER_STEPS_DEBUG").is_some() {
                    eprintln!("measure: search (nested {open_nested}): {why}");
                }
                if refusal.is_empty() {
                    refusal = why;
                }
            }
        }
    }
    Err(refusal)
}

/// Whether `f` calls a function outside its own recursion that has a
/// termination law too. The kernel derives a condition from every contract
/// of a script, so with both cited it would ask the condition of `f` about
/// calls that its law says nothing of. What `f` gives its measure is then
/// proved without its law.
fn calls_another_ending(env: &Env, f: FnId, endings: &[LawRef]) -> bool {
    let Some(d) = env.raw_def(f) else {
        return false;
    };
    crate::ir::proof_steps::induct::def_callees(&d)
        .into_iter()
        .any(|g| {
            endings.iter().any(|l| l.ends == Some(g))
                && !env.reachable_defs(g).iter().any(|d| d.fn_id == f)
        })
}

/// For each claim, the statement its proof must prove and the claims that
/// proof may cite, as the kernel states them.
fn statements(
    inputs: &ProofLowerInputs,
    script: &Script,
    goals: &[Goal],
) -> Result<Vec<(LawRef, Vec<measured::SmallerLaw>)>, String> {
    let mut whole = script.clone();
    decls::declare_types(inputs, &mut whole);
    crate::ir::proof_steps::measure::statements(&whole, inputs.symbol_table)?
        .into_iter()
        .map(|(stated, smaller)| {
            let smaller = smaller
                .into_iter()
                .zip(goals)
                .map(|(law, g)| {
                    let renamed: Vec<_> = g
                        .claim
                        .givens
                        .iter()
                        .cloned()
                        .zip(law.givens.iter().map(|n| term::var(n)))
                        .collect();
                    let call = canon(&term::subst(&g.call, &renamed)?);
                    Ok(measured::SmallerLaw { law, call })
                })
                .collect::<Result<_, String>>()?;
            Ok((stated, smaller))
        })
        .collect()
}
