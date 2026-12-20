//! Induction on the measure of a function that has a closed `shrinks` law:
//! the claim of a law, or of several laws at once, may be cited at every
//! smaller measure. The kernel states those hypotheses and checks them
//! again; this search only offers a measure and the proofs.
use super::*;
use crate::ir::hir::{ResolvedCallee, ResolvedExpr};
use crate::ir::proof_steps::read::{Reader, Sx};
use crate::ir::proof_steps::{MeasureClaim, sexpr};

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

/// The laws that cite law `i`, directly or through others, and that `i`
/// cites so, with `i` itself, in the order of the theorems.
pub(super) fn cite_each_other(inputs: &ProofLowerInputs, ir: &ProofIR, i: usize) -> Vec<usize> {
    let reached = |from: usize| {
        let mut seen: Vec<usize> = Vec::new();
        let mut pending = vec![from];
        while let Some(j) = pending.pop() {
            for key in cited_keys(inputs, ir, &ir.law_theorems[j]) {
                if let Some(k) = ir
                    .law_theorems
                    .iter()
                    .position(|t| is_law_key(inputs, t, &key))
                    && !seen.contains(&k)
                {
                    seen.push(k);
                    pending.push(k);
                }
            }
        }
        seen
    };
    if ir.law_theorems[i].using.is_none() {
        return vec![i];
    }
    let mut out: Vec<usize> = reached(i)
        .into_iter()
        .filter(|&j| j != i && reached(j).contains(&i))
        .collect();
    out.push(i);
    out.sort_unstable();
    out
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
        proofs.push(super::compact::compact(part.proof));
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
    for open_nested in [false, true] {
        let mut env = fresh_env(inputs, &ob, &known, using, &[], endings);
        env.open_nested = open_nested;
        env.fuel = env::FUEL;
        let mut ending = None;
        let ResolvedExpr::Call(ResolvedCallee::Fn(f), args) = &g.call.node else {
            return Err("the measure is not read at a call".into());
        };
        if let Some(law) = endings.iter().find(|l| l.ends == Some(*f)) {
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
                env.hyps.push(("ends_here".into(), chain::eqn_true(&fact)));
                ending = Some((fact, proof, law.clone()));
            }
        }
        env.measure_ih = Some(measured::MeasureIh {
            laws: smaller.clone(),
            ends: ending.as_ref().map(|_| "ends_here".to_string()),
            smaller: Vec::new(),
            busy: false,
            cut: Vec::new(),
            rounds: 0,
        });
        match env.prove_by_evaluation(&ob.lhs, &ob.rhs, SPLIT_DEPTH) {
            Ok(mut proof) => {
                env.measure_ih = None;
                let mut cited_ending = None;
                if let Some((fact, from, law)) = ending
                    && uses_hyp(&proof, "ends_here")
                {
                    proof = Proof::Have {
                        name: "ends_here".into(),
                        fact,
                        proof: Box::new(from),
                        body: Box::new(proof),
                    };
                    cited_ending = Some(law);
                }
                let proof = under_cuts(&cuts, proof, true);
                let mut split = Vec::new();
                split_calls(&proof, &mut split);
                for id in split {
                    env.mark_used(id);
                }
                let mut laws = laws_reached(&proof, &env.laws);
                laws.extend(cited_ending);
                for law in env.termination_laws_used() {
                    if !laws.iter().any(|l| l.key == law.key) {
                        laws.push(law);
                    }
                }
                return Ok(Part {
                    laws,
                    proof,
                    advice: Vec::new(),
                    defs: env.used_defs(),
                    consts: env.used_consts(),
                });
            }
            Err(why) if refusal.is_empty() => refusal = why,
            Err(_) => {}
        }
    }
    Err(refusal)
}

/// For each claim, the statement its proof must prove and the claims that
/// proof may cite, read back from the kernel's text.
fn statements(
    inputs: &ProofLowerInputs,
    script: &Script,
    goals: &[Goal],
) -> Result<Vec<(LawRef, Vec<measured::SmallerLaw>)>, String> {
    let mut whole = script.clone();
    decls::declare_types(inputs, &mut whole);
    let symbols = inputs.symbol_table;
    let texts = crate::proof_kernel::measure_hypotheses(&sexpr::script(&whole, symbols)?)?;
    // The reader knows the functions and types the claims are written with.
    for g in goals {
        whole.laws.push(g.claim.clone());
        whole.laws.extend(g.entries.iter().map(|e| LawRef {
            lhs: e.clone(),
            rhs: e.clone(),
            ..g.claim.clone()
        }));
    }
    let mut out = Vec::new();
    for (of_claim, own) in texts.iter().zip(goals) {
        let [stated, others @ ..] = of_claim.as_slice() else {
            return Err("a measure claim has no statement".into());
        };
        let stated = read_law(&whole, symbols, own, stated)?;
        let mut smaller = Vec::new();
        for (text, g) in others.iter().zip(goals) {
            let law = read_law(&whole, symbols, g, text)?;
            let renamed: Vec<_> = g
                .claim
                .givens
                .iter()
                .cloned()
                .zip(law.givens.iter().map(|n| term::var(n)))
                .collect();
            let call = canon(&term::subst(&g.call, &renamed)?);
            smaller.push(measured::SmallerLaw { law, call });
        }
        out.push((stated, smaller));
    }
    Ok(out)
}

/// `(KEY ((GIVEN TYPE)…) (PREMISE) LHS RHS)`, for a claim of `g`: its
/// givens have the types of `g`'s, and any after them is an Int.
fn read_law(
    script: &Script,
    names: &dyn sexpr::Names,
    g: &Goal,
    text: &str,
) -> Result<LawRef, String> {
    let bad = || "malformed claim of a measure induction".to_string();
    let Sx::List(xs) = crate::ir::proof_steps::read::parse(text)? else {
        return Err(bad());
    };
    let [Sx::Atom(key), Sx::List(gs), Sx::List(ps), lhs, rhs] = xs.as_slice() else {
        return Err(bad());
    };
    let reader = Reader::for_goal(script, names)?;
    let mut types = Vec::new();
    for (i, x) in gs.iter().enumerate() {
        let Sx::List(pair) = x else {
            return Err(bad());
        };
        let Some(Sx::Atom(n)) = pair.first() else {
            return Err(bad());
        };
        let ty = g
            .claim
            .types
            .get(i)
            .map_or(crate::ast::Type::Int, |(_, t)| t.clone());
        reader.declare_var(n, ty.clone());
        types.push((n.clone(), ty));
    }
    let [premise] = ps.as_slice() else {
        return Err(bad());
    };
    Ok(LawRef {
        key: key.clone(),
        ends: None,
        givens: types.iter().map(|(n, _)| n.clone()).collect(),
        premise: Some(reader.term(premise)?),
        refined: Vec::new(),
        lhs: reader.term(lhs)?,
        rhs: reader.term(rhs)?,
        types,
        fact: None,
    })
}
