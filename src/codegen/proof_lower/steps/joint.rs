//! Untrusted scheduling and search for the ordinary goals of a joint group.
use super::*;
use crate::ast::Type;
use crate::ir::FnId;
use crate::ir::proof_steps::read::{Reader, Sx};
use crate::ir::proof_steps::sexpr;
use crate::ir::proof_steps::{Def, ShrinkSpec};
use std::collections::{BTreeSet, HashMap};

fn calls(d: &Def) -> Vec<FnId> {
    let mut out = Vec::new();
    decls::callees(&d.body, &mut out);
    for (_, t) in &d.lets {
        decls::callees(t, &mut out);
    }
    out
}

fn reaches(from: FnId, target: FnId, defs: &[Def]) -> bool {
    let mut todo = vec![from];
    let mut seen = Vec::new();
    while let Some(id) = todo.pop() {
        if id == target {
            return true;
        }
        if seen.contains(&id) {
            continue;
        }
        seen.push(id);
        if let Some(d) = defs.iter().find(|d| d.fn_id == id) {
            todo.extend(calls(d));
        }
    }
    false
}

/// The laws of one loop, and their scripts or why there are none.
type JointAttempt = (Vec<usize>, Result<Vec<Script>, String>);

pub(super) fn attempt(inputs: &ProofLowerInputs, ir: &ProofIR, i: usize) -> Option<JointAttempt> {
    let t = &ir.law_theorems[i];
    t.termination.as_ref()?;
    let mut defs = Vec::new();
    let scope = inputs.symbol_table.fn_entry(t.fn_id).key.scope_str();
    for fd in inputs.pure_fns_in_scope(scope) {
        let key = match scope {
            Some(s) => crate::ir::FnKey::in_module(s.to_string(), &fd.name),
            None => crate::ir::FnKey::entry(&fd.name),
        };
        if let Some(id) = inputs.symbol_table.fn_id_of(&key)
            && let Some(d) = raw_def(inputs, id)
        {
            defs.push(d);
        }
    }
    let group: Vec<_> = defs
        .iter()
        .filter(|d| reaches(t.fn_id, d.fn_id, &defs) && reaches(d.fn_id, t.fn_id, &defs))
        .map(|d| d.fn_id)
        .collect();
    let lookup = |key: &str| {
        ir.law_theorems
            .iter()
            .position(|t| is_law_key(inputs, t, key))
    };
    let initial = cited_keys(inputs, ir, t);
    if !initial
        .iter()
        .filter_map(|k| lookup(k))
        .any(|j| group.contains(&ir.law_theorems[j].fn_id))
    {
        return None;
    }
    let mut selected: Vec<usize> = ir
        .law_theorems
        .iter()
        .enumerate()
        .filter(|(_, l)| group.contains(&l.fn_id) && l.termination.is_some())
        .map(|(j, _)| j)
        .collect();
    let mut at = 0;
    let mut external = BTreeSet::new();
    while at < selected.len() {
        for key in cited_keys(inputs, ir, &ir.law_theorems[selected[at]]) {
            if let Some(j) = lookup(&key) {
                if group.contains(&ir.law_theorems[j].fn_id) {
                    if !selected.contains(&j) {
                        selected.push(j);
                    }
                } else {
                    external.insert(key);
                }
            } else {
                external.insert(key);
            }
        }
        at += 1;
    }
    let result = produce_group(inputs, ir, i, &selected, &group, defs, &external);
    Some((selected, result))
}

fn produce_group(
    inputs: &ProofLowerInputs,
    ir: &ProofIR,
    i: usize,
    selected: &[usize],
    group: &[FnId],
    mut defs: Vec<Def>,
    external: &BTreeSet<String>,
) -> Result<Vec<Script>, String> {
    let root = &ir.law_theorems[i];
    let symbols = inputs.symbol_table;
    let results: Vec<_> = selected
        .iter()
        .filter(|&&j| ir.law_theorems[j].termination.is_none())
        .map(|&j| law_ref(inputs, ir, &ir.law_theorems[j]))
        .collect::<Result<_, _>>()?;
    let mut shrinks = Vec::new();
    for id in group {
        let members: Vec<_> = ir
            .law_theorems
            .iter()
            .filter(|l| l.fn_id == *id && l.termination.is_some())
            .collect();
        let [law] = members.as_slice() else {
            return Err(format!(
                "joint recursive function {} has no shrinks contract or more than one",
                symbols.fn_entry(*id).key.name
            ));
        };
        let h = law.termination.as_ref().unwrap();
        if let Some(why) = &h.refusal {
            return Err(why.clone());
        }
        let d = defs
            .iter()
            .find(|d| d.fn_id == *id)
            .ok_or("missing joint definition")?;
        shrinks.push(ShrinkSpec {
            fn_id: *id,
            params: d.params.clone(),
            guard: h.guard.clone(),
            entries: h.entries.clone(),
        });
    }
    let mut laws = Vec::new();
    for key in external {
        if let Some(fact) = crate::ir::proof_steps::facts::named(key) {
            laws.push(fact.law_ref());
            continue;
        }
        let t = ir
            .law_theorems
            .iter()
            .find(|t| is_law_key(inputs, t, key))
            .ok_or_else(|| format!("joint citation {key} has no theorem"))?;
        if t.steps.is_none() {
            return Err(format!("joint citation {key} has no closed proof"));
        }
        laws.push(law_ref(inputs, ir, t)?);
    }
    // A cited law that says a helper ends is checked against that helper's own
    // contract, and the contracts of the functions it recurses with.
    for ends in laws.iter().filter_map(|l| l.ends) {
        let contract = |id| {
            ir.law_theorems
                .iter()
                .find(|l| l.fn_id == id && l.termination.is_some())
                .and_then(|l| l.termination.as_ref())
        };
        for id in contract(ends).iter().flat_map(|h| &h.group) {
            if shrinks.iter().any(|h: &ShrinkSpec| h.fn_id == *id) {
                continue;
            }
            let h = contract(*id).ok_or("a helper of the group has no shrinks contract")?;
            let d = raw_def(inputs, *id).ok_or("missing helper definition")?;
            shrinks.push(ShrinkSpec {
                fn_id: *id,
                params: d.params.clone(),
                guard: h.guard.clone(),
                entries: h.entries.clone(),
            });
        }
    }
    // Include helper definitions transitively, even when they cannot be opened.
    let mut pending = Vec::new();
    for l in &results {
        decls::callees(&l.lhs, &mut pending);
        if let Some(p) = &l.premise {
            decls::callees(p, &mut pending);
        }
    }
    for h in &shrinks {
        for t in h.guard.iter().chain(&h.entries) {
            decls::callees(t, &mut pending);
        }
    }
    pending.extend(shrinks.iter().map(|h| h.fn_id));
    pending.extend(group.iter().copied());
    let mut seen = Vec::new();
    while let Some(id) = pending.pop() {
        if seen.contains(&id) {
            continue;
        }
        seen.push(id);
        if let Some(d) = raw_def(inputs, id) {
            pending.extend(calls(&d));
            if !defs.iter().any(|d| d.fn_id == id) {
                defs.push(d);
            }
        }
    }
    defs.retain(|d| seen.contains(&d.fn_id));
    defs.sort_by(|a, b| a.name.cmp(&b.name));
    let mut script = Script {
        obligation: obligation(inputs, ir, root)?,
        defs,
        consts: Vec::new(),
        laws,
        shrinks,
        decls: Default::default(),
        sigs: Vec::new(),
        proof: Proof::Joint {
            root: root.fn_id,
            results: results.clone(),
            goals: Vec::new(),
            evidence: Vec::new(),
        },
        plan: None,
    };
    decls::declare_types(inputs, &mut script);
    let texts = crate::proof_kernel::joint_goals(&sexpr::script(&script, symbols)?)?;
    let debug = std::env::var_os("AVER_STEPS_DEBUG").is_some();
    let mut used = std::collections::HashSet::new();
    let mut proofs = Vec::new();
    let mut failures = Vec::new();
    for text in texts {
        let ob = read_goal(&script, symbols, &text)?;
        let started = std::time::Instant::now();
        if debug {
            eprintln!("joint: {}: search", ob.key);
        }
        let parts = when_lines(ob.premise.as_ref().unwrap_or(&term::boolean(true)));
        let known: Vec<_> = parts
            .iter()
            .enumerate()
            .map(|(j, (t, _))| {
                (
                    format!("joint_when{j}"),
                    Eqn::new(t.clone(), term::boolean(true)),
                )
            })
            .collect();
        let using = Some(script.laws.clone());
        let mut hints = Found::default();
        let part = match prove_part(
            inputs,
            root,
            &ob,
            &known,
            &using,
            &[],
            &[],
            None,
            false,
            env::FUEL,
            &mut hints,
            ob.key.ends_with(".jointBody"),
        ) {
            Ok(part) => part,
            Err(why) => {
                if debug {
                    eprintln!(
                        "joint: {}: open after {:.3}s",
                        ob.key,
                        started.elapsed().as_secs_f64()
                    );
                }
                failures.push(
                if ob.key.ends_with(".jointGuard") {
                    format!("joint goal {}: result-law premise does not imply the guard: {why}", ob.key)
                } else {
                    format!("joint goal {} remains open: access (including strictly smaller calls) and every exit result must hold: {why}", ob.key)
                });
                continue;
            }
        };
        if debug {
            eprintln!(
                "joint: {}: closed after {:.3}s",
                ob.key,
                started.elapsed().as_secs_f64()
            );
        }
        let mut p = super::compact::compact(part.proof, &guarded(ir));
        for (j, (t, q)) in parts.into_iter().enumerate().rev() {
            p = Proof::Have {
                name: format!("joint_when{j}"),
                fact: t,
                proof: Box::new(q),
                body: Box::new(p),
            };
        }
        for l in part.laws {
            used.insert(l.key.clone());
            if !script.laws.iter().any(|x| x.key == l.key) {
                script.laws.push(l);
            }
        }
        for d in part.defs {
            if !script.defs.iter().any(|x| x.fn_id == d.fn_id) {
                script.defs.push(d);
            }
        }
        for c in part.consts {
            if !script.consts.iter().any(|x| x.name == c.name) {
                script.consts.push(c);
            }
        }
        proofs.push(p);
    }
    // Every member gets its own search, but publication is still all-or-nothing.
    // In particular, never attach the shorter list of successful proofs to the
    // joint script when any generated obligation remains open.
    if !failures.is_empty() {
        return Err(failures.join("\n"));
    }
    // A `using` line offers laws to every member. The script carries only those
    // a proof applies, so that the evidence does not hold proofs nobody reads,
    // and the laws that say a helper ends, which the kernel looks up itself.
    script
        .laws
        .retain(|l| l.ends.is_some() || used.contains(&l.key));
    let evidence: Vec<_> = crate::proof_kernel::citation_scripts(&script, &ir.law_theorems)
        .into_iter()
        .cloned()
        .collect();
    if let Proof::Joint {
        goals, evidence: e, ..
    } = &mut script.proof
    {
        *goals = proofs;
        *e = evidence;
    }
    decls::declare_types(inputs, &mut script);
    let mut published = Vec::new();
    for &j in selected {
        let mut s = script.clone();
        s.obligation = obligation(inputs, ir, &ir.law_theorems[j])?;
        if debug {
            eprintln!("joint: {}: kernel replay", s.obligation.key);
        }
        let text = sexpr::script(&s, symbols)?;
        crate::proof_kernel::verdict(&text)?;
        published.push(s);
    }
    Ok(published)
}

fn read_goal(script: &Script, names: &dyn sexpr::Names, text: &str) -> Result<Obligation, String> {
    let parsed = crate::ir::proof_steps::read::parse(text)?;
    let Sx::List(xs) = parsed else {
        return Err("malformed generated joint goal".into());
    };
    let [Sx::Atom(key), Sx::List(gs), Sx::List(ps), lhs] = xs.as_slice() else {
        return Err("malformed generated joint goal".into());
    };
    let types: HashMap<_, _> = script
        .defs
        .iter()
        .flat_map(|d| d.param_types.iter().chain([&d.ret]))
        .map(|t| (sexpr::ty_text(t, names), t.clone()))
        .collect();
    let reader = Reader::for_goal(script, names)?;
    let mut typed = Vec::new();
    for g in gs {
        let Sx::List(pair) = g else {
            return Err("malformed generated given".into());
        };
        let [Sx::Atom(n), ty] = pair.as_slice() else {
            return Err("malformed generated given".into());
        };
        let ty = types
            .get(&ty.print())
            .ok_or("generated result type is not in the definitions")?
            .clone();
        reader.declare_var(n, ty.clone());
        typed.push((n.clone(), ty));
    }
    let premise = match ps.as_slice() {
        [] => None,
        [p] => Some(reader.term(p)?),
        _ => return Err("multiple generated premises".into()),
    };
    Ok(Obligation {
        key: key.clone(),
        ends: None,
        givens: typed.iter().map(|(n, _)| n.clone()).collect(),
        ints: typed
            .iter()
            .filter(|(_, t)| *t == Type::Int)
            .map(|(n, _)| n.clone())
            .collect(),
        lists: typed
            .iter()
            .filter(|(_, t)| matches!(t, Type::List(_)))
            .map(|(n, _)| n.clone())
            .collect(),
        finite: typed
            .iter()
            .filter_map(|(n, t)| match t {
                Type::Bool => Some((n.clone(), crate::ir::proof_steps::Finite::Bool)),
                _ => None,
            })
            .collect(),
        types: typed,
        premise,
        refined: Vec::new(),
        lhs: reader.term(lhs)?,
        rhs: term::boolean(true),
    })
}
