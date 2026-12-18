//! A common structural measure for a whole recursive component.
//!
//! Select one parameter of each member. Every call within the component
//! must pass that parameter or a proper part of it; calls passing it
//! unchanged must form an acyclic graph. Thus (structural size, phase)
//! decreases on every edge, including a list walk nested in a variant.
//! The trusted implementation is Kernel.Structural; this is its producer.

use std::collections::{HashMap, HashSet};

use crate::ir::hir::{BuiltinCtor, ResolvedCallee, ResolvedCtor, ResolvedExpr, ResolvedPattern};
use crate::ir::identity::FnId;

use super::{
    Def, induct,
    term::{self, Term},
};

pub fn measure(structural: bool, value: Term) -> Term {
    term::builtin(
        if structural {
            "__proof_size"
        } else {
            "List.len"
        },
        vec![value],
        Some(crate::ast::Type::Int),
    )
}

pub fn order(smaller: Term, larger: Term) -> Term {
    term::binop(
        crate::ast::BinOp::Lt,
        measure(true, smaller),
        measure(true, larger),
    )
}

/// Finite search through equality edges and proper constructor parts. A
/// strict edge is mandatory; equality and a view alone never prove descent.
pub fn below(smaller: &Term, larger: &Term, equations: &[super::Eqn]) -> bool {
    let smaller = view(smaller);
    let mut todo = vec![(view(larger), false)];
    let mut seen = Vec::new();
    while let Some((at, strict)) = todo.pop() {
        if at == smaller && strict {
            return true;
        }
        // Lean's Array structural size is one plus the size of its list
        // view. This is a strict, proved view edge, unlike an arbitrary pure
        // function call. It may therefore continue a constructor-field path
        // (and is strict even when the vector itself is the larger value).
        if list_view_of(&smaller, &at) {
            return true;
        }
        if seen.contains(&(at.clone(), strict)) {
            continue;
        }
        if seen.len() == 256 {
            return false;
        }
        seen.push((at.clone(), strict));
        for eq in equations {
            let (a, b) = (view(&eq.lhs), view(&eq.rhs));
            for (get, some) in [(&a, &b), (&b, &a)] {
                if let Some(child) = indexed_child(&at, get, some) {
                    todo.push((view(child), true));
                }
            }
            if at == a {
                todo.push((b.clone(), strict));
            }
            if at == b {
                todo.push((a, strict));
            }
        }
        for part in parts(&at) {
            todo.push((view(&part), true));
        }
    }
    false
}

/// Only a checked equality with a successful read creates this edge.
/// Neither a bare read nor an element of a different vector is a child.
fn indexed_child<'a>(vector: &Term, get: &Term, some: &'a Term) -> Option<&'a Term> {
    let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &get.node else {
        return None;
    };
    let ResolvedExpr::Ctor(c, fields) = &some.node else {
        return None;
    };
    (b == "Vector.get"
        && args.len() == 2
        && view(&args[0]) == *vector
        && matches!(c, ResolvedCtor::Builtin(BuiltinCtor::OptionSome))
        && fields.len() == 1)
        .then(|| &fields[0])
}

fn list_view_of(view: &Term, vector: &Term) -> bool {
    matches!(
        &view.node,
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
            if b == "List.fromVector" && xs.len() == 1 && term::canon_eq(&xs[0], vector)
    )
}

fn view(t: &Term) -> Term {
    if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs) = &t.node
        && xs.len() == 1
        && let ResolvedExpr::Call(ResolvedCallee::Builtin(c), ys) = &xs[0].node
        && ys.len() == 1
        && matches!(
            (b.as_str(), c.as_str()),
            ("List.fromVector", "Vector.fromList") | ("Vector.fromList", "List.fromVector")
        )
    {
        return view(&ys[0]);
    }
    term::canon(t)
}

fn parts(t: &Term) -> Vec<Term> {
    match &t.node {
        ResolvedExpr::Ctor(_, args) => args.iter().cloned().collect(),
        // Lean erases a singleton tuple; it is not a strict size edge.
        ResolvedExpr::Tuple(xs) if xs.len() >= 2 => xs.iter().cloned().collect(),
        ResolvedExpr::List(xs) if !xs.is_empty() => {
            vec![xs[0].clone(), term::list(xs[1..].to_vec())]
        }
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
            if b == "List.prepend" && xs.len() == 2 =>
        {
            xs.iter().cloned().collect()
        }
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
            if b == "Vector.fromList" && xs.len() == 1 =>
        {
            xs.iter().cloned().collect()
        }
        ResolvedExpr::RecordCreate { fields, .. } => {
            fields.iter().map(|(_, v)| v.clone()).collect()
        }
        _ => Vec::new(),
    }
}

/// Bound the search, not the recursion being justified. Exhaustion refuses.
const CHOICES: usize = 256;

pub fn accepts(def: &Def, ds: &[Def]) -> bool {
    measured_place(def, ds).is_some()
}

pub fn measured_place(def: &Def, ds: &[Def]) -> Option<usize> {
    let peers = induct::helpers(def.fn_id, ds);
    let group: Vec<&Def> = ds
        .iter()
        .filter(|d| d.fn_id == def.fn_id || peers.contains(&d.fn_id))
        .collect();
    let mut budget = CHOICES;
    let mut places = Vec::new();
    if !select(&group, &mut places, &mut budget) {
        return None;
    }
    let index = group.iter().position(|d| d.fn_id == def.fn_id)?;
    places.get(index).copied()
}

fn select(group: &[&Def], places: &mut Vec<usize>, budget: &mut usize) -> bool {
    if *budget == 0 {
        return false;
    }
    *budget -= 1;
    if places.len() == group.len() {
        return check(group, places);
    }
    for j in 0..group[places.len()].params.len() {
        places.push(j);
        let accepted = select(group, places, budget);
        if accepted {
            return true;
        }
        places.pop();
    }
    false
}

fn check(group: &[&Def], places: &[usize]) -> bool {
    let selected: HashMap<FnId, (usize, usize)> = group
        .iter()
        .zip(places)
        .map(|(d, j)| (d.fn_id, (*j, d.params.len())))
        .collect();
    let mut same = Vec::new();
    for (d, j) in group.iter().zip(places) {
        let mut scope = HashMap::from([(d.params[*j].clone(), false)]);
        for (n, v) in &d.lets {
            if !walk(v, d.fn_id, &selected, &scope, &mut same) {
                return false;
            }
            let part = origin(v, &scope);
            scope.remove(n);
            if let Some(strict) = part {
                scope.insert(n.clone(), strict);
            }
        }
        if !walk(&d.body, d.fn_id, &selected, &scope, &mut same) {
            return false;
        }
    }
    // Removing sinks succeeds exactly for an acyclic graph. Its reverse
    // topological order supplies the phase, without trusting a supplied rank.
    let mut remaining: HashSet<FnId> = selected.keys().copied().collect();
    loop {
        if remaining.is_empty() {
            return true;
        }
        let sinks: Vec<_> = remaining
            .iter()
            .copied()
            .filter(|f| !same.iter().any(|(a, b)| a == f && remaining.contains(b)))
            .collect();
        if sinks.is_empty() {
            return false;
        }
        for f in sinks {
            remaining.remove(&f);
        }
    }
}

/// `false` is the original value; `true` a strict structural part.
fn origin(t: &Term, scope: &HashMap<String, bool>) -> Option<bool> {
    match &t.node {
        ResolvedExpr::Ident(n) => scope.get(n).copied(),
        ResolvedExpr::Attr(o, _) => origin(o, scope).map(|_| true),
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs) => match (b.as_str(), xs.as_slice()) {
            ("List.fromVector" | "Vector.fromList", [x]) | ("List.drop" | "List.take", [x, _]) => {
                origin(x, scope)
            }
            _ => None,
        },
        _ => None,
    }
}

fn walk(
    t: &Term,
    caller: FnId,
    selected: &HashMap<FnId, (usize, usize)>,
    scope: &HashMap<String, bool>,
    same: &mut Vec<(FnId, FnId)>,
) -> bool {
    match &t.node {
        ResolvedExpr::Call(ResolvedCallee::Fn(f), xs)
        | ResolvedExpr::TailCall {
            target: f,
            args: xs,
            ..
        } => {
            if let Some(&(j, arity)) = selected.get(f) {
                if xs.len() != arity {
                    return false;
                }
                match origin(&xs[j], scope) {
                    None => return false,
                    Some(false) => same.push((caller, *f)),
                    Some(true) => {}
                }
            }
        }
        ResolvedExpr::Match { subject, arms } => {
            if !walk(subject, caller, selected, scope, same) {
                return false;
            }
            let part = origin(subject, scope);
            let indexed = match &subject.node {
                ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
                    if b == "Vector.get" && xs.len() == 2 =>
                {
                    origin(&xs[0], scope)
                }
                _ => None,
            };
            return arms.iter().all(|arm| {
                let mut inner = scope.clone();
                let names = term::pattern_binders(&arm.pattern);
                for n in &names {
                    inner.remove(n);
                }
                if let Some(strict) = part {
                    match &arm.pattern {
                        ResolvedPattern::Ident(n) => {
                            inner.insert(n.clone(), strict);
                        }
                        ResolvedPattern::Cons(..)
                        | ResolvedPattern::Ctor(..)
                        | ResolvedPattern::Tuple(..) => {
                            for n in names {
                                inner.insert(n, true);
                            }
                        }
                        _ => {}
                    }
                }
                if indexed.is_some()
                    && let ResolvedPattern::Ctor(c, fields) = &arm.pattern
                    && matches!(c, ResolvedCtor::Builtin(BuiltinCtor::OptionSome))
                    && fields.len() == 1
                {
                    for n in term::pattern_binders(&arm.pattern) {
                        inner.insert(n, true);
                    }
                }
                walk(&arm.body, caller, selected, &inner, same)
            });
        }
        _ => {}
    }
    term::children(t)
        .into_iter()
        .all(|c| walk(c, caller, selected, scope, same))
}
