//! `String.contains(a, b)` for a written `b`. The kernel reads a text as
//! the list of its characters (`text.chars.concat`, `text.contains.chars`)
//! and a text inside another as a run of one list inside the other
//! (`list.has_run.nil`, `list.has_run.cons`). The proof walks `a` from the
//! left: what is written is read character by character, a part nobody
//! wrote (`{n}`) is skipped as a whole (`List.hasRun.afterConcat`), and
//! where the characters read next are those of `b`, the run is there.
//! Only a true `String.contains` is shown: a part that is not written could
//! hold `b` itself, so what the walk does not find stays open.

use num_bigint::BigInt;

use crate::ast::{BinOp, Literal};
use crate::ir::hir::{ResolvedCallee, ResolvedExpr};
use crate::ir::proof_steps::term::{self, Term, canon};
use crate::ir::proof_steps::{Proof, WallRule, facts};

use super::chain::Chain;
use super::env::Env;

/// Most written characters the walk reads before it gives up: each one is a
/// step that states the rest of the text.
const MAX_READ: usize = 200;

fn written(t: &Term) -> Option<&str> {
    match &t.node {
        ResolvedExpr::Literal(Literal::Str(s)) => Some(s),
        _ => None,
    }
}

fn call<'t>(t: &'t Term, name: &str) -> Option<&'t [Term]> {
    match &t.node {
        ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) if b == name => Some(args),
        _ => None,
    }
}

fn int(n: usize) -> Term {
    term::int(&BigInt::from(n))
}

fn list(name: &str, args: Vec<Term>) -> Term {
    term::builtin(name, args, None)
}

fn rule(rule: WallRule, subst: Vec<(&str, Term)>, premises: Vec<Proof>) -> Option<(Proof, Term)> {
    let subst: Vec<(String, Term)> = subst.into_iter().map(|(k, v)| (k.into(), v)).collect();
    let (_, concl) = rule.instantiate(&subst)?;
    let proof = Proof::Rule {
        rule,
        subst,
        premises,
    };
    Some((proof, concl.rhs))
}

fn holds(op: BinOp, a: Term, b: Term) -> Proof {
    Proof::Compute {
        lhs: canon(&term::binop(op, a, b)),
        rhs: term::boolean(true),
    }
}

impl Env<'_> {
    /// `cur`, which is `String.contains(a, b)`, is `true`.
    pub(super) fn contained_text(&mut self, cur: &Term) -> Option<Proof> {
        let [a, b] = call(cur, "String.contains")? else {
            return None;
        };
        let needle: Vec<String> = written(b)?.chars().map(String::from).collect();
        let mut chain = Chain::new(cur);
        let (proof, to) = rule(
            WallRule::TextContainsChars,
            vec![("a", a.clone()), ("b", b.clone())],
            vec![],
        )?;
        chain.push(proof, to);
        let chars = canon(&term::chars(b.clone()));
        let cells = term::cell_of(&chars)?;
        chain.push_at(&[1], Proof::Cell { list: chars }, &cells);
        let whole = term::children(chain.cur())[0].clone();
        let found = self.run_inside(&whole, &cells, &needle, MAX_READ)?;
        chain.push(found, term::boolean(true));
        Some(chain.finish().1)
    }

    /// The list `l` of a text's characters one step nearer to its first
    /// character in front of the rest; `None` where it is that already, or
    /// starts with a part nobody wrote.
    fn nearer_front(&mut self, l: &Term) -> Option<(Proof, Term)> {
        if matches!(&l.node, ResolvedExpr::List(_)) {
            return Some((Proof::Cell { list: l.clone() }, term::cell_of(l)?));
        }
        if let Some([s]) = call(l, "String.chars") {
            if let Some(cells) = term::cell_of(l) {
                return Some((Proof::Cell { list: l.clone() }, cells));
            }
            if let ResolvedExpr::BinOp(BinOp::Add, a, b) = &s.node {
                let parts = vec![("a", a.as_ref().clone()), ("b", b.as_ref().clone())];
                return rule(WallRule::TextCharsConcat, parts, vec![]);
            }
            let first = term::cell_of(s)?;
            let step = Proof::Congr {
                ctx: term::context_at(l, &[0]),
                inner: Box::new(Proof::Cell { list: s.clone() }),
            };
            return Some((step, term::chars(first)));
        }
        let [front, rest] = call(l, "List.concat")? else {
            return None;
        };
        if matches!(&front.node, ResolvedExpr::List(xs) if xs.is_empty()) {
            return rule(WallRule::ConcatNil, vec![("b", rest.clone())], vec![]);
        }
        if let Some([x, a]) = call(front, "List.prepend") {
            let parts = vec![("x", x.clone()), ("a", a.clone()), ("b", rest.clone())];
            return rule(WallRule::ConcatCons, parts, vec![]);
        }
        if let Some([a, b]) = call(front, "List.concat") {
            return self.cite_fact(
                "List.concat.assoc",
                vec![a.clone(), b.clone(), rest.clone()],
            );
        }
        let (proof, to) = self.nearer_front(front)?;
        let ctx = term::context_at(l, &[0]);
        let new = term::plug(&ctx, &to);
        let step = Proof::Congr {
            ctx,
            inner: Box::new(proof),
        };
        Some((step, new))
    }

    /// The builtin fact `key` without a `when`, at `values`, with its right
    /// side.
    fn cite_fact(&mut self, key: &str, values: Vec<Term>) -> Option<(Proof, Term)> {
        let law = facts::named(key)?.law_ref();
        let subst: Vec<(String, Term)> = law.givens.iter().cloned().zip(values).collect();
        let to = canon(&term::subst(&law.rhs, &subst).ok()?);
        let proof = Proof::Law {
            law: law.key.clone(),
            subst,
            premise: None,
        };
        self.use_law(law);
        Some((proof, to))
    }

    /// `l` with its first character in front, as far as it is written.
    fn at_front(&mut self, l: &Term) -> Chain {
        let mut chain = Chain::new(l);
        while let Some((proof, to)) = self.nearer_front(&chain.cur().clone()) {
            chain.push(proof, to);
        }
        chain
    }

    /// `__list_has_run(l, run) = true`, `run` the list literal of the
    /// characters `needle`, reading at most `left` written characters.
    fn run_inside(
        &mut self,
        l: &Term,
        run: &Term,
        needle: &[String],
        left: usize,
    ) -> Option<Proof> {
        let mut chain = Chain::new(&term::has_run(l.clone(), run.clone()));
        let (l, front) = self.at_front(l).finish();
        if l != term::children(chain.cur())[0].clone() {
            chain.push_at(&[0], front, &l);
        }
        let done = term::boolean(true);
        if let Some([skipped, rest]) = call(&l, "List.concat") {
            let there = self.run_inside(rest, run, needle, left)?;
            let law = facts::named("List.hasRun.afterConcat")?.law_ref();
            let values = [skipped.clone(), rest.clone(), run.clone()];
            chain.push(
                Proof::Law {
                    law: law.key.clone(),
                    subst: law.givens.iter().cloned().zip(values).collect(),
                    premise: Some(Box::new(there)),
                },
                done,
            );
            self.use_law(law);
            return Some(chain.finish().1);
        }
        if matches!(&l.node, ResolvedExpr::List(xs) if xs.is_empty()) && needle.is_empty() {
            let (proof, to) = rule(WallRule::HasRunNil, vec![("y", run.clone())], vec![])?;
            chain.push(proof, to);
            let (same, _) = rule(WallRule::BeqRefl, vec![("a", run.clone())], vec![])?;
            chain.push(same, done);
            return Some(chain.finish().1);
        }
        let [x, rest] = call(&l, "List.prepend")? else {
            return None;
        };
        let (x, rest) = (x.clone(), rest.clone());
        let parts = vec![("x", x), ("a", rest.clone()), ("y", run.clone())];
        let (proof, to) = rule(WallRule::HasRunCons, parts, vec![])?;
        chain.push(proof, to);
        let sides: Vec<Term> = term::children(chain.cur()).into_iter().cloned().collect();
        if let Some(here) = self.starts_with(&l, run, needle) {
            chain.push_at(&[0], here, &done);
            let (proof, _) = rule(WallRule::OrTrueL, vec![("b", sides[1].clone())], vec![])?;
            chain.push(proof, done);
            return Some(chain.finish().1);
        }
        let there = self.run_inside(&rest, run, needle, left.checked_sub(1)?)?;
        chain.push_at(&[1], there, &done);
        let (proof, _) = rule(WallRule::OrTrueR, vec![("a", sides[0].clone())], vec![])?;
        chain.push(proof, done);
        Some(chain.finish().1)
    }

    /// `(List.take(l, List.len(run)) == run) = true` where `l` starts with
    /// the characters of `run`.
    fn starts_with(&mut self, l: &Term, run: &Term, needle: &[String]) -> Option<Proof> {
        let count = term::builtin("List.len", vec![run.clone()], Some(crate::ast::Type::Int));
        let taken = list("List.take", vec![l.clone(), count.clone()]);
        let mut chain = Chain::new(&term::binop(BinOp::Eq, taken, run.clone()));
        let (n, counted) = self.whnf(&count).ok()?.chain.finish();
        if n != int(needle.len()) {
            return None;
        }
        chain.push_at(&[0, 1], counted, &n);
        // The path to what is still to be taken: behind one cell more for
        // each character read.
        let mut path = vec![0];
        for (i, c) in needle.iter().enumerate() {
            let here = term::at(chain.cur(), &path).clone();
            let from = term::children(&here)[0].clone();
            let (front, moved) = self.at_front(&from).finish();
            let [x, rest] = call(&front, "List.prepend")? else {
                return None;
            };
            if written(x)? != c {
                return None;
            }
            if front != from {
                let mut at = path.clone();
                at.push(0);
                chain.push_at(&at, moved, &front);
            }
            let left = int(needle.len() - i);
            let parts = vec![("x", x.clone()), ("a", rest.clone()), ("n", left.clone())];
            let above = holds(BinOp::Gt, left.clone(), int(0));
            let (proof, to) = rule(WallRule::TakeConsGt, parts, vec![above])?;
            chain.push_at(&path, proof, &to);
            path.push(1);
            let mut at = path.clone();
            at.push(1);
            let fewer = canon(&term::binop(BinOp::Sub, left, int(1)));
            let to = int(needle.len() - i - 1);
            let computed = Proof::Compute {
                lhs: fewer,
                rhs: to.clone(),
            };
            chain.push_at(&at, computed, &to);
        }
        let rest = term::children(term::at(chain.cur(), &path))[0].clone();
        let law = facts::named("List.take.nonPositive")?.law_ref();
        let nothing = Proof::Law {
            law: law.key.clone(),
            subst: law.givens.iter().cloned().zip([rest, int(0)]).collect(),
            premise: Some(Box::new(holds(BinOp::Lte, int(0), int(0)))),
        };
        self.use_law(law);
        chain.push_at(&path, nothing, &term::nil());
        // The literal, taken apart into the same cells.
        let mut cells = Chain::new(run);
        let mut path = Vec::new();
        while let Some(cell) = term::cell_of(term::at(cells.cur(), &path)) {
            let list = term::at(cells.cur(), &path).clone();
            cells.push_at(&path, Proof::Cell { list }, &cell);
            path.push(1);
        }
        let (as_cells, proof) = cells.finish();
        if as_cells != term::children(chain.cur())[0].clone() {
            return None;
        }
        if as_cells != *run {
            chain.push_at(&[0], Proof::Symm(Box::new(proof)), run);
        }
        let (same, to) = rule(WallRule::BeqRefl, vec![("a", run.clone())], vec![])?;
        chain.push(same, to);
        Some(chain.finish().1)
    }
}
