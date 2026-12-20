use super::*;
use crate::ast::{BinOp, Type};
use crate::ir::proof_steps::{Decls, Obligation, Script, SplitCase, SplitCtor, sexpr};

struct Names;
impl sexpr::Names for Names {
    fn fn_name(&self, _: crate::ir::identity::FnId) -> String {
        unreachable!("these scripts have no functions")
    }
    fn ctor_name(&self, _: &crate::ir::hir::ResolvedCtor) -> String {
        unreachable!("these scripts use only lists")
    }
}

fn script(lhs: Term, rhs: Term, proof: Proof) -> Script {
    Script {
        obligation: Obligation {
            key: "compact.prefix".into(),
            ends: None,
            givens: vec!["xs".into()],
            types: vec![("xs".into(), Type::List(Box::new(Type::Int)))],
            finite: vec![],
            lists: vec!["xs".into()],
            ints: vec![],
            premise: None,
            refined: vec![],
            lhs,
            rhs,
        },
        defs: vec![],
        consts: vec![],
        laws: vec![],
        shrinks: vec![],
        decls: Decls::default(),
        sigs: vec![],
        proof,
        plan: None,
    }
}

fn list_split(make: impl Fn(Term) -> Proof) -> Proof {
    Proof::Split {
        on: term::var("xs"),
        hyp: "case".into(),
        cases: vec![
            SplitCase {
                ctor: SplitCtor::Nil,
                binders: vec![],
                proof: make(term::nil()),
            },
            SplitCase {
                ctor: SplitCtor::Cons,
                binders: vec!["head".into(), "tail".into()],
                proof: make(term::builtin(
                    "List.prepend",
                    vec![term::var("head"), term::var("tail")],
                    None,
                )),
            },
        ],
    }
}

fn checked(s: &Script) -> String {
    let text = sexpr::script(s, &Names).unwrap();
    assert_eq!(
        crate::proof_kernel::verdict(&text),
        Ok("compact.prefix".into()),
        "{text}"
    );
    crate::ir::proof_steps::shared::unshare(&text).unwrap()
}

#[test]
fn shared_split_prefix_is_written_once_and_replays() {
    let two = term::int(&2.into());
    let sum = term::binop(BinOp::Add, term::int(&1.into()), term::int(&1.into()));
    let compute = Proof::Compute {
        lhs: sum.clone(),
        rhs: two.clone(),
    };
    let p = list_split(|_| Proof::Trans {
        terms: vec![sum.clone(), two.clone(), two.clone()],
        steps: vec![compute.clone(), Proof::Refl(two.clone())],
    });
    let mut s = script(sum, two, p);
    let before = checked(&s);
    let step = sexpr::proof(&compute, &Names).unwrap();
    assert_eq!(before.matches(&step).count(), 2);
    s.proof = compact(s.proof, &[]);
    let Proof::Trans { steps, .. } = &s.proof else {
        panic!("the prefix must precede the split: {:?}", s.proof);
    };
    assert_eq!(steps[0], compute);
    assert!(matches!(steps[1], Proof::Split { .. }));
    let after = checked(&s);
    assert_eq!(after.matches(&step).count(), 1);
}

#[test]
fn split_hypothesis_is_read_only_inside_its_case() {
    let xs = term::var("xs");
    let p = list_split(|value| Proof::Trans {
        terms: vec![xs.clone(), value, xs.clone()],
        steps: vec![
            Proof::Hyp("case".into()),
            Proof::Symm(Box::new(Proof::Hyp("case".into()))),
        ],
    });
    let mut s = script(xs.clone(), xs, p);
    checked(&s);
    s.proof = compact(s.proof, &[]);
    let Proof::Split { cases, .. } = &s.proof else {
        panic!("a case hypothesis escaped the split: {:?}", s.proof);
    };
    for case in cases {
        let Proof::Trans { steps, .. } = &case.proof else {
            panic!("expected the case's two steps");
        };
        assert_eq!(steps[0], Proof::Hyp("case".into()));
    }
    checked(&s);
}

#[test]
fn identical_prefix_reading_a_case_hypothesis_stays_inside() {
    let zero = term::int(&0.into());
    let goal = term::binop(BinOp::Lte, zero.clone(), zero.clone());
    // Both branches have exactly the same terms and steps. Even a
    // zero-weight premise is read and must be in scope for the kernel.
    let first = Proof::Linear {
        goal: goal.clone(),
        value: true,
        hyps: vec!["case".into()],
        weights: vec![1.into(), 0.into()],
        cuts: vec![],
    };
    let body = Proof::Trans {
        terms: vec![goal.clone(), term::boolean(true), term::boolean(true)],
        steps: vec![first, Proof::Refl(term::boolean(true))],
    };
    let p = Proof::Cases {
        on: term::binop(BinOp::Lte, zero, term::var("n")),
        hyp: "case".into(),
        if_true: Box::new(body.clone()),
        if_false: Box::new(body),
    };
    let mut s = script(goal, term::boolean(true), p);
    s.obligation.givens = vec!["n".into()];
    s.obligation.types = vec![("n".into(), Type::Int)];
    s.obligation.lists.clear();
    s.obligation.ints = vec!["n".into()];
    checked(&s);
    s.proof = compact(s.proof, &[]);
    assert!(matches!(s.proof, Proof::Cases { .. }));
    checked(&s);
}
