use crate::ast::{BinOp, Spanned};
use crate::ir::hir::{ResolvedExpr, ResolvedMatchArm, ResolvedPattern};

use super::claim::claim;
use super::sexpr::{BuiltinsOnly, script as serialise};
use super::term::{self, var};
use super::{Const, Eqn, Obligation, Proof, Script, WallRule};

/// A script for `lhs = rhs`: the givens are `a`, `b` and every variable
/// the claim names, each an Int (a list of them when it is named `xs` or
/// `ys`) unless a test says otherwise.
fn script(lhs: super::Term, rhs: super::Term, proof: Proof) -> Script {
    let mut givens: Vec<String> = vec!["a".into(), "b".into()];
    let mut free = Vec::new();
    term::free_vars(&lhs, &mut free);
    term::free_vars(&rhs, &mut free);
    // A qualified name is a module-level binding, never a given.
    for n in free {
        if !givens.contains(&n) && !n.contains('.') {
            givens.push(n);
        }
    }
    Script {
        obligation: Obligation {
            key: "f.law".into(),
            ends: None,
            types: givens
                .iter()
                .map(|g| {
                    let ty = match g.as_str() {
                        "xs" | "ys" => crate::ast::Type::List(Box::new(crate::ast::Type::Int)),
                        _ => crate::ast::Type::Int,
                    };
                    (g.clone(), ty)
                })
                .collect(),
            givens,
            finite: Vec::new(),
            lists: Vec::new(),
            ints: Vec::new(),
            premise: None,
            refined: Vec::new(),
            lhs,
            rhs,
        },
        defs: Vec::new(),
        consts: Vec::new(),
        laws: Vec::new(),
        shrinks: Vec::new(),
        decls: Default::default(),
        sigs: Vec::new(),
        plan: None,
        proof,
    }
}

/// `ty` with Int for each type variable: one type a builtin fact holds at.
fn ground(ty: &crate::ast::Type) -> crate::ast::Type {
    use crate::ast::Type;
    let g = |t: &Type| Box::new(ground(t));
    match ty {
        Type::Var(_) => Type::Int,
        Type::List(a) => Type::List(g(a)),
        Type::Option(a) => Type::Option(g(a)),
        Type::Vector(a) => Type::Vector(g(a)),
        Type::Map(k, v) => Type::Map(g(k), g(v)),
        other => other.clone(),
    }
}

/// `s` with every given of type `ty`.
fn typed(mut s: Script, ty: crate::ast::Type) -> Script {
    for (_, t) in &mut s.obligation.types {
        *t = ty.clone();
    }
    s
}

/// The kernel written in Aver on a script: the one checker of step proofs.
fn kernel(s: &Script) -> Result<(), String> {
    crate::proof_kernel::verdict(&serialise(s, &BuiltinsOnly)?).map(|_| ())
}

fn add(a: super::Term, b: super::Term) -> super::Term {
    term::binop(BinOp::Add, a, b)
}

#[test]
fn a_rule_instance_proves_its_conclusion_and_nothing_else() {
    let beq = |a, b| term::binop(BinOp::Eq, a, b);
    let comm = Proof::Rule {
        rule: WallRule::BeqSymm,
        subst: vec![("a".into(), var("x")), ("b".into(), var("y"))],
        premises: Vec::new(),
    };
    let good = script(
        beq(var("x"), var("y")),
        beq(var("y"), var("x")),
        comm.clone(),
    );
    assert!(kernel(&good).is_ok());
    let wrong = script(beq(var("x"), var("y")), beq(var("x"), var("y")), comm);
    assert!(kernel(&wrong).is_err());
    let unbound = Proof::Rule {
        rule: WallRule::BeqSymm,
        subst: vec![("a".into(), var("x"))],
        premises: Vec::new(),
    };
    assert!(claim(&unbound, &good, &Vec::new()).is_err());
}

/// `int.ne.def`: `(a != b) = Bool.not(a == b)` at two values of a type whose
/// `==` is equality, and only that.
#[test]
fn the_kernel_reads_not_equal_as_the_negation_of_equal_where_equal_is_equality() {
    let (x, y) = (|| var("x"), || var("y"));
    let ne = |a, b| term::binop(BinOp::Neq, a, b);
    let not_eq = |a, b| term::bool_not(term::binop(BinOp::Eq, a, b));
    let step = |a, b| Proof::Rule {
        rule: WallRule::NeDef,
        subst: vec![("a".into(), a), ("b".into(), b)],
        premises: Vec::new(),
    };
    let good = script(ne(x(), y()), not_eq(x(), y()), step(x(), y()));
    assert!(kernel(&good).is_ok());
    let mutants = [
        // The sides of `==` swapped against the instance.
        script(ne(x(), y()), not_eq(y(), x()), step(x(), y())),
        // The instance at the other order.
        script(ne(x(), y()), not_eq(x(), y()), step(y(), x())),
        // `!=` read as `==`, and with the negation dropped.
        script(
            ne(x(), y()),
            term::binop(BinOp::Eq, x(), y()),
            step(x(), y()),
        ),
        // The equation read backwards without `symm`.
        script(not_eq(x(), y()), ne(x(), y()), step(x(), y())),
    ];
    for (i, m) in mutants.iter().enumerate() {
        assert!(kernel(m).is_err(), "mutant {i}");
    }
    // At Bool and String givens, whose `==` is equality, it holds too; at
    // Float givens, whose `==` a NaN breaks, it is refused.
    for ty in [crate::ast::Type::Bool, crate::ast::Type::Str] {
        assert!(kernel(&typed(good.clone(), ty.clone())).is_ok(), "{ty:?}");
    }
    let err = kernel(&typed(good.clone(), crate::ast::Type::Float)).unwrap_err();
    assert!(err.contains("== on Float is not equality"), "{err}");
}

#[test]
fn substitution_refuses_to_capture_a_pattern_binder() {
    let arm = ResolvedMatchArm {
        pattern: ResolvedPattern::Ident("x".into()),
        body: crate::ast::Shared::new(var("y")),
        binding_slots: std::sync::OnceLock::new(),
    };
    let m = Spanned::bare(ResolvedExpr::Match {
        subject: crate::ast::Shared::new(var("s")),
        arms: crate::ast::shared::vec(vec![arm]),
    });
    assert!(term::subst(&m, &[("y".into(), var("x"))]).is_err());
    assert!(term::subst(&m, &[("y".into(), var("z"))]).is_ok());
}

#[test]
fn a_congruence_needs_exactly_one_hole_and_a_hypothesis_must_be_in_scope() {
    let ctx = add(term::hole(), term::hole());
    let p = Proof::Congr {
        ctx,
        inner: Box::new(Proof::Refl(var("a"))),
    };
    let two_holes = script(add(var("a"), var("a")), add(var("a"), var("a")), p);
    assert!(kernel(&two_holes).is_err());
    let s = script(var("a"), var("a"), Proof::Refl(var("a")));
    let hyp = Proof::Hyp("h".into());
    assert!(claim(&hyp, &s, &Vec::new()).is_err());
    let scoped = vec![("h".to_string(), Eqn::new(var("c"), term::boolean(true)))];
    assert!(claim(&hyp, &s, &scoped).is_ok());
}

#[test]
fn compute_decides_closed_terms_only() {
    let s = |p: Proof| match &p {
        Proof::Compute { lhs, rhs } => script(lhs.clone(), rhs.clone(), p.clone()),
        _ => unreachable!(),
    };
    let eight_minus_one = term::binop(BinOp::Sub, term::int(&8.into()), term::int(&1.into()));
    let good = Proof::Compute {
        lhs: eight_minus_one.clone(),
        rhs: term::int(&7.into()),
    };
    assert!(kernel(&s(good)).is_ok());
    let wrong = Proof::Compute {
        lhs: eight_minus_one,
        rhs: term::int(&6.into()),
    };
    assert!(kernel(&s(wrong)).is_err());
    let open = Proof::Compute {
        lhs: add(var("a"), term::int(&0.into())),
        rhs: var("a"),
    };
    assert!(kernel(&s(open)).is_err());
}

#[test]
fn every_wall_rule_round_trips_its_identifier() {
    for rule in WallRule::ALL {
        assert_eq!(WallRule::from_id(rule.id()), Some(rule));
        let subst: Vec<(String, super::Term)> = rule
            .binders()
            .iter()
            .map(|b| (b.to_string(), var(&format!("v_{b}"))))
            .collect();
        assert!(rule.instantiate(&subst).is_some(), "{}", rule.id());
    }
}

/// Each wall rule with at most one premise of the form `p = true`, as a one-step script whose
/// `when` is the premise: the kernel accepts it, and refuses it once its
/// conclusion is changed.
#[test]
fn the_kernel_checks_every_wall_rule() {
    for rule in WallRule::ALL {
        let (premises, concl) = rule.schema();
        // A `when` states a premise `p = true`; the others are covered
        // by the producers' tests.
        if premises.len() > 1
            || premises
                .iter()
                .any(|p| term::bool_value(&p.rhs) != Some(true))
        {
            continue;
        }
        let premise = premises.first().map(|p| p.lhs.clone());
        let subst: Vec<(String, super::Term)> = rule
            .binders()
            .iter()
            .map(|b| (b.to_string(), var(b)))
            .collect();
        let step = Proof::Rule {
            rule,
            subst,
            premises: premise.iter().map(|_| Proof::Hyp("when".into())).collect(),
        };
        let mut s = script(concl.lhs.clone(), concl.rhs.clone(), step);
        s.obligation.givens = rule.binders().iter().map(|b| b.to_string()).collect();
        s.obligation.premise = premise;
        // The rule holds at some types of its binders; the kernel names
        // them, so the test looks for the first typing it accepts.
        use crate::ast::Type;
        let int = || Box::new(Type::Int);
        let kinds = [
            Type::Int,
            Type::Bool,
            Type::List(int()),
            Type::Map(int(), int()),
            Type::Vector(int()),
            Type::Str,
            Type::List(Box::new(Type::Str)),
        ];
        let n = s.obligation.givens.len();
        let typings = (0..kinds.len().pow(n as u32)).map(|mut k| {
            let mut types = Vec::new();
            for g in &s.obligation.givens {
                types.push((g.clone(), kinds[k % kinds.len()].clone()));
                k /= kinds.len();
            }
            types
        });
        let mut found = None;
        for types in typings {
            let mut t = s.clone();
            t.obligation.types = types;
            if kernel(&t).is_ok() {
                found = Some(t);
                break;
            }
        }
        let Some(mut s) = found else {
            panic!(
                "{}: no typing of its binders is accepted: {:?}",
                rule.id(),
                kernel(&s)
            );
        };
        s.obligation.rhs = term::builtin("List.reverse", vec![concl.rhs.clone()], None);
        assert!(kernel(&s).is_err(), "{}", rule.id());
    }
}

/// A true `a == b` between Floats does not make `a` and `b` the same value
/// (`0.0 == -0.0`), so the equality rule refuses a Float and a list of
/// them: its binders take only a type whose `==` is equality. Between Ints
/// it rewrites.
#[test]
fn a_float_equality_does_not_rewrite() {
    use crate::ast::Type;
    let typed_var = |name: &str, ty: Type| {
        let t = var(name);
        t.set_ty(ty);
        t
    };
    for (ty, accepted) in [
        (Type::Int, true),
        (Type::Float, false),
        (Type::List(Box::new(Type::Float)), false),
    ] {
        let (a, b) = (typed_var("a", ty.clone()), typed_var("b", ty.clone()));
        let show = |x: super::Term| term::builtin("List.prepend", vec![x, term::nil()], None);
        let step = Proof::Congr {
            ctx: show(term::hole()),
            inner: Box::new(Proof::Rule {
                rule: WallRule::EqOfBeq,
                subst: vec![("a".into(), a.clone()), ("b".into(), b.clone())],
                premises: vec![Proof::Hyp("when".into())],
            }),
        };
        let mut s = typed(script(show(a.clone()), show(b.clone()), step), ty.clone());
        s.obligation.premise = Some(term::binop(BinOp::Eq, a, b));
        assert_eq!(kernel(&s).is_ok(), accepted, "{ty:?}: {:?}", kernel(&s));
    }
}

/// A split into the true and false cases holds only for a Bool: on an Int
/// neither case happens, and two branches proving the claim under
/// impossible hypotheses would prove anything. The kernel splits on a
/// comparison, and on a call only when the definition it opens is marked as
/// returning a Bool.
#[test]
fn a_split_is_on_a_bool() {
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let zero = term::int(&0.into());
    let split = |on: super::Term| Proof::Cases {
        on,
        hyp: "h".into(),
        if_true: Box::new(Proof::Refl(zero.clone())),
        if_false: Box::new(Proof::Refl(zero.clone())),
    };
    let call = Spanned::bare(ResolvedExpr::Call(
        ResolvedCallee::Fn(FnId(0)),
        crate::ast::shared::vec(vec![var("a")]),
    ));
    let def = |returns_bool: bool| super::Def {
        fn_id: FnId(0),
        name: "__fn_0".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::Int],
        ret: if returns_bool {
            crate::ast::Type::Bool
        } else {
            crate::ast::Type::Int
        },
        lets: Vec::new(),
        body: term::boolean(true),
    };
    let s = script(zero.clone(), zero.clone(), split(var("a")));
    assert!(kernel(&s).is_err(), "an Int split on");
    let lt = term::binop(BinOp::Lt, var("a"), zero.clone());
    assert!(kernel(&script(zero.clone(), zero.clone(), split(lt))).is_ok());
    for (defs, accepted) in [
        (vec![], false),
        (vec![def(false)], false),
        (vec![def(true)], true),
    ] {
        let mut s = script(zero.clone(), zero.clone(), split(call.clone()));
        s.defs = defs;
        assert_eq!(kernel(&s).is_ok(), accepted, "{:?}", kernel(&s));
    }
}

/// `List.concat(xs, []) = xs` by induction on `xs`, a given of list type:
/// the kernel accepts it, and refuses it when `xs` is not declared a list,
/// when the hypothesis is used in the empty-list case, and when the cell's
/// two names are the same. A `when` that mentions `xs` is out of scope
/// unless it is carried, and a carried one must be proved at the tail
/// before the hypothesis holds: the kernel refuses the hypothesis without
/// that proof, or with the `when` at the cell as its proof.
#[test]
fn the_kernel_inducts_on_a_list_given_and_refuses_mutations() {
    let concat = |a: super::Term, b: super::Term| term::builtin("List.concat", vec![a, b], None);
    let cell = |h: &str, t: &str| term::builtin("List.prepend", vec![var(h), var(t)], None);
    let rule = |rule: WallRule, subst: Vec<(&str, super::Term)>| Proof::Rule {
        rule,
        subst: subst.into_iter().map(|(k, v)| (k.to_string(), v)).collect(),
        premises: Vec::new(),
    };
    let proof = |nil: Proof, head: &str, tail: &str| Proof::InductList {
        on: var("xs"),
        var: "xs".into(),
        carried: Vec::new(),
        lhs: concat(var("xs"), term::nil()),
        rhs: var("xs"),
        nil: Box::new(nil),
        head: head.into(),
        tail: tail.into(),
        general: Vec::new(),
        ihs: vec![super::IhAt {
            name: "ih".into(),
            at: Vec::new(),
            carry: Vec::new(),
        }],
        cons: Box::new(Proof::Trans {
            terms: vec![
                concat(cell(head, tail), term::nil()),
                term::builtin(
                    "List.prepend",
                    vec![var(head), concat(var(tail), term::nil())],
                    None,
                ),
                cell(head, tail),
            ],
            steps: vec![
                rule(
                    WallRule::ConcatCons,
                    vec![("x", var(head)), ("a", var(tail)), ("b", term::nil())],
                ),
                Proof::Congr {
                    ctx: term::builtin("List.prepend", vec![var(head), term::hole()], None),
                    inner: Box::new(Proof::Hyp("ih".into())),
                },
            ],
        }),
    };
    let base = || rule(WallRule::ConcatNil, vec![("b", term::nil())]);
    let mut good = script(
        concat(var("xs"), term::nil()),
        var("xs"),
        proof(base(), "h", "t"),
    );
    let ints = crate::ast::Type::List(Box::new(crate::ast::Type::Int));
    good.obligation.givens = vec!["xs".into()];
    good.obligation.types = vec![("xs".into(), ints)];
    assert_eq!(kernel(&good), Ok(()));
    let untyped = typed(good.clone(), crate::ast::Type::Int);
    let mut ih_in_base = good.clone();
    ih_in_base.proof = proof(Proof::Hyp("ih".into()), "h", "t");
    let mut same_names = good.clone();
    same_names.proof = proof(base(), "t", "t");
    let mut when_mentions = good.clone();
    when_mentions.obligation.premise = Some(term::binop(BinOp::Eq, var("xs"), var("xs")));
    assert_eq!(kernel(&when_mentions), Ok(()));
    let carrying = |carry: Vec<Proof>| {
        let mut s = when_mentions.clone();
        if let Proof::InductList { carried, ihs, .. } = &mut s.proof {
            *carried = vec!["when".into()];
            ihs[0].carry = carry;
        }
        s
    };
    for (kind, s) in [
        ("not a list", untyped),
        ("hypothesis in the base case", ih_in_base),
        ("one name twice", same_names),
        (
            "a carried when not proved at the tail",
            carrying(Vec::new()),
        ),
        (
            "a carried when proved by itself at the cell",
            carrying(vec![Proof::Hyp("when".into())]),
        ),
    ] {
        assert!(kernel(&s).is_err(), "{kind}: the kernel accepted");
    }
}

/// Every builtin fact proves its own statement in the kernel, and a
/// citation is refused when it states the fact differently from the proof
/// it carries.
#[test]
fn every_builtin_fact_checks_and_a_misstated_citation_is_refused() {
    for fact in super::facts::all() {
        assert!(super::facts::is_fact_name(fact.key), "{}", fact.key);
        assert_eq!(
            crate::proof_kernel::verdict(&serialise(&fact.script, &BuiltinsOnly).unwrap()),
            Ok(fact.key.to_string())
        );
        let ob = &fact.script.obligation;
        let cite = Proof::Law {
            law: fact.key.into(),
            subst: ob.givens.iter().map(|g| (g.clone(), var(g))).collect(),
            premise: ob
                .premise
                .as_ref()
                .map(|_| Box::new(Proof::Hyp("when".into()))),
        };
        let mut citing = script(ob.lhs.clone(), ob.rhs.clone(), cite);
        citing.obligation.givens = ob.givens.clone();
        citing.obligation.types = ob
            .types
            .iter()
            .map(|(g, t)| (g.clone(), ground(t)))
            .collect();
        citing.obligation.premise = ob.premise.clone();
        citing.laws.push(fact.law_ref());
        assert_eq!(kernel(&citing), Ok(()), "{}", fact.key);
        let mut misstated = citing.clone();
        misstated.laws[0].rhs = misstated.laws[0].lhs.clone();
        misstated.obligation.rhs = misstated.obligation.lhs.clone();
        assert!(kernel(&misstated).is_err(), "{}", fact.key);
    }
}

/// Two closed lists compute equal only when they are the same list.
#[test]
fn compute_compares_whole_lists() {
    let l = |vs: &[i64]| term::list(vs.iter().map(|v| term::int(&(*v).into())).collect());
    let take = term::builtin("List.take", vec![l(&[1, 2, 3]), term::int(&2.into())], None);
    let s = |rhs: super::Term| {
        script(
            take.clone(),
            rhs.clone(),
            Proof::Compute {
                lhs: take.clone(),
                rhs,
            },
        )
    };
    assert_eq!(kernel(&s(l(&[1, 2]))), Ok(()));
    assert!(kernel(&s(l(&[1, 3]))).is_err());
}

/// `docs/builtin-facts.md` is generated from the registry.
#[test]
fn the_builtin_facts_page_is_generated_from_the_registry() {
    assert_eq!(
        super::facts::markdown(""),
        include_str!("../../../docs/builtin-facts.md"),
        "run `aver facts --markdown > docs/builtin-facts.md`"
    );
}

/// The two arithmetic steps: an honest `ring` and `linear` step is
/// accepted, and each way of getting the arithmetic wrong is refused by the
/// kernel written in Aver.
#[test]
fn the_kernel_refuses_wrong_ring_and_linear_steps() {
    let i = |n: i64| term::int(&n.into());
    let (a, b) = (|| var("a"), || var("b"));
    let mul = |x: super::Term, y: super::Term| term::binop(BinOp::Mul, x, y);
    let sub = |x: super::Term, y: super::Term| term::binop(BinOp::Sub, x, y);
    // (a + b) * (a + b) = a*a + 2*a*b + b*b.
    let square = mul(add(a(), b()), add(a(), b()));
    let expanded = |k: i64| add(add(mul(a(), a()), mul(mul(i(k), a()), b())), mul(b(), b()));
    let ring = |lhs: super::Term, rhs: super::Term, claim: super::Term| {
        script(square.clone(), claim, Proof::Ring { lhs, rhs })
    };
    assert_eq!(
        kernel(&ring(square.clone(), expanded(2), expanded(2))),
        Ok(())
    );
    let a_minus_b = sub(a(), b());
    let b_minus_a = sub(b(), a());
    let mut swapped = script(
        a_minus_b.clone(),
        b_minus_a.clone(),
        Proof::Ring {
            lhs: a_minus_b,
            rhs: b_minus_a,
        },
    );
    swapped.obligation.givens = vec!["a".into(), "b".into()];
    for (kind, s) in [
        (
            "a wrong normal form",
            ring(square.clone(), expanded(3), expanded(3)),
        ),
        ("two different polynomials", swapped),
    ] {
        assert!(kernel(&s).is_err(), "{kind}: the kernel accepted");
    }
    // `when a >= 1`, so `a > 0` is true: the opposite (`a <= 0`) and the
    // hypothesis add up to `-1 >= 0`.
    let goal = term::binop(BinOp::Gt, a(), i(0));
    let linear = |premise: super::Term, hyps: Vec<&str>, weights: Vec<i64>| {
        let mut s = script(
            goal.clone(),
            term::boolean(true),
            Proof::Linear {
                goal: goal.clone(),
                value: true,
                hyps: hyps.into_iter().map(String::from).collect(),
                weights: weights.into_iter().map(Into::into).collect(),
                cuts: Vec::new(),
            },
        );
        s.obligation.premise = Some(premise);
        s
    };
    let at_least = |k: i64| term::binop(BinOp::Gte, a(), i(k));
    assert_eq!(
        kernel(&linear(at_least(1), vec!["when"], vec![1, 1])),
        Ok(())
    );
    for (kind, s) in [
        (
            "a weight that leaves a variable",
            linear(at_least(1), vec!["when"], vec![1, 2]),
        ),
        (
            "a negative weight",
            linear(at_least(1), vec!["when"], vec![1, -1]),
        ),
        (
            "a weight on a name that is no hypothesis",
            linear(at_least(1), vec!["h_nope"], vec![1, 1]),
        ),
        (
            "fewer weights than facts",
            linear(at_least(1), vec!["when"], vec![1]),
        ),
        (
            "a sum whose constant is not negative",
            linear(at_least(0), vec!["when"], vec![1, 1]),
        ),
        (
            "a hypothesis that is not an Int comparison",
            linear(
                term::bool_and(at_least(1), term::boolean(true)),
                vec!["when"],
                vec![1, 1],
            ),
        ),
    ] {
        assert!(kernel(&s).is_err(), "{kind}: the kernel accepted");
    }
}

/// A linear step over the integers: `2 * a >= 1` gives `a >= 1` once the
/// sum is divided by 2 and its constant rounded down (a cut), so `2 * a >= 2`
/// follows, which no weights over the rationals give (`a = 1/2`); every way
/// of getting the rounding wrong is refused by the kernel written in Aver.
#[test]
fn the_kernel_checks_the_rounded_rows_of_a_linear_step() {
    use super::linear::{Certificate, Cut};
    let i = |n: i64| term::int(&n.into());
    let a = || var("a");
    let twice = |k: i64| term::binop(BinOp::Gte, term::binop(BinOp::Mul, i(2), a()), i(k));
    let step = |k: i64, weights: Vec<i64>, cuts: Vec<(i64, Vec<i64>)>| {
        let goal = twice(k);
        let mut s = script(
            goal.clone(),
            term::boolean(true),
            Proof::Linear {
                goal,
                value: true,
                hyps: vec!["when".into()],
                weights: weights.into_iter().map(Into::into).collect(),
                cuts: cuts
                    .into_iter()
                    .map(|(d, w)| Cut {
                        divisor: d.into(),
                        weights: w.into_iter().map(Into::into).collect(),
                    })
                    .collect(),
            },
        );
        s.obligation.premise = Some(twice(1));
        s
    };
    assert_eq!(
        kernel(&step(2, vec![1, 0, 2], vec![(2, vec![0, 1])])),
        Ok(())
    );
    for (kind, s) in [
        ("no cut, over the rationals", step(2, vec![1, 1], vec![])),
        (
            "a divisor that leaves a fraction",
            step(2, vec![1, 0, 2], vec![(3, vec![0, 1])]),
        ),
        (
            "a zero divisor",
            step(2, vec![1, 0, 2], vec![(0, vec![0, 1])]),
        ),
        (
            "a negative divisor",
            step(2, vec![1, 0, 2], vec![(-2, vec![0, 1])]),
        ),
        (
            "a cut with fewer weights than rows",
            step(2, vec![1, 0, 2], vec![(2, vec![1])]),
        ),
        (
            "a cut with a negative weight",
            step(2, vec![1, 0, 2], vec![(2, vec![-1, 1])]),
        ),
        (
            "fewer final weights than rows",
            step(2, vec![1, 0], vec![(2, vec![0, 1])]),
        ),
        (
            "a claim past what the rounding gives",
            step(3, vec![1, 0, 2], vec![(2, vec![0, 1])]),
        ),
    ] {
        assert!(kernel(&s).is_err(), "{kind}: the kernel accepted");
    }
    // The producer finds the cut, and checks what it finds the same way.
    let mut atoms = Vec::new();
    let facts = [
        super::linear::as_nonneg(&twice(2), false, &mut atoms).unwrap(),
        super::linear::as_nonneg(&twice(1), true, &mut atoms).unwrap(),
    ];
    assert!(super::linear::certificate(&facts).is_none());
    let found = super::linear::integer_certificate(&facts).expect("a certificate over ℤ");
    assert!(super::linear::checks(&facts, &found));
    let wrong = Certificate {
        weights: found.weights.clone(),
        cuts: found
            .cuts
            .iter()
            .map(|c| Cut {
                divisor: c.divisor.clone() + 1,
                weights: c.weights.clone(),
            })
            .collect(),
    };
    assert!(!super::linear::checks(&facts, &wrong));
}

/// The bits rules: each instance proves its conclusion when its premise,
/// that the literals are a power of two and one less, computes; any other
/// literal is refused.
#[test]
fn the_kernel_reads_masks_and_shifts_only_at_powers_of_two() {
    let i = |n: i64| term::int(&n.into());
    let a = || var("a");
    let rule = |rule: WallRule, values: Vec<super::Term>| {
        let subst: Vec<(String, super::Term)> = rule
            .binders()
            .iter()
            .map(|b| b.to_string())
            .zip(values)
            .collect();
        let (premises, concl) = rule.instantiate(&subst).unwrap();
        let proofs = premises
            .iter()
            .map(|e| Proof::Compute {
                lhs: e.lhs.clone(),
                rhs: term::boolean(true),
            })
            .collect();
        script(
            concl.lhs,
            concl.rhs,
            Proof::Rule {
                rule,
                subst,
                premises: proofs,
            },
        )
    };
    for s in [
        rule(WallRule::BitsNot, vec![a()]),
        rule(WallRule::BitsShl, vec![a(), i(3), i(8)]),
        rule(WallRule::BitsAndLow, vec![a(), i(31), i(32), i(5)]),
        rule(WallRule::BitsAndBit, vec![a(), i(128), i(7)]),
    ] {
        assert_eq!(
            kernel(&s),
            Ok(()),
            "{}",
            serialise(&s, &BuiltinsOnly).unwrap()
        );
    }
    for (kind, s) in [
        (
            "a shift by the wrong power",
            rule(WallRule::BitsShl, vec![a(), i(3), i(9)]),
        ),
        (
            "a shift by a negative count",
            rule(WallRule::BitsShl, vec![a(), i(-1), i(1)]),
        ),
        (
            "a low mask that is not one less than a power of two",
            rule(WallRule::BitsAndLow, vec![a(), i(30), i(31), i(5)]),
        ),
        (
            "a low mask read by the wrong power",
            rule(WallRule::BitsAndLow, vec![a(), i(31), i(32), i(6)]),
        ),
        (
            "a one-bit mask that is not a power of two",
            rule(WallRule::BitsAndBit, vec![a(), i(96), i(7)]),
        ),
        (
            "a mask the kernel cannot compute",
            rule(WallRule::BitsAndBit, vec![a(), var("k"), var("n")]),
        ),
    ] {
        assert!(kernel(&s).is_err(), "{kind}: the kernel accepted");
    }
}

/// A list literal with an element is that element in front of the rest,
/// and nothing else, in the kernel.
#[test]
fn the_kernel_reads_a_list_literal_as_a_cell() {
    let lit = term::list(vec![var("y"), var("z")]);
    let cell = |h: &str, t: super::Term| term::builtin("List.prepend", vec![var(h), t], None);
    let verdicts = |lhs: super::Term, rhs: super::Term, list: super::Term| {
        let mut s = script(lhs, rhs, Proof::Cell { list });
        s.obligation.givens = vec!["y".into(), "z".into()];
        kernel(&s)
    };
    let good = cell("y", term::list(vec![var("z")]));
    assert_eq!(verdicts(lit.clone(), good, lit.clone()), Ok(()));
    for (kind, verdict) in [
        (
            "the elements swapped",
            verdicts(
                lit.clone(),
                cell("z", term::list(vec![var("y")])),
                lit.clone(),
            ),
        ),
        (
            "the empty list",
            verdicts(term::nil(), term::nil(), term::nil()),
        ),
    ] {
        assert!(verdict.is_err(), "{kind}: the kernel accepted");
    }
}

/// A module-level binding opens to its value and to nothing else: the step
/// names the binding, the script carries its value, and a binding the
/// script does not carry proves nothing.
#[test]
fn a_binding_unfolds_to_the_value_the_script_carries() {
    let forty = term::int(&40.into());
    let mut s = script(
        add(var("Lib.base"), var("a")),
        add(forty.clone(), var("a")),
        Proof::Congr {
            ctx: add(term::hole(), var("a")),
            inner: Box::new(Proof::UnfoldConst {
                name: "Lib.base".into(),
            }),
        },
    );
    s.consts.push(Const {
        name: "Lib.base".into(),
        ty: crate::ast::Type::Int,
        value: forty.clone(),
    });
    assert_eq!(kernel(&s), Ok(()));
    let step = Proof::UnfoldConst {
        name: "base".into(),
    };
    assert!(claim(&step, &s, &Vec::new()).is_err());
    s.consts[0].value = term::int(&41.into());
    assert!(kernel(&s).is_err());
}

#[test]
fn a_definition_opens_its_local_bindings_in_order() {
    let def = super::Def {
        fn_id: crate::ir::identity::FnId(0),
        name: "f".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: vec![
            ("y".into(), add(var("x"), var("x"))),
            ("z".into(), add(var("y"), var("x"))),
        ],
        body: var("z"),
    };
    let outer = def.outer(&[var("a")]).unwrap();
    assert_eq!(
        term::subst(&def.body, &outer).unwrap(),
        add(add(var("a"), var("a")), var("a"))
    );
    assert!(def.outer(&[]).is_err());
}

#[test]
fn an_enum_split_needs_one_case_per_value_of_a_finite_given() {
    let claim = term::binop(BinOp::Eq, var("b"), var("b"));
    let case = |v: bool| Proof::Compute {
        lhs: term::binop(BinOp::Eq, term::boolean(v), term::boolean(v)),
        rhs: term::boolean(true),
    };
    let split = |cases: Vec<Proof>| Proof::Enum {
        var: "b".into(),
        lhs: claim.clone(),
        rhs: term::boolean(true),
        cases,
    };
    let mut s = script(
        claim.clone(),
        term::boolean(true),
        split(vec![case(false), case(true)]),
    );
    s.obligation.givens = vec!["b".into()];
    s.obligation.types = vec![("b".into(), crate::ast::Type::Bool)];
    assert!(kernel(&s).is_ok());
    s.proof = split(vec![case(false)]);
    assert!(kernel(&s).is_err());
    s.proof = split(vec![case(true), case(false)]);
    assert!(kernel(&s).is_err());
    s.proof = split(vec![case(false), case(true)]);
    s.obligation.types = vec![("b".into(), crate::ast::Type::Int)];
    assert!(kernel(&s).is_err());
}

#[test]
fn a_catch_all_arm_binds_the_value_it_is_chosen_for() {
    use crate::ast::Literal;
    let arm = |pattern, body| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let arms = vec![
        arm(
            ResolvedPattern::Literal(Literal::Int(0)),
            term::int(&0.into()),
        ),
        arm(ResolvedPattern::Ident("n".into()), var("n")),
    ];
    let five = term::int(&5.into());
    let (premise, body) =
        super::claim::arm_equation(&var("c"), &arms, 2, &[], std::slice::from_ref(&five)).unwrap();
    assert_eq!(premise, Eqn::new(var("c"), five.clone()));
    assert_eq!(body, five);
}

#[test]
fn a_recursive_definition_opens_only_when_it_recurses_on_a_part_of_its_match() {
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let call = |args: Vec<super::Term>| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(FnId(7)),
            crate::ast::shared::vec(args),
        ))
    };
    let arm = |pattern, body| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let def = |tail_call: super::Term| super::Def {
        fn_id: FnId(7),
        name: "f".into(),
        params: vec!["xs".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("xs")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, term::int(&0.into())),
                arm(ResolvedPattern::Cons("h".into(), "t".into()), tail_call),
            ]),
        }),
    };
    let on_tail = def(call(vec![var("t")]));
    assert_eq!(
        super::induct::recursion(&on_tail, &[]),
        Ok(Some(super::induct::Recursion { at: 0, guard: None }))
    );
    let on_itself = def(call(vec![var("xs")]));
    assert!(super::induct::recursion(&on_itself, &[]).is_err());
    // `List.drop` of a part is never longer than the part, whatever the
    // count: a descent, and an induction along it goes by length.
    let drop = |l: super::Term, n: super::Term| super::term::builtin("List.drop", vec![l, n], None);
    let skipping = def(call(vec![drop(
        drop(var("t"), var("h")),
        term::int(&(-1).into()),
    )]));
    assert_eq!(
        super::induct::recursion(&skipping, &[]),
        Ok(Some(super::induct::Recursion { at: 0, guard: None }))
    );
    assert!(super::induct::drops(&skipping, &[]));
    assert!(!super::induct::drops(&on_tail, &[]));
    // Dropping from the whole value, or taking from a part, is refused.
    let from_whole = def(call(vec![drop(var("xs"), term::int(&1.into()))]));
    assert!(super::induct::recursion(&from_whole, &[]).is_err());
    let taking = def(call(vec![super::term::builtin(
        "List.take",
        vec![var("t"), term::int(&1.into())],
        None,
    )]));
    assert!(super::induct::recursion(&taking, &[]).is_err());
}

/// A match on something else may come first (`match hasParam(l)` then
/// `true -> match l`): the recursion is the inner match's when exactly one
/// arm recurses, binds no name and is a match on a parameter whose calls
/// pass a part of it. The subject and the other arms make no call.
#[test]
fn a_recursion_may_match_a_parameter_inside_the_one_recursing_arm_of_another_match() {
    use crate::ast::Literal;
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let call = |args: Vec<super::Term>| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(FnId(7)),
            crate::ast::shared::vec(args),
        ))
    };
    let big = |t: super::Term| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(FnId(8)),
            crate::ast::shared::vec(vec![t]),
        ))
    };
    let arm = |pattern, body| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let on_xs = |tail_call: super::Term| {
        Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("xs")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, term::int(&0.into())),
                arm(ResolvedPattern::Cons("h".into(), "t".into()), tail_call),
            ]),
        })
    };
    let def = |subject: super::Term, arms: Vec<ResolvedMatchArm>| super::Def {
        fn_id: FnId(7),
        name: "f".into(),
        params: vec!["xs".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(subject),
            arms: crate::ast::shared::vec(arms),
        }),
    };
    let lit = |b| ResolvedPattern::Literal(Literal::Bool(b));
    let guarded = def(
        big(var("xs")),
        vec![
            arm(lit(false), var("xs")),
            arm(lit(true), on_xs(call(vec![var("t")]))),
        ],
    );
    assert_eq!(
        super::induct::recursion(&guarded, &[]),
        Ok(Some(super::induct::Recursion { at: 0, guard: None }))
    );
    let arms = super::induct::recursion_arms(&guarded, &[]).expect("inner arms");
    assert_eq!(arms.len(), 2);
    assert!(matches!(arms[1].pattern, ResolvedPattern::Cons(..)));
    // The inner match still has to pass a part.
    let whole = def(
        big(var("xs")),
        vec![
            arm(lit(false), var("xs")),
            arm(lit(true), on_xs(call(vec![var("xs")]))),
        ],
    );
    assert!(super::induct::recursion(&whole, &[]).is_err());
    // A call in the subject, in a second arm, or outside a match on a
    // parameter is refused.
    let in_subject = def(big(call(vec![var("xs")])), vec![arm(lit(true), var("xs"))]);
    assert!(super::induct::recursion(&in_subject, &[]).is_err());
    let twice = def(
        big(var("xs")),
        vec![
            arm(lit(false), on_xs(call(vec![var("t")]))),
            arm(lit(true), on_xs(call(vec![var("t")]))),
        ],
    );
    assert!(super::induct::recursion(&twice, &[]).is_err());
    let bare = def(
        big(var("xs")),
        vec![
            arm(lit(false), var("xs")),
            arm(lit(true), call(vec![var("xs")])),
        ],
    );
    assert!(super::induct::recursion(&bare, &[]).is_err());
    // An arm that binds a name would let a call read it.
    let binding = def(
        big(var("xs")),
        vec![arm(
            ResolvedPattern::Ident("b".into()),
            on_xs(call(vec![var("t")])),
        )],
    );
    assert!(super::induct::recursion(&binding, &[]).is_err());
}

#[test]
fn a_recursion_through_a_helper_is_checked_as_if_the_helper_stood_in_the_arm() {
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let call = |id: u32, args: Vec<super::Term>| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(FnId(id)),
            crate::ast::shared::vec(args),
        ))
    };
    let arm = |pattern, body| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    // f(xs) = match xs { [] -> 0, [h, ..t] -> g(h, t) }
    let f = super::Def {
        fn_id: FnId(1),
        name: "f".into(),
        params: vec!["xs".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("xs")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, term::int(&0.into())),
                arm(
                    ResolvedPattern::Cons("h".into(), "t".into()),
                    call(2, vec![var("h"), var("t")]),
                ),
            ]),
        }),
    };
    // g(first, rest) = <back>
    let g = |back: super::Term| super::Def {
        fn_id: FnId(2),
        name: "g".into(),
        params: vec!["first".into(), "rest".into()],
        param_types: vec![crate::ast::Type::Int; 2],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: back,
    };
    let helper = g(call(1, vec![var("rest")]));
    let ds = [f.clone(), helper.clone()];
    let calls = super::induct::self_calls(&f.body, FnId(1), &ds).unwrap();
    assert_eq!(calls.len(), 1);
    assert_eq!(term::canon(&calls[0].0[0]), var("t"));
    assert_eq!(
        calls[0].1,
        vec![String::new(), "h".to_string(), "t".to_string()]
    );
    assert_eq!(
        super::induct::recursion(&f, &ds),
        Ok(Some(super::induct::Recursion { at: 0, guard: None }))
    );
    assert!(super::induct::rooted(&helper, &ds));
    // Without the helper's definition f does not call itself.
    assert_eq!(super::induct::recursion(&f, &[]), Ok(None));
    // A helper that reaches itself without f is refused.
    let looping = g(call(2, vec![var("first"), call(1, vec![var("rest")])]));
    assert!(super::induct::recursion(&f, &[f.clone(), looping.clone()]).is_err());
    assert!(!super::induct::rooted(
        &looping,
        &[f.clone(), looping.clone()]
    ));
    // So is one that calls f back on the whole list.
    let whole = g(call(1, vec![term::list(vec![var("first")])]));
    assert!(super::induct::recursion(&f, &[f.clone(), whole]).is_err());
    // And one that rebinds the name it passes back.
    let rebinding = g(Spanned::bare(ResolvedExpr::Match {
        subject: crate::ast::Shared::new(var("first")),
        arms: crate::ast::shared::vec(vec![arm(
            ResolvedPattern::Ident("t".into()),
            call(1, vec![var("t")]),
        )]),
    }));
    assert!(super::induct::recursion(&f, &[f.clone(), rebinding]).is_err());
    // A capture is refused, not renamed.
    let capturing = g(Spanned::bare(ResolvedExpr::Match {
        subject: crate::ast::Shared::new(var("first")),
        arms: crate::ast::shared::vec(vec![arm(
            ResolvedPattern::Ident("t".into()),
            call(1, vec![var("rest")]),
        )]),
    }));
    assert!(super::induct::recursion(&f, &[f.clone(), capturing]).is_err());
    // A helper's local bindings are substituted before its calls are read:
    // `r = List.drop(rest, first)` then `f(r)` descends.
    let with_lets = |value: super::Term, back: super::Term| super::Def {
        lets: vec![("r".into(), value)],
        ..g(back)
    };
    let dropping = with_lets(
        super::term::builtin("List.drop", vec![var("rest"), var("first")], None),
        call(1, vec![var("r")]),
    );
    let ds = [f.clone(), dropping];
    assert_eq!(
        super::induct::recursion(&f, &ds),
        Ok(Some(super::induct::Recursion { at: 0, guard: None }))
    );
    assert!(super::induct::drops(&f, &ds));
    // A binding that grows the list is no descent.
    let growing = with_lets(
        super::term::builtin("List.prepend", vec![var("first"), var("rest")], None),
        call(1, vec![var("r")]),
    );
    assert!(super::induct::recursion(&f, &[f.clone(), growing]).is_err());
    // A binding that calls f is refused, whatever the body does with it.
    let calling = with_lets(call(1, vec![var("rest")]), term::int(&0.into()));
    assert_eq!(
        super::induct::recursion(&f, &[f.clone(), calling]),
        Err("f recurses from a local binding of g".into())
    );
}

#[test]
fn closed_lists_compute_with_aver_slice_semantics() {
    let list = |xs: &[i64]| {
        Spanned::bare(ResolvedExpr::List(
            xs.iter().map(|x| term::int(&(*x).into())).collect(),
        ))
    };
    let take = term::builtin(
        "List.take",
        vec![list(&[1, 2, 3]), term::int(&(-1).into())],
        None,
    );
    assert_eq!(term::eval_closed(&take), Some(list(&[])));
    let len = term::builtin("List.len", vec![list(&[4, 5])], None);
    assert_eq!(term::eval_closed(&len), Some(term::int(&2.into())));
    let cons = term::builtin("List.prepend", vec![term::int(&1.into()), list(&[2])], None);
    assert_eq!(term::eval_closed(&cons), Some(list(&[1, 2])));
    let open = term::builtin("List.len", vec![var("xs")], None);
    assert_eq!(term::eval_closed(&open), None);
}

#[test]
fn the_ring_step_compares_polynomials_and_leaves_text_joining_alone() {
    use crate::ast::Type;
    let mul = |a, b| term::binop(BinOp::Mul, a, b);
    let two = || term::int(&2.into());
    // (a + b) * (a + b) = a*a + 2*a*b + b*b
    let lhs = mul(add(var("a"), var("b")), add(var("a"), var("b")));
    let rhs = add(
        add(mul(var("a"), var("a")), mul(mul(two(), var("a")), var("b"))),
        mul(var("b"), var("b")),
    );
    assert!(super::ring::same_polynomial(&lhs, &rhs));
    assert!(!super::ring::same_polynomial(
        &lhs,
        &mul(var("a"), var("b"))
    ));
    let join = |x: super::Term, y: super::Term| {
        let t = Spanned::bare(ResolvedExpr::BinOp(
            BinOp::Add,
            crate::ast::Shared::new(x),
            crate::ast::Shared::new(y),
        ));
        t.set_ty(Type::Str);
        t
    };
    assert!(!super::ring::same_polynomial(
        &join(var("s"), var("t")),
        &join(var("t"), var("s"))
    ));
}

#[test]
fn a_linear_certificate_needs_nonnegative_weights_that_reach_a_negative_constant() {
    use super::linear;
    let gt = |a, b| term::binop(BinOp::Gt, a, b);
    let one = || term::int(&1.into());
    let zero = || term::int(&0.into());
    let mut atoms = Vec::new();
    // x > 0 and not (x + 1 > 1) contradict each other.
    let facts = vec![
        linear::as_nonneg(&gt(var("x"), zero()), true, &mut atoms).unwrap(),
        linear::as_nonneg(&gt(add(var("x"), one()), one()), false, &mut atoms).unwrap(),
    ];
    let w = linear::certificate(&facts).expect("a certificate");
    assert!(linear::contradicts(&linear::combine(&facts, &w).unwrap()));
    assert!(linear::combine(&facts, &[1.into(), (-1).into()]).is_none());
    let alone = vec![facts[0].clone()];
    assert!(linear::certificate(&alone).is_none());
}

/// A chain of equalities, each two facts `p >= 0` and `-p >= 0`, is
/// substituted away before elimination pairs bounds: eight digits of a
/// value read back, where pairing every bound with every other would pass
/// the row limit. The weights found still add up to a contradiction.
#[test]
fn a_linear_certificate_substitutes_equalities_away() {
    use super::linear;
    let lit = |n: i64| term::int(&n.into());
    let cmp = |op, a, b| term::binop(op, a, b);
    let mul = |a, k: i64| term::binop(BinOp::Mul, a, lit(k));
    let mut atoms = Vec::new();
    let mut facts = Vec::new();
    // v = q1 * 256 + d0, q1 = q2 * 256 + d1, ..., with 0 <= d < 256,
    // 0 <= v < 256^8 and 0 <= q8 < 1.
    let digits = 8;
    let q = |i: usize| {
        if i == 0 {
            var("v")
        } else {
            var(&format!("q{i}"))
        }
    };
    let d = |i: usize| var(&format!("d{i}"));
    for i in 0..digits {
        let whole = add(mul(q(i + 1), 256), d(i));
        for op in [BinOp::Lte, BinOp::Gte] {
            facts.push(linear::as_nonneg(&cmp(op, whole.clone(), q(i)), true, &mut atoms).unwrap());
        }
        facts.push(linear::as_nonneg(&cmp(BinOp::Lte, lit(0), d(i)), true, &mut atoms).unwrap());
        facts.push(linear::as_nonneg(&cmp(BinOp::Lt, d(i), lit(256)), true, &mut atoms).unwrap());
    }
    facts.push(linear::as_nonneg(&cmp(BinOp::Lte, lit(0), q(digits)), true, &mut atoms).unwrap());
    facts.push(linear::as_nonneg(&cmp(BinOp::Lt, q(digits), lit(1)), true, &mut atoms).unwrap());
    // The digits read back: not (sum <= v).
    let mut sum = d(digits - 1);
    for i in (0..digits - 1).rev() {
        sum = add(mul(sum, 256), d(i));
    }
    facts.insert(
        0,
        linear::as_nonneg(&cmp(BinOp::Lte, sum, q(0)), false, &mut atoms).unwrap(),
    );
    let w = linear::certificate(&facts).expect("a certificate");
    assert!(linear::contradicts(&linear::combine(&facts, &w).unwrap()));
    // Without `0 <= q8` the digits may add up to more than `v`.
    let mut open = facts.clone();
    open.remove(open.len() - 2);
    assert!(linear::certificate(&open).is_none());
}

/// The name of a step's constructor. The match has no catch-all, so a new
/// constructor does not compile until it is named here, and
/// [`every_step_constructor_is_accepted_and_refused_by_the_kernel`] then
/// fails until it has an accepted and a refused sample.
fn constructor(p: &Proof) -> &'static str {
    match p {
        Proof::Refl(_) => "refl",
        Proof::Symm(_) => "symm",
        Proof::Trans { .. } => "trans",
        Proof::Congr { .. } => "congr",
        Proof::Unfold { .. } => "unfold",
        Proof::UnfoldConst { .. } => "const",
        Proof::Arm { .. } => "arm",
        Proof::Proj { .. } => "proj",
        Proof::Cell { .. } => "cell",
        Proof::Hyp(_) => "hyp",
        Proof::Rule { .. } => "rule",
        Proof::Law { .. } => "law",
        Proof::Compute { .. } => "compute",
        Proof::Cases { .. } => "cases",
        Proof::Split { .. } => "split",
        Proof::Have { .. } => "have",
        Proof::Absurd { .. } => "absurd",
        Proof::Induct { .. } => "induct",
        Proof::InductList { .. } => "listinduct",
        Proof::ListCases { .. } => "listcases",
        Proof::InductLength {
            structural: false, ..
        } => "leninduct",
        Proof::InductLength {
            structural: true, ..
        } => "sizeinduct",
        Proof::Subterm { .. } => "subterm",
        Proof::Linear { .. } => "linear",
        Proof::Ring { .. } => "ring",
        Proof::Enum { .. } => "enum",
        Proof::Joint { .. } => "joint",
        Proof::Measure { .. } => "measure",
    }
}

const CONSTRUCTORS: [&str; 26] = [
    "have",
    "refl",
    "symm",
    "trans",
    "congr",
    "unfold",
    "const",
    "arm",
    "proj",
    "cell",
    "hyp",
    "rule",
    "law",
    "compute",
    "cases",
    "split",
    "absurd",
    "induct",
    "listinduct",
    "listcases",
    "leninduct",
    "sizeinduct",
    "subterm",
    "linear",
    "ring",
    "enum",
];

/// For every constructor, one script whose proof is that constructor and
/// that the kernel accepts, and the same script changed so that the step
/// no longer proves the claim, which the kernel refuses. The kernel is the
/// one checker of step proofs in the compiler; this is the table a new
/// constructor has to join.
#[test]
fn every_step_constructor_is_accepted_and_refused_by_the_kernel() {
    use crate::ast::Literal;
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let (a, b) = (|| var("a"), || var("b"));
    let i = |n: i64| term::int(&n.into());
    // `bool.beq.symm`, which reads `==` with its sides swapped.
    let beq = |x: super::Term, y: super::Term| term::binop(BinOp::Eq, x, y);
    let comm = |x: super::Term, y: super::Term| Proof::Rule {
        rule: WallRule::BeqSymm,
        subst: vec![("a".into(), x), ("b".into(), y)],
        premises: Vec::new(),
    };
    let with_premise = |mut s: Script, p: super::Term| {
        s.obligation.premise = Some(p);
        s
    };
    let arm = |pattern, body| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let positive = || term::binop(BinOp::Gt, a(), i(0));

    // f(x) = x + x
    let f = FnId(3);
    let call_f = |x: super::Term| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(f),
            crate::ast::shared::vec(vec![x]),
        ))
    };
    let def_f = super::Def {
        fn_id: f,
        name: "__fn_3".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: add(var("x"), var("x")),
    };
    let unfold = |claim: super::Term| {
        let mut s = script(
            call_f(a()),
            claim,
            Proof::Unfold {
                fn_id: f,
                arm: 0,
                args: vec![a()],
                binders: Vec::new(),
                premise: None,
            },
        );
        s.defs.push(def_f.clone());
        s
    };

    // g(xs) = match xs { [] -> 0, [h, ..t] -> g(t) }, so g(xs) = 0.
    let g = FnId(4);
    let call_g = |x: super::Term| {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(g),
            crate::ast::shared::vec(vec![x]),
        ))
    };
    let cell = |h: &str, t: &str| term::builtin("List.prepend", vec![var(h), var(t)], None);
    let def_g = super::Def {
        fn_id: g,
        name: "__fn_4".into(),
        params: vec!["xs".into()],
        param_types: vec![crate::ast::Type::List(Box::new(crate::ast::Type::Int))],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("xs")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, i(0)),
                arm(
                    ResolvedPattern::Cons("h".into(), "t".into()),
                    call_g(var("t")),
                ),
            ]),
        }),
    };
    let induct = |claim: i64| {
        let open = |arm: u32, at: super::Term, binders: Vec<super::Term>| Proof::Unfold {
            fn_id: g,
            arm,
            args: vec![at.clone()],
            binders,
            premise: Some(Box::new(Proof::Refl(at))),
        };
        let mut s = script(
            call_g(var("xs")),
            i(claim),
            Proof::Induct {
                fn_id: g,
                args: vec![var("xs")],
                lhs: call_g(var("xs")),
                rhs: i(claim),
                carried: Vec::new(),
                cases: vec![
                    super::InductCase {
                        binders: Vec::new(),
                        ihs: Vec::new(),
                        carry: Vec::new(),
                        more: Vec::new(),
                        proof: open(1, term::nil(), Vec::new()),
                    },
                    super::InductCase {
                        binders: vec!["h".into(), "t".into()],
                        ihs: vec!["ih".into()],
                        carry: vec![Vec::new()],
                        more: Vec::new(),
                        proof: Proof::Trans {
                            terms: vec![call_g(cell("h", "t")), call_g(var("t")), i(claim)],
                            steps: vec![
                                open(2, cell("h", "t"), vec![var("h"), var("t")]),
                                Proof::Hyp("ih".into()),
                            ],
                        },
                    },
                ],
            },
        );
        s.obligation.givens = vec!["xs".into()];
        s.defs.push(def_g.clone());
        s
    };

    let choose = Spanned::bare(ResolvedExpr::Match {
        subject: crate::ast::Shared::new(term::boolean(true)),
        arms: crate::ast::shared::vec(vec![
            arm(ResolvedPattern::Literal(Literal::Bool(true)), a()),
            arm(ResolvedPattern::Literal(Literal::Bool(false)), b()),
        ]),
    });
    let pick = |k: u32| {
        script(
            choose.clone(),
            if k == 1 { a() } else { b() },
            Proof::Arm {
                term: choose.clone(),
                arm: k,
                binders: Vec::new(),
                premise: Box::new(Proof::Refl(term::boolean(true))),
            },
        )
    };

    let record = Spanned::bare(ResolvedExpr::Attr(
        crate::ast::Shared::new(Spanned::bare(ResolvedExpr::RecordCreate {
            type_id: None,
            type_name: "P".into(),
            fields: crate::ast::shared::vec(vec![("x".into(), a())]),
        })),
        "x".into(),
    ));
    let proj = |claim: super::Term| {
        let mut s = script(
            record.clone(),
            claim,
            Proof::Proj {
                term: record.clone(),
            },
        );
        s.decls.recs = vec![super::RecDecl {
            name: "P".into(),
            eq: true,
            fields: vec![("x".into(), crate::ast::Type::Int)],
        }];
        s
    };

    let lit = term::list(vec![a(), b()]);
    let as_cell = |h: super::Term, t: super::Term| term::builtin("List.prepend", vec![h, t], None);

    let based = |value: super::Term| {
        let mut s = script(
            var("Lib.base"),
            value,
            Proof::UnfoldConst {
                name: "Lib.base".into(),
            },
        );
        s.consts.push(Const {
            name: "Lib.base".into(),
            ty: crate::ast::Type::Int,
            value: i(40),
        });
        s
    };

    let fact = &super::facts::all()[0];
    let cite = |misstate: bool| {
        let ob = &fact.script.obligation;
        let mut s = script(
            ob.lhs.clone(),
            ob.rhs.clone(),
            Proof::Law {
                law: fact.key.into(),
                subst: ob.givens.iter().map(|g| (g.clone(), var(g))).collect(),
                premise: ob
                    .premise
                    .as_ref()
                    .map(|_| Box::new(Proof::Hyp("when".into()))),
            },
        );
        s.obligation.givens = ob.givens.clone();
        s.obligation.types = ob
            .types
            .iter()
            .map(|(g, t)| (g.clone(), ground(t)))
            .collect();
        s.obligation.premise = ob.premise.clone();
        s.laws.push(fact.law_ref());
        if misstate {
            s.laws[0].rhs = s.laws[0].lhs.clone();
            s.obligation.rhs = s.obligation.lhs.clone();
        }
        s
    };

    let split = |if_false: Proof| {
        script(
            a(),
            a(),
            Proof::Cases {
                on: positive(),
                hyp: "h".into(),
                if_true: Box::new(Proof::Refl(a())),
                if_false: Box::new(if_false),
            },
        )
    };

    let absurd = |premise: bool| {
        with_premise(
            script(
                a(),
                b(),
                Proof::Absurd {
                    contradiction: Box::new(Proof::Hyp("when".into())),
                    lhs: a(),
                    rhs: b(),
                },
            ),
            term::boolean(premise),
        )
    };

    let enum_split = |cases: Vec<bool>| {
        let claim = term::binop(BinOp::Eq, var("c"), var("c"));
        let mut s = script(
            claim.clone(),
            term::boolean(true),
            Proof::Enum {
                var: "c".into(),
                lhs: claim,
                rhs: term::boolean(true),
                cases: cases
                    .into_iter()
                    .map(|v| Proof::Compute {
                        lhs: term::binop(BinOp::Eq, term::boolean(v), term::boolean(v)),
                        rhs: term::boolean(true),
                    })
                    .collect(),
            },
        );
        s.obligation.givens = vec!["c".into()];
        s.obligation.types = vec![("c".into(), crate::ast::Type::Bool)];
        s
    };

    let concat = |x: super::Term, y: super::Term| term::builtin("List.concat", vec![x, y], None);
    let list_induct = |nil: Proof| {
        let mut s = script(
            concat(var("xs"), term::nil()),
            var("xs"),
            Proof::InductList {
                on: var("xs"),
                var: "xs".into(),
                carried: Vec::new(),
                lhs: concat(var("xs"), term::nil()),
                rhs: var("xs"),
                nil: Box::new(nil),
                head: "h".into(),
                tail: "t".into(),
                general: Vec::new(),
                ihs: vec![super::IhAt {
                    name: "ih".into(),
                    at: Vec::new(),
                    carry: Vec::new(),
                }],
                cons: Box::new(Proof::Trans {
                    terms: vec![
                        concat(cell("h", "t"), term::nil()),
                        term::builtin(
                            "List.prepend",
                            vec![var("h"), concat(var("t"), term::nil())],
                            None,
                        ),
                        cell("h", "t"),
                    ],
                    steps: vec![
                        Proof::Rule {
                            rule: WallRule::ConcatCons,
                            subst: vec![
                                ("x".into(), var("h")),
                                ("a".into(), var("t")),
                                ("b".into(), term::nil()),
                            ],
                            premises: Vec::new(),
                        },
                        Proof::Congr {
                            ctx: term::builtin("List.prepend", vec![var("h"), term::hole()], None),
                            inner: Box::new(Proof::Hyp("ih".into())),
                        },
                    ],
                }),
            },
        );
        s.obligation.givens = vec!["xs".into()];
        s.obligation.lists = vec!["xs".into()];
        s
    };
    // xs = xs, split into [] and [h, ..t]; `cons` proves the cell case.
    let list_cases = |cons: Proof| {
        let mut s = script(
            var("xs"),
            var("xs"),
            Proof::ListCases {
                var: "xs".into(),
                lhs: var("xs"),
                rhs: var("xs"),
                nil: Box::new(Proof::Refl(term::nil())),
                head: "h".into(),
                tail: "t".into(),
                cons: Box::new(cons),
            },
        );
        s.obligation.givens = vec!["xs".into()];
        s.obligation.lists = vec!["xs".into()];
        s
    };
    // xs = xs by induction on its length; `body` proves it with the law
    // at the shorter lists in scope. The law cited at `xs` itself has only
    // the bound `List.len(xs) <= n` to prove that `xs` is shorter.
    let len_induct = |structural: bool, body: Proof| {
        let mut s = script(
            var("xs"),
            var("xs"),
            Proof::InductLength {
                structural,
                var: "xs".into(),
                lhs: var("xs"),
                rhs: var("xs"),
                carried: Vec::new(),
                general: Vec::new(),
                bound: "n".into(),
                bound_hyp: "hn".into(),
                ih: "ih".into(),
                body: Box::new(body),
            },
        );
        s.obligation.givens = vec!["xs".into()];
        s.obligation.lists = vec!["xs".into()];
        s
    };
    let at_itself = Proof::Law {
        law: "ih".into(),
        subst: vec![("xs".into(), var("xs"))],
        premise: Some(Box::new(Proof::Hyp("hn".into()))),
    };
    let subterm = |large: super::Term| {
        script(
            super::structural::order(a(), large.clone()),
            term::boolean(true),
            Proof::Subterm {
                smaller: a(),
                larger: large,
                hyps: Vec::new(),
            },
        )
    };
    let concat_nil = Proof::Rule {
        rule: WallRule::ConcatNil,
        subst: vec![("b".into(), term::nil())],
        premises: Vec::new(),
    };

    let linear = |bound: i64| {
        with_premise(
            script(
                positive(),
                term::boolean(true),
                Proof::Linear {
                    goal: positive(),
                    value: true,
                    hyps: vec!["when".into()],
                    weights: vec![1.into(), 1.into()],
                    cuts: Vec::new(),
                },
            ),
            term::binop(BinOp::Gte, a(), i(bound)),
        )
    };

    let mul = |x: super::Term, y: super::Term| term::binop(BinOp::Mul, x, y);
    let ring = |k: i64| {
        let lhs = mul(add(a(), b()), add(a(), b()));
        let rhs = add(add(mul(a(), a()), mul(mul(i(k), a()), b())), mul(b(), b()));
        script(lhs.clone(), rhs.clone(), Proof::Ring { lhs, rhs })
    };

    let eight_minus_one = term::binop(BinOp::Sub, i(8), i(1));
    let compute = |n: i64| {
        script(
            eight_minus_one.clone(),
            i(n),
            Proof::Compute {
                lhs: eight_minus_one.clone(),
                rhs: i(n),
            },
        )
    };

    // A cut whose proof must state its fact: `a > 0` from `when`, then
    // the claim from the cut.
    let have = |fact: super::Term| {
        with_premise(
            script(
                positive(),
                term::boolean(true),
                Proof::Have {
                    name: "h".into(),
                    fact,
                    proof: Box::new(Proof::Hyp("when".into())),
                    body: Box::new(Proof::Hyp("h".into())),
                },
            ),
            positive(),
        )
    };

    let samples: Vec<(Script, Script)> = vec![
        (
            script(a(), a(), Proof::Refl(a())),
            script(a(), b(), Proof::Refl(a())),
        ),
        (
            script(
                beq(b(), a()),
                beq(a(), b()),
                Proof::Symm(Box::new(comm(a(), b()))),
            ),
            script(
                beq(a(), b()),
                beq(b(), a()),
                Proof::Symm(Box::new(comm(a(), b()))),
            ),
        ),
        (
            script(
                beq(a(), b()),
                beq(b(), a()),
                Proof::Trans {
                    terms: vec![beq(a(), b()), beq(b(), a())],
                    steps: vec![comm(a(), b())],
                },
            ),
            script(
                beq(a(), b()),
                beq(a(), b()),
                Proof::Trans {
                    terms: vec![beq(a(), b()), beq(a(), b())],
                    steps: vec![comm(a(), b())],
                },
            ),
        ),
        (
            script(
                term::bool_not(beq(a(), b())),
                term::bool_not(beq(b(), a())),
                Proof::Congr {
                    ctx: term::bool_not(term::hole()),
                    inner: Box::new(comm(a(), b())),
                },
            ),
            script(
                term::bool_and(beq(a(), b()), beq(a(), b())),
                term::bool_and(beq(b(), a()), beq(b(), a())),
                Proof::Congr {
                    ctx: term::bool_and(term::hole(), term::hole()),
                    inner: Box::new(comm(a(), b())),
                },
            ),
        ),
        (unfold(add(a(), a())), unfold(a())),
        (based(i(40)), based(i(41))),
        (pick(1), pick(2)),
        (proj(a()), proj(b())),
        (
            script(
                lit.clone(),
                as_cell(a(), term::list(vec![b()])),
                Proof::Cell { list: lit.clone() },
            ),
            script(
                lit.clone(),
                as_cell(b(), term::list(vec![a()])),
                Proof::Cell { list: lit.clone() },
            ),
        ),
        (
            with_premise(
                script(positive(), term::boolean(true), Proof::Hyp("when".into())),
                positive(),
            ),
            script(positive(), term::boolean(true), Proof::Hyp("when".into())),
        ),
        (
            script(beq(a(), b()), beq(b(), a()), comm(a(), b())),
            script(beq(a(), b()), beq(a(), b()), comm(a(), b())),
        ),
        (cite(false), cite(true)),
        (compute(7), compute(6)),
        (split(Proof::Refl(a())), split(Proof::Refl(b()))),
        (have(positive()), have(term::binop(BinOp::Gt, b(), i(0)))),
        (absurd(false), absurd(true)),
        (induct(0), induct(1)),
        (
            list_induct(concat_nil.clone()),
            list_induct(Proof::Hyp("ih".into())),
        ),
        (
            list_cases(Proof::Refl(cell("h", "t"))),
            list_cases(Proof::Refl(var("xs"))),
        ),
        (
            len_induct(false, Proof::Refl(var("xs"))),
            len_induct(false, at_itself.clone()),
        ),
        (
            len_induct(true, Proof::Refl(var("xs"))),
            len_induct(true, at_itself),
        ),
        (subterm(term::list(vec![a()])), subterm(a())),
        (linear(1), linear(0)),
        (ring(2), ring(3)),
        (enum_split(vec![false, true]), enum_split(vec![false])),
        (list_split(true), list_split(false)),
    ];
    let mut seen = Vec::new();
    for (good, bad) in &samples {
        let name = constructor(&good.proof);
        assert_eq!(
            constructor(&bad.proof),
            name,
            "a sample changes its constructor"
        );
        assert_eq!(
            kernel(good),
            Ok(()),
            "{name}: the kernel refused the honest sample"
        );
        assert!(
            kernel(bad).is_err(),
            "{name}: the kernel accepted the changed sample"
        );
        seen.push(name);
    }
    for name in CONSTRUCTORS {
        assert!(seen.contains(&name), "{name}: no sample in this table");
    }
}

/// Pieces of scripts that induct along a function counting an Int toward
/// zero: `f` (FnId 9) over parameters `params`, matching `subject` with
/// the arm `true` first.
mod toward_zero {
    use super::{kernel, script};
    use crate::ast::{BinOp, Literal, Spanned};
    use crate::ir::hir::{
        BuiltinIntrinsic, ResolvedCallee, ResolvedExpr, ResolvedMatchArm, ResolvedPattern,
    };
    use crate::ir::identity::FnId;
    use crate::ir::proof_steps::term::{self, var};
    use crate::ir::proof_steps::{Def, IhAt, InductCase, Proof, Script, Term};

    pub const F: FnId = FnId(9);

    pub fn i(n: i64) -> Term {
        term::int(&n.into())
    }
    pub fn call(args: Vec<Term>) -> Term {
        Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(F),
            crate::ast::shared::vec(args),
        ))
    }
    pub fn div(x: Term, k: Term) -> Term {
        term::intrinsic(BuiltinIntrinsic::IntDivEuclid, vec![x, k])
    }
    pub fn less(x: Term, k: i64) -> Term {
        term::binop(BinOp::Sub, x, i(k))
    }
    pub fn gt0(x: Term) -> Term {
        term::binop(BinOp::Gt, x, i(0))
    }
    pub fn arm(pattern: ResolvedPattern, body: Term) -> ResolvedMatchArm {
        ResolvedMatchArm {
            pattern,
            body: crate::ast::Shared::new(body),
            binding_slots: std::sync::OnceLock::new(),
        }
    }
    pub fn when(b: bool) -> ResolvedPattern {
        ResolvedPattern::Literal(Literal::Bool(b))
    }
    /// `f(params) = match subject { true -> on_true, false -> on_false }`.
    pub fn def(params: &[&str], subject: Term, on_true: Term, on_false: Term) -> Def {
        Def {
            fn_id: F,
            name: "__fn_9".into(),
            params: params.iter().map(|p| p.to_string()).collect(),
            param_types: params
                .iter()
                .map(|p| match *p {
                    "xs" => crate::ast::Type::List(Box::new(crate::ast::Type::Int)),
                    _ => crate::ast::Type::Int,
                })
                .collect(),
            ret: crate::ast::Type::Int,
            lets: Vec::new(),
            body: Spanned::bare(ResolvedExpr::Match {
                subject: crate::ast::Shared::new(subject),
                arms: crate::ast::shared::vec(vec![
                    arm(when(true), on_true),
                    arm(when(false), on_false),
                ]),
            }),
        }
    }
    /// `f(n) = match n > 0 { true -> f(go), false -> 0 }`.
    pub fn halving(go: Term) -> Def {
        def(&["n"], gt0(var("n")), call(vec![go]), i(0))
    }
    pub fn case(guard: &str, ihs: &[&str], more: Vec<(usize, IhAt)>, proof: Proof) -> InductCase {
        InductCase {
            binders: vec![guard.into()],
            ihs: ihs.iter().map(|h| h.to_string()).collect(),
            carry: ihs.iter().map(|_| Vec::new()).collect(),
            more,
            proof,
        }
    }
    pub fn ih(name: &str, at: Vec<Term>) -> IhAt {
        IhAt {
            name: name.into(),
            at,
            carry: Vec::new(),
        }
    }
    /// The claim `lhs = rhs` by induction along `d` at `args`, the cases in
    /// arm order (`true`, then `false`); `n`, and the givens `more_givens`,
    /// are givens, `n` of type Int.
    pub fn along(
        d: Def,
        args: Vec<Term>,
        lhs: Term,
        rhs: Term,
        cases: Vec<InductCase>,
        more_givens: &[&str],
    ) -> Script {
        let mut s = script(
            lhs.clone(),
            rhs.clone(),
            Proof::Induct {
                fn_id: F,
                args,
                lhs,
                rhs,
                carried: Vec::new(),
                cases,
            },
        );
        s.obligation.givens = std::iter::once("n")
            .chain(more_givens.iter().copied())
            .map(String::from)
            .collect();
        s.obligation.types = s
            .obligation
            .givens
            .iter()
            .map(|g| {
                let ty = match g.as_str() {
                    "xs" | "ys" => crate::ast::Type::List(Box::new(crate::ast::Type::Int)),
                    _ => crate::ast::Type::Int,
                };
                (g.clone(), ty)
            })
            .collect();
        s.defs.push(d);
        s
    }
    /// `(n > 0) = (n > 0)` along `d`, each case proved by `proofs`.
    pub fn trivially(d: Def, ihs: &[&str], on_true: Proof, on_false: Proof) -> Script {
        let c = gt0(var("n"));
        along(
            d,
            vec![var("n")],
            c.clone(),
            c,
            vec![
                case("g", ihs, Vec::new(), on_true),
                case("g", &[], Vec::new(), on_false),
            ],
            &[],
        )
    }
    pub fn refl() -> Proof {
        Proof::Refl(gt0(var("n")))
    }
    pub fn accepted(s: &Script) {
        assert_eq!(kernel(s), Ok(()));
    }
    pub fn refused(s: &Script, why: &str) {
        match kernel(s) {
            Ok(()) => panic!("accepted: {why}"),
            Err(m) => assert!(m.contains(why), "refused for another reason: {m}"),
        }
    }
}

/// The gate decides which descents an induction along a function that
/// counts an Int toward zero may follow: `n - 1` and `n / k` for a literal
/// `k` of at least 2, under `n <= 0` false or `n > 0` true. Every other
/// descent, a call in the arm where `n` is at most 0, a comparison other
/// than those two, and `n` rebound around the call are refused, both by
/// the kernel and by the gate the producer and Lean read.
#[test]
fn an_induction_toward_zero_follows_only_the_descents_the_gate_checked() {
    use toward_zero::*;
    let n = || var("n");
    for go in [less(n(), 1), div(n(), i(2)), div(n(), i(256))] {
        let d = halving(go);
        assert!(matches!(
            super::induct::recursion(&d, &[]),
            Ok(Some(super::induct::Recursion {
                at: 0,
                guard: Some(_)
            }))
        ));
        accepted(&trivially(d, &["ih"], refl(), refl()));
    }
    // Under `n <= 0` false as well, the arm `false` first in the body.
    let counted = def(
        &["n"],
        term::binop(BinOp::Lte, n(), i(0)),
        i(0),
        call(vec![div(n(), i(3))]),
    );
    let c = gt0(n());
    accepted(&along(
        counted,
        vec![n()],
        c.clone(),
        c,
        vec![
            case("g", &[], Vec::new(), refl()),
            case("g", &["ih"], Vec::new(), refl()),
        ],
        &[],
    ));
    let forged = [
        less(n(), 0),
        less(n(), 2),
        term::binop(BinOp::Add, n(), i(1)),
        div(n(), i(1)),
        div(n(), i(0)),
        div(n(), i(-2)),
        div(n(), var("n")),
        term::intrinsic(
            crate::ir::hir::BuiltinIntrinsic::IntModEuclid,
            vec![n(), i(2)],
        ),
        n(),
    ];
    for go in forged {
        let d = halving(go.clone());
        assert!(
            super::induct::recursion(&d, &[]).is_err(),
            "gate took {go:?}"
        );
        refused(
            &trivially(d, &["ih"], refl(), refl()),
            "does not count n down to zero",
        );
    }
    // A call on a name that is not a parameter: the kernel types the
    // definition before its descent and refuses the free name there.
    let elsewhere = halving(div(var("m"), i(2)));
    assert!(super::induct::recursion(&elsewhere, &[]).is_err());
    refused(
        &trivially(elsewhere, &["ih"], refl(), refl()),
        "m is not a variable in scope",
    );
    // A recursive call where n is at most 0.
    let stops_late = def(&["n"], gt0(n()), i(0), call(vec![less(n(), 1)]));
    refused(
        &trivially(stops_late, &[], refl(), refl()),
        "does not count n down to zero",
    );
    // `n >= 0` lets n = 0 call itself at n - 1.
    let at_zero = def(
        &["n"],
        term::binop(BinOp::Gte, n(), i(0)),
        call(vec![less(n(), 1)]),
        i(0),
    );
    refused(
        &trivially(at_zero, &["ih"], refl(), refl()),
        "does not count n down to zero",
    );
    // n rebound by an inner arm around the call.
    let rebound = halving(Spanned::bare(ResolvedExpr::Match {
        subject: crate::ast::Shared::new(i(5)),
        arms: crate::ast::shared::vec(vec![arm(
            ResolvedPattern::Ident("n".into()),
            call(vec![less(n(), 1)]),
        )]),
    }));
    assert!(super::induct::recursion(&rebound, &[]).is_err());
    refused(
        &trivially(rebound, &["ih"], refl(), refl()),
        "does not count n down to zero",
    );
}

/// An induction hypothesis exists only where the comparison lets the call
/// happen: none in the case where `n` is at most 0, as a named one or a
/// further one; and the hypothesis at `n / 2` does not prove the claim at
/// `n`. The comparison's value is the case's own: read at the other value
/// it proves nothing. The given must be an Int, and the case's one name
/// is the comparison's hypothesis.
#[test]
fn an_induction_toward_zero_has_no_hypothesis_outside_the_comparison() {
    use toward_zero::*;
    let n = || var("n");
    let d = || halving(div(n(), i(2)));
    // A hypothesis in the case where n is at most 0.
    let mut base_ih = trivially(d(), &["ih"], refl(), refl());
    if let Proof::Induct { cases, .. } = &mut base_ih.proof {
        cases[1].ihs = vec!["ih".into()];
        cases[1].carry = vec![Vec::new()];
    }
    refused(&base_ih, "0 recursive calls, 1 hypotheses");
    let mut base_more = trivially(d(), &["ih"], refl(), refl());
    if let Proof::Induct { cases, .. } = &mut base_more.proof {
        cases[1].more = vec![(0, ih("m", Vec::new()))];
    }
    refused(&base_more, "no recursive call 0");
    // The hypothesis is the claim at n / 2, not at n.
    refused(
        &trivially(d(), &["ih"], Proof::Hyp("ih".into()), refl()),
        "the case proves a different equation",
    );
    // `(n > 0) = true` holds by the comparison where it is true only.
    let holds = |on_false: Proof| {
        along(
            d(),
            vec![n()],
            gt0(n()),
            term::boolean(true),
            vec![
                case("g", &["_"], Vec::new(), Proof::Hyp("g".into())),
                case("g", &[], Vec::new(), on_false),
            ],
            &[],
        )
    };
    refused(
        &holds(Proof::Hyp("g".into())),
        "the case proves a different equation",
    );
    // Not known to be an Int.
    let mut untyped = trivially(d(), &["ih"], refl(), refl());
    untyped.obligation.types.clear();
    untyped.obligation.ints.clear();
    refused(&untyped, "? is not Int");
    // The comparison's hypothesis has one name.
    let mut unnamed = trivially(d(), &["ih"], refl(), refl());
    if let Proof::Induct { cases, .. } = &mut unnamed.proof {
        cases[0].binders.clear();
    }
    refused(&unnamed, "wrong number of names");
}

/// `f(n) = 0` for `f(n) = match n > 0 { true -> f(n / 2) + f(n / 3),
/// false -> 0 }`, for every Int, zero and the negative ones in the case
/// where the comparison is false: each recursive call has its own
/// hypothesis at its own divisor, so swapping them is refused.
#[test]
fn an_induction_toward_zero_gives_each_call_its_own_descent() {
    use toward_zero::*;
    let n = || var("n");
    let half = || div(n(), i(2));
    let third = || div(n(), i(3));
    let d = def(
        &["n"],
        gt0(n()),
        term::binop(BinOp::Add, call(vec![half()]), call(vec![third()])),
        i(0),
    );
    let open = |arm: u32| Proof::Unfold {
        fn_id: F,
        arm,
        args: vec![n()],
        binders: Vec::new(),
        premise: Some(Box::new(Proof::Hyp("g".into()))),
    };
    let plus = |a: super::Term, b: super::Term| term::binop(BinOp::Add, a, b);
    let proof = |first: &str, second: &str| {
        let step = Proof::Trans {
            terms: vec![
                call(vec![n()]),
                plus(call(vec![half()]), call(vec![third()])),
                plus(i(0), call(vec![third()])),
                plus(i(0), i(0)),
                i(0),
            ],
            steps: vec![
                open(1),
                Proof::Congr {
                    ctx: plus(term::hole(), call(vec![third()])),
                    inner: Box::new(Proof::Hyp(first.into())),
                },
                Proof::Congr {
                    ctx: plus(i(0), term::hole()),
                    inner: Box::new(Proof::Hyp(second.into())),
                },
                Proof::Compute {
                    lhs: plus(i(0), i(0)),
                    rhs: i(0),
                },
            ],
        };
        along(
            d.clone(),
            vec![n()],
            call(vec![n()]),
            i(0),
            vec![
                case("g", &["a", "b"], Vec::new(), step),
                case("g", &[], Vec::new(), open(2)),
            ],
            &[],
        )
    };
    accepted(&proof("a", "b"));
    refused(&proof("b", "a"), "the step does not join the written terms");
}

/// An accumulator the recursive call changes is generalised: the call's
/// hypothesis is the claim at its own value of it, and a further one is
/// the claim at any value, at the Int that call passes. A name an inner
/// match binds may stand there only where it is not generalised.
#[test]
fn an_induction_toward_zero_generalises_what_the_call_changes() {
    use toward_zero::*;
    let n = || var("n");
    let acc = || var("acc");
    // f(n, acc) = match n > 0 { true -> f(n / 2, acc + 1), false -> acc }
    let d = def(
        &["n", "acc"],
        gt0(n()),
        call(vec![div(n(), i(2)), term::binop(BinOp::Add, acc(), i(1))]),
        acc(),
    );
    // acc = acc: the hypothesis is `acc + 1 = acc + 1`, a further one
    // `7 = 7`; neither is the claim.
    let claim = |on_true: Proof, more: Vec<(usize, super::IhAt)>| {
        along(
            d.clone(),
            vec![n(), acc()],
            acc(),
            acc(),
            vec![
                case("g", &["ih"], more, on_true),
                case("g", &[], Vec::new(), Proof::Refl(acc())),
            ],
            &["acc"],
        )
    };
    accepted(&claim(Proof::Refl(acc()), Vec::new()));
    refused(
        &claim(Proof::Hyp("ih".into()), Vec::new()),
        "the case proves a different equation",
    );
    accepted(&claim(Proof::Refl(acc()), vec![(0, ih("m", vec![i(7)]))]));
    refused(
        &claim(Proof::Hyp("m".into()), vec![(0, ih("m", vec![i(7)]))]),
        "the case proves a different equation",
    );
    refused(
        &claim(Proof::Refl(acc()), vec![(0, ih("m", Vec::new()))]),
        "gives 0 values for 1 varied givens",
    );
    // A hypothesis about the accumulator is out of scope unless carried.
    let positive = gt0(acc());
    let mut about_acc = along(
        d.clone(),
        vec![n(), acc()],
        positive.clone(),
        term::boolean(true),
        vec![
            case("g", &["_"], Vec::new(), Proof::Hyp("when".into())),
            case("g", &[], Vec::new(), Proof::Hyp("when".into())),
        ],
        &["acc"],
    );
    about_acc.obligation.premise = Some(positive);
    refused(&about_acc, "hypothesis when is not in scope");
    // f(n, xs) = match n > 0 { true -> match xs { [] -> 0, [h, ..t] ->
    // f(n - 1, t) }, false -> 0 }: `t` is bound inside the arm.
    let inner = def(
        &["n", "xs"],
        gt0(n()),
        Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("xs")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, i(0)),
                arm(
                    ResolvedPattern::Cons("h".into(), "t".into()),
                    call(vec![less(n(), 1), var("t")]),
                ),
            ]),
        }),
        i(0),
    );
    let on = |second: super::Term, givens: &[&str]| {
        let c = gt0(n());
        along(
            inner.clone(),
            vec![n(), second],
            c.clone(),
            c,
            vec![
                case("g", &["ih"], Vec::new(), refl()),
                case("g", &[], Vec::new(), refl()),
            ],
            givens,
        )
    };
    // Where `xs` is a given that varies, the call passes `t` at its place:
    // the hypothesis is a law over the given, which this case does without.
    accepted(&on(var("ys"), &["ys"]));
    accepted(&on(term::nil(), &[]));
}

/// Two definitions that call each other are refused before any induction,
/// counting toward zero or not.
#[test]
fn an_induction_toward_zero_through_another_definition_is_refused() {
    use crate::ir::identity::FnId;
    use toward_zero::*;
    let n = || var("n");
    let mut s = trivially(halving(less(n(), 1)), &["ih"], refl(), refl());
    let other = Spanned::bare(crate::ir::hir::ResolvedExpr::Call(
        crate::ir::hir::ResolvedCallee::Fn(FnId(10)),
        crate::ast::shared::vec(vec![less(n(), 1)]),
    ));
    s.defs[0] = def(&["n"], gt0(n()), other, i(0));
    s.defs.push(super::Def {
        fn_id: FnId(10),
        name: "__fn_10".into(),
        ..halving(less(n(), 1))
    });
    refused(&s, "part of a mutual recursion");
}

/// A split on a constructor: `f(a) >= 0` for `f(x) = match x { [] -> 0,
/// [h, ..t] -> 1 }`, one case per constructor of the list `a` under
/// `a = []` and `a = [h1, ..t1]`. The kernel refuses it without a case,
/// on a term that is not the subject of `f`'s match, with a name that is
/// not fresh, or with a cell case that does not bind two names; and, for
/// a sum, with a constructor an arm reads left out, or with a case that
/// proves an equation about its own names.
#[test]
fn a_split_on_a_constructor_covers_the_type_with_fresh_names() {
    use super::{Def, SplitCase, SplitCtor};
    use crate::ir::hir::{ResolvedCallee, ResolvedCtor};
    use crate::ir::identity::{CtorId, FnId, TypeId};
    let zero = term::int(&0.into());
    let one = term::int(&1.into());
    let arm = |pattern: ResolvedPattern, body: super::Term| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    use crate::ast::Type;
    let def = |of: &Type, arms: Vec<ResolvedMatchArm>| Def {
        fn_id: FnId(0),
        name: "__fn_0".into(),
        params: vec!["x".into()],
        param_types: vec![of.clone()],
        ret: Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("x")),
            arms: crate::ast::shared::vec(arms),
        }),
    };
    let call = Spanned::bare(ResolvedExpr::Call(
        ResolvedCallee::Fn(FnId(0)),
        crate::ast::shared::vec(vec![var("a")]),
    ));
    let ge = |t: super::Term| term::binop(BinOp::Gte, t, zero.clone());
    // `f(a) >= 0` from arm `k` of `f` at `a`, chosen by `h`, giving `value`.
    let case = |k: u32, binders: Vec<&str>, value: &super::Term| Proof::Trans {
        terms: vec![ge(call.clone()), ge(value.clone()), term::boolean(true)],
        steps: vec![
            Proof::Congr {
                ctx: ge(term::hole()),
                inner: Box::new(Proof::Unfold {
                    fn_id: FnId(0),
                    arm: k,
                    args: vec![var("a")],
                    binders: binders.into_iter().map(var).collect(),
                    premise: Some(Box::new(Proof::Hyp("h".into()))),
                }),
            },
            Proof::Compute {
                lhs: ge(value.clone()),
                rhs: term::boolean(true),
            },
        ],
    };
    let split = |on: super::Term, cases: Vec<SplitCase>| Proof::Split {
        on,
        hyp: "h".into(),
        cases,
    };
    let nil = SplitCase {
        ctor: SplitCtor::Nil,
        binders: Vec::new(),
        proof: case(1, vec![], &zero),
    };
    let cons = |h: &str| SplitCase {
        ctor: SplitCtor::Cons,
        binders: vec![h.into(), "t1".into()],
        proof: case(2, vec![h, "t1"], &one),
    };
    let ints = Type::List(Box::new(Type::Int));
    let c = Type::Named {
        id: None,
        name: "C".into(),
    };
    let list = def(
        &ints,
        vec![
            arm(ResolvedPattern::EmptyList, zero.clone()),
            arm(ResolvedPattern::Cons("h".into(), "t".into()), one.clone()),
        ],
    );
    // `C.A` and `C.B(n)`, as the program declares the sum.
    let ctor = |k: u32, name: &str| ResolvedCtor::User {
        ctor_id: CtorId(k),
        type_id: TypeId(0),
        name: name.into(),
    };
    let declared = super::SumDecl {
        name: "C".into(),
        eq: true,
        ctors: vec![
            (ctor(0, "C.A"), Vec::new()),
            (ctor(1, "C.B"), vec![Type::Int]),
        ],
    };
    // The givens have the type the definition's parameter has.
    let run = |proof: Proof, d: Def| {
        let of = d.param_types[0].clone();
        let mut s = typed(script(ge(call.clone()), term::boolean(true), proof), of);
        s.defs = vec![d];
        s.decls.sums = vec![declared.clone()];
        kernel(&s)
    };
    assert_eq!(
        run(split(var("a"), vec![nil.clone(), cons("h1")]), list.clone()),
        Ok(())
    );
    assert!(
        run(split(var("a"), vec![nil.clone()]), list.clone()).is_err(),
        "a case left out"
    );
    assert!(
        run(split(var("b"), vec![nil.clone(), cons("h1")]), list.clone()).is_err(),
        "not the subject"
    );
    assert!(
        run(split(var("a"), vec![nil.clone(), cons("a")]), list.clone()).is_err(),
        "a name not fresh"
    );
    let short = SplitCase {
        binders: vec!["h1".into()],
        ..cons("h1")
    };
    assert!(
        run(split(var("a"), vec![nil.clone(), short]), list.clone()).is_err(),
        "one name for a cell"
    );

    // A sum: `C.A` and `C.B(n)`.
    let sum = def(
        &c,
        vec![
            arm(
                ResolvedPattern::Ctor(ctor(0, "C.A"), Vec::new()),
                zero.clone(),
            ),
            arm(
                ResolvedPattern::Ctor(ctor(1, "C.B"), vec!["n".into()]),
                one.clone(),
            ),
        ],
    );
    let a = SplitCase {
        ctor: SplitCtor::Ctor(ctor(0, "C.A")),
        binders: Vec::new(),
        proof: case(1, vec![], &zero),
    };
    let b = SplitCase {
        ctor: SplitCtor::Ctor(ctor(1, "C.B")),
        binders: vec!["n1".into()],
        proof: case(2, vec!["n1"], &one),
    };
    assert_eq!(
        run(split(var("a"), vec![a.clone(), b.clone()]), sum.clone()),
        Ok(())
    );
    assert!(
        run(split(var("a"), vec![a.clone()]), sum.clone()).is_err(),
        "C.B left out"
    );
    // Behind a catch-all arm, `f(x) = match x { C.A -> 0, _ -> 1 }`: the
    // split covers every constructor the program declares, not only the
    // ones an arm names, and not a sum the program does not declare.
    let behind = def(
        &c,
        vec![
            arm(
                ResolvedPattern::Ctor(ctor(0, "C.A"), Vec::new()),
                zero.clone(),
            ),
            arm(ResolvedPattern::Wildcard, one.clone()),
        ],
    );
    let b_value = Spanned::bare(ResolvedExpr::Ctor(
        ctor(1, "C.B"),
        crate::ast::shared::vec(vec![var("n1")]),
    ));
    let b_other = SplitCase {
        proof: case(2, vec![], &one),
        ..b.clone()
    };
    let b_other = SplitCase {
        proof: match b_other.proof {
            Proof::Trans { terms, mut steps } => {
                if let Proof::Congr { inner, .. } = &mut steps[0]
                    && let Proof::Unfold { binders, .. } = inner.as_mut()
                {
                    *binders = vec![b_value.clone()];
                }
                Proof::Trans { terms, steps }
            }
            other => other,
        },
        ..b_other
    };
    assert_eq!(
        run(
            split(var("a"), vec![a.clone(), b_other.clone()]),
            behind.clone()
        ),
        Ok(())
    );
    assert!(
        run(split(var("a"), vec![a.clone()]), behind.clone()).is_err(),
        "only the constructor an arm names"
    );
    let mut undeclared = typed(
        script(
            ge(call.clone()),
            term::boolean(true),
            split(var("a"), vec![a.clone(), b_other.clone()]),
        ),
        c.clone(),
    );
    undeclared.defs = vec![behind.clone()];
    assert!(
        kernel(&undeclared).is_err(),
        "a sum the program does not declare"
    );
    let about_own = |c: SplitCase| SplitCase {
        proof: Proof::Refl(var("n1")),
        ..c
    };
    let mut s = typed(
        script(
            var("n1"),
            var("n1"),
            split(var("a"), vec![about_own(a), about_own(b)]),
        ),
        c.clone(),
    );
    s.defs = vec![sum];
    s.decls.sums = vec![declared.clone()];
    assert!(kernel(&s).is_err(), "a case about its own names");
}

/// `f(a) >= 0` for `f(x) = match x { [] -> 0, [h, ..t] -> 1 }` by a split
/// on the list `a`, with both cases or with the cell case left out.
fn list_split(both: bool) -> Script {
    use super::{Def, SplitCase, SplitCtor};
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let zero = term::int(&0.into());
    let one = term::int(&1.into());
    let arm = |pattern: ResolvedPattern, body: super::Term| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let call = Spanned::bare(ResolvedExpr::Call(
        ResolvedCallee::Fn(FnId(0)),
        crate::ast::shared::vec(vec![var("a")]),
    ));
    let ge = |t: super::Term| term::binop(BinOp::Gte, t, zero.clone());
    let case = |k: u32, binders: Vec<&str>, value: &super::Term| Proof::Trans {
        terms: vec![ge(call.clone()), ge(value.clone()), term::boolean(true)],
        steps: vec![
            Proof::Congr {
                ctx: ge(term::hole()),
                inner: Box::new(Proof::Unfold {
                    fn_id: FnId(0),
                    arm: k,
                    args: vec![var("a")],
                    binders: binders.into_iter().map(var).collect(),
                    premise: Some(Box::new(Proof::Hyp("h".into()))),
                }),
            },
            Proof::Compute {
                lhs: ge(value.clone()),
                rhs: term::boolean(true),
            },
        ],
    };
    let mut cases = vec![SplitCase {
        ctor: SplitCtor::Nil,
        binders: Vec::new(),
        proof: case(1, vec![], &zero),
    }];
    if both {
        cases.push(SplitCase {
            ctor: SplitCtor::Cons,
            binders: vec!["h1".into(), "t1".into()],
            proof: case(2, vec!["h1", "t1"], &one),
        });
    }
    let s = script(
        ge(call.clone()),
        term::boolean(true),
        Proof::Split {
            on: var("a"),
            hyp: "h".into(),
            cases,
        },
    );
    let mut s = typed(s, crate::ast::Type::List(Box::new(crate::ast::Type::Int)));
    s.defs = vec![Def {
        fn_id: FnId(0),
        name: "__fn_0".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::List(Box::new(crate::ast::Type::Int))],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("x")),
            arms: crate::ast::shared::vec(vec![
                arm(ResolvedPattern::EmptyList, zero.clone()),
                arm(ResolvedPattern::Cons("h".into(), "t".into()), one.clone()),
            ]),
        }),
    }];
    s
}

/// A split on the arms of a literal match: `f(a) >= 0` for `f(x) = match x
/// { 1 -> 0, 2 -> 5, _ -> 7 }`, one case per arm, under `a = 1`, `a = 2`,
/// and `(a == 1) = false`, `(a == 2) = false` for the catch-all. The
/// catch-all arm is chosen for `a` only where hypotheses rule out every
/// literal arm before it, from the split or from Bool splits on `a == k`;
/// the kernel refuses the split without the catch-all case or with one
/// hypothesis short, cases that are not the arms, and the catch-all arm
/// chosen with a literal arm not ruled out.
#[test]
fn a_split_on_literal_arms_has_one_case_per_arm() {
    use super::{Def, SplitCase, SplitCtor};
    use crate::ast::Literal;
    use crate::ir::hir::ResolvedCallee;
    use crate::ir::identity::FnId;
    let n = |k: i64| term::int(&k.into());
    let arm = |pattern: ResolvedPattern, body: super::Term| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let lit = |k: i64| ResolvedPattern::Literal(Literal::Int(k));
    let def = |arms: Vec<ResolvedMatchArm>| Def {
        fn_id: FnId(0),
        name: "__fn_0".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::Int; 1],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("x")),
            arms: crate::ast::shared::vec(arms),
        }),
    };
    let f = def(vec![
        arm(lit(1), n(0)),
        arm(lit(2), n(5)),
        arm(ResolvedPattern::Wildcard, n(7)),
    ]);
    let call = Spanned::bare(ResolvedExpr::Call(
        ResolvedCallee::Fn(FnId(0)),
        crate::ast::shared::vec(vec![var("a")]),
    ));
    let ge = |t: super::Term| term::binop(BinOp::Gte, t, n(0));
    // `f(a) >= 0` from arm `k` of `f` at `a`, with `binders` and `premise`.
    let case = |k: u32, binders: Vec<super::Term>, premise: Proof, value: i64| Proof::Trans {
        terms: vec![ge(call.clone()), ge(n(value)), term::boolean(true)],
        steps: vec![
            Proof::Congr {
                ctx: ge(term::hole()),
                inner: Box::new(Proof::Unfold {
                    fn_id: FnId(0),
                    arm: k,
                    args: vec![var("a")],
                    binders,
                    premise: Some(Box::new(premise)),
                }),
            },
            Proof::Compute {
                lhs: ge(n(value)),
                rhs: term::boolean(true),
            },
        ],
    };
    let other = case(3, vec![var("a")], Proof::Refl(var("a")), 7);
    let split = |cases: Vec<SplitCase>| Proof::Split {
        on: var("a"),
        hyp: "h".into(),
        cases,
    };
    let one = SplitCase {
        ctor: SplitCtor::Lit(Literal::Int(1)),
        binders: Vec::new(),
        proof: case(1, vec![], Proof::Hyp("h".into()), 0),
    };
    let two = SplitCase {
        ctor: SplitCtor::Lit(Literal::Int(2)),
        binders: Vec::new(),
        proof: case(2, vec![], Proof::Hyp("h".into()), 5),
    };
    let rest = |names: Vec<&str>| SplitCase {
        ctor: SplitCtor::Other,
        binders: names.into_iter().map(String::from).collect(),
        proof: other.clone(),
    };
    let run = |proof: Proof, d: &Def| {
        let mut s = script(ge(call.clone()), term::boolean(true), proof);
        s.defs = vec![d.clone()];
        kernel(&s)
    };
    assert_eq!(
        run(
            split(vec![one.clone(), two.clone(), rest(vec!["n1", "n2"])]),
            &f
        ),
        Ok(())
    );
    assert!(
        run(split(vec![one.clone(), two.clone()]), &f).is_err(),
        "the catch-all case left out"
    );
    assert!(
        run(split(vec![one.clone(), two.clone(), rest(vec!["n1"])]), &f).is_err(),
        "one hypothesis short"
    );
    assert!(
        run(split(vec![one.clone(), rest(vec!["n1"])]), &f).is_err(),
        "a literal arm left out"
    );
    assert!(
        run(other.clone(), &f).is_err(),
        "the catch-all arm with no literal arm ruled out"
    );
    let no_catch_all = def(vec![arm(lit(1), n(0)), arm(lit(2), n(5))]);
    assert!(
        run(split(vec![one.clone(), two.clone()]), &no_catch_all).is_err(),
        "literal arms without a catch-all"
    );

    // The same from Bool splits on `a == 1` and `a == 2`: the catch-all arm
    // where both are false, a literal arm by `eq_of_beq` where one is true.
    let beq = |k: i64| term::binop(BinOp::Eq, var("a"), n(k));
    let equal = |k: i64, h: &str| Proof::Rule {
        rule: WallRule::EqOfBeq,
        subst: vec![("a".into(), var("a")), ("b".into(), n(k))],
        premises: vec![Proof::Hyp(h.into())],
    };
    let cases = |on: super::Term, h: &str, if_true: Proof, if_false: Proof| Proof::Cases {
        on,
        hyp: h.into(),
        if_true: Box::new(if_true),
        if_false: Box::new(if_false),
    };
    let by_bools = |inner_split: bool| {
        let after_one = if inner_split {
            cases(
                beq(2),
                "h2",
                case(2, vec![], equal(2, "h2"), 5),
                other.clone(),
            )
        } else {
            other.clone()
        };
        cases(beq(1), "h1", case(1, vec![], equal(1, "h1"), 0), after_one)
    };
    assert_eq!(run(by_bools(true), &f), Ok(()));
    assert!(
        run(by_bools(false), &f).is_err(),
        "the catch-all arm with the literal 2 not ruled out"
    );
}

/// A constructor pattern with a wildcard field: arm `C.B(_, m)` of `g(x) =
/// match x { C.A -> 0, C.B(_, m) -> m }` at `C.B(p, q)` gives `q`, the
/// field the name stands at, not the first one.
#[test]
fn a_wildcard_field_takes_its_place_among_the_binders() {
    use super::Def;
    use crate::ir::hir::{ResolvedCallee, ResolvedCtor};
    use crate::ir::identity::{CtorId, FnId, TypeId};
    let ctor = |k: u32, name: &str| ResolvedCtor::User {
        ctor_id: CtorId(k),
        type_id: TypeId(0),
        name: name.into(),
    };
    let arm = |pattern: ResolvedPattern, body: super::Term| ResolvedMatchArm {
        pattern,
        body: crate::ast::Shared::new(body),
        binding_slots: std::sync::OnceLock::new(),
    };
    let g = Def {
        fn_id: FnId(0),
        name: "__fn_0".into(),
        params: vec!["x".into()],
        param_types: vec![crate::ast::Type::Named {
            id: None,
            name: "C".into(),
        }],
        ret: crate::ast::Type::Int,
        lets: Vec::new(),
        body: Spanned::bare(ResolvedExpr::Match {
            subject: crate::ast::Shared::new(var("x")),
            arms: crate::ast::shared::vec(vec![
                arm(
                    ResolvedPattern::Ctor(ctor(0, "C.A"), Vec::new()),
                    term::int(&0.into()),
                ),
                arm(
                    ResolvedPattern::Ctor(ctor(1, "C.B"), vec!["_".into(), "m".into()]),
                    var("m"),
                ),
            ]),
        }),
    };
    let value = Spanned::bare(ResolvedExpr::Ctor(
        ctor(1, "C.B"),
        crate::ast::shared::vec(vec![var("a"), var("b")]),
    ));
    let call = Spanned::bare(ResolvedExpr::Call(
        ResolvedCallee::Fn(FnId(0)),
        crate::ast::shared::vec(vec![value.clone()]),
    ));
    let unfold = Proof::Unfold {
        fn_id: FnId(0),
        arm: 2,
        args: vec![value.clone()],
        binders: vec![var("a"), var("b")],
        premise: Some(Box::new(Proof::Refl(value.clone()))),
    };
    let run = |rhs: super::Term| {
        let mut s = script(call.clone(), rhs, unfold.clone());
        s.defs = vec![g.clone()];
        s.decls.sums = vec![super::SumDecl {
            name: "C".into(),
            eq: true,
            ctors: vec![
                (ctor(0, "C.A"), Vec::new()),
                (
                    ctor(1, "C.B"),
                    vec![crate::ast::Type::Int, crate::ast::Type::Int],
                ),
            ],
        }];
        kernel(&s)
    };
    assert_eq!(run(var("b")), Ok(()));
    assert!(run(var("a")).is_err(), "the wildcard's field");
}

/// A variable as the resolver leaves it: a slot, which `canon` reads as
/// the name.
fn slot(name: &str) -> super::Term {
    Spanned::bare(ResolvedExpr::Resolved {
        slot: 0,
        name: name.into(),
        last_use: false.into(),
    })
}

#[test]
fn reading_a_term_canonically_builds_nothing_where_it_is_canonical() {
    let plain = term::binop(BinOp::Add, var("a"), var("b"));
    let slotted = term::binop(BinOp::Add, slot("a"), var("b"));
    assert!(term::is_canon(&plain));
    assert!(!term::is_canon(&slotted));
    assert!(matches!(
        term::canon_ref(&plain),
        std::borrow::Cow::Borrowed(_)
    ));
    assert_eq!(*term::canon_ref(&slotted), plain);
    assert!(term::canon_eq(&plain, &slotted));
    assert!(!term::canon_eq(
        &plain,
        &term::binop(BinOp::Add, var("b"), var("a"))
    ));
}

#[test]
fn exact_equality_reads_the_types_and_lines_structural_equality_ignores() {
    let a = term::binop(BinOp::Add, var("a"), var("b"));
    let int_a = var("a");
    int_a.set_ty(crate::ast::Type::Int);
    let typed = term::binop(BinOp::Add, int_a, var("b"));
    assert_eq!(a, typed);
    assert!(term::exact_eq(&a, &a.clone()));
    assert!(!term::exact_eq(&a, &typed));
    let mut moved = a.clone();
    moved.line = 7;
    assert!(!term::exact_eq(&a, &moved));
}

#[test]
fn a_substitution_keeps_the_outermost_part_unless_it_is_a_variable() {
    let sum = term::binop(BinOp::Add, var("a"), var("b"));
    let product = term::binop(BinOp::Mul, var("a"), var("b"));
    assert!(term::may_become(
        &sum,
        &term::binop(BinOp::Add, var("x"), var("y"))
    ));
    assert!(!term::may_become(&sum, &product));
    assert!(term::may_become(&var("a"), &product));
    assert!(!term::may_become(&sum, &var("a")));
}

/// A count toward zero may compare its Int with any literal, as long as the
/// arm that recurses has it at least 1: `n < 8` with `n / 8`, `n >= 1` with
/// `n - 1`. Compared with 0 by `<` (or `n >= 0`), the arm that recurses
/// starts at 0, where `n - 1` leaves the range, so the gate refuses.
#[test]
fn a_count_toward_zero_compares_with_any_literal_above_its_floor() {
    use crate::ast::BinOp;
    use crate::ir::proof_steps::term::{self, var};
    use toward_zero::*;
    let below = |c: i64| term::binop(BinOp::Lt, var("n"), i(c));
    let octal = def(&["n"], below(8), i(0), call(vec![div(var("n"), i(8))]));
    let rec = super::induct::recursion(&octal, &[]).unwrap().unwrap();
    assert_eq!(rec.guard.map(|g| g.stop), Some(true));
    let up = def(
        &["n"],
        term::binop(BinOp::Gte, var("n"), i(1)),
        call(vec![less(var("n"), 1)]),
        i(0),
    );
    let rec = super::induct::recursion(&up, &[]).unwrap().unwrap();
    assert_eq!(rec.guard.map(|g| g.stop), Some(false));
    for subject in [below(0), term::binop(BinOp::Gte, var("n"), i(0))] {
        let (stop_arm, step_arm) = (i(0), call(vec![less(var("n"), 1)]));
        let refused = match subject.node {
            crate::ir::hir::ResolvedExpr::BinOp(BinOp::Lt, _, _) => {
                def(&["n"], subject, stop_arm, step_arm)
            }
            _ => def(&["n"], subject, step_arm, stop_arm),
        };
        assert!(super::induct::recursion(&refused, &[]).is_err());
    }
}
