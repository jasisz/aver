//! Logical values require evidently inhabited result types, including opaque calls.
use aver::proof_kernel::verdict;

fn script(ret: &str, sums: &str, recs: &str, defined: bool) -> String {
    let (defs, sigs) = if defined {
        (format!("(def f ((x {ret})) {ret} () (v x))"), String::new())
    } else {
        (String::new(), format!("(f () {ret})"))
    };
    format!(
        "(steps 21 (obligation check (plain) () (none) (i 0) (i 0))
        (defs {defs}) (consts) (sums {sums}) (recs {recs}) (sigs {sigs})
        (shrinks) (laws) (proof (refl (i 0))))"
    )
}

#[test]
fn finite_construction_decides_results_of_definitions_and_signatures() {
    let never = "(sum Never eq (Never.Again (named Never)))";
    let mutual = "(sum A eq (A.Next (named B))) (sum B eq (B.Next (named A)))";
    let based = "(sum A eq (A.Next (named B))) (sum B eq (B.Next (named A)) (B.Base int))";
    for (ret, sums, recs, inhabited) in [
        ("(named Never)", never, "", false),
        ("(named A)", mutual, "", false),
        ("(named A)", based, "", true),
        (
            "(named Never)",
            "",
            "(rec Never eq (again (named Never)))",
            false,
        ),
        (
            "(named Box)",
            never,
            "(rec Box eq (inside (tuple int (named Never))))",
            false,
        ),
        (
            "(named Box)",
            based,
            "(rec Box eq (inside (named A)))",
            true,
        ),
        (
            "(named A)",
            "(sum A eq (A.Next (named B)))",
            "(rec B eq (next (option (named A))))",
            true,
        ),
        (
            "(named A)",
            "(sum A eq (A.Next (named B)))",
            "(rec B eq (next (named A)))",
            false,
        ),
        ("(option (named Never))", never, "", true),
        ("(list (named Never))", never, "", true),
        ("(vector (named Never))", never, "", true),
        ("(map (named Never) (named Never))", never, "", true),
        ("(result (named Never) int)", never, "", true),
        ("(result (named Never) (named Never))", never, "", false),
        ("(tuple int (option (named Never)))", never, "", true),
        ("(tuple int (named Never))", never, "", false),
        ("(named Opaque)", "", "", false),
        ("_", "", "", false),
        ("(named Tcp.Connection)", "", "", false),
        ("int", "", "", true),
        ("float", "", "", true),
        ("bool", "", "", true),
        ("str", "", "", true),
        ("unit", "", "", true),
    ] {
        for defined in [false, true] {
            let out = verdict(&script(ret, sums, recs, defined));
            if inhabited {
                assert_eq!(out, Ok("check".into()), "{ret}: {sums}: {recs}");
            } else {
                let why = out.expect_err(ret);
                assert!(
                    why.contains("function f has result type")
                        && why.contains("not evidently inhabited"),
                    "{why}"
                );
            }
        }
    }
}

#[test]
fn an_empty_type_given_without_a_value_producing_declaration_is_allowed() {
    let text = script(
        "int",
        "(sum Never eq (Never.Again (named Never)))",
        "",
        false,
    )
    .replace("(f () int)", "")
    .replace("(plain) ()", "(plain) ((t (named Never)))");
    assert_eq!(verdict(&text), Ok("check".into()));
}

#[test]
fn source_leaves_the_empty_result_call_open_with_its_name_and_type() {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_aver"))
        .args([
            "proof",
            "--backend",
            "aver",
            "tests/fixtures/inhabited_results.av",
        ])
        .output()
        .unwrap();
    let report = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        report.contains("function bad has result type Never, which is not evidently inhabited"),
        "{report}"
    );
    assert!(!report.contains("bad.same: closed"), "{report}");
    assert!(report.contains("wrapped.none: closed"), "{report}");
    assert!(report.contains("yes.isTrue: closed"), "{report}");
    assert!(report.contains("yes.isFalse: closed"), "{report}");
    assert!(!report.contains("queried.lie: closed"), "{report}");
    assert!(!report.contains("queried.lie2: closed"), "{report}");
}

#[test]
fn the_three_supplied_empty_type_scripts_refuse_the_contradiction() {
    // Both statements quantify over an empty domain. The third script must
    // not manufacture an element of that domain through an opaque call.
    let vacuous = |v: &str| {
        format!("(steps 21
      (obligation yes.is{v} (plain) ((t (named Never))) (none) (call yes (v t)) (b {v}))
      (defs (def yes ((t (named Never))) bool () (match (v t) (arm (pc Never.Again inner) (call yes (v inner))))))
      (consts) (sums (sum Never eq (Never.Again (named Never)))) (recs) (sigs) (shrinks) (laws)
      (proof (induct yes ((v t)) (call yes (v t)) (b {v}) (case (inner) (ih1) () (trans ((call yes (ctor Never.Again (v inner))) (call yes (v inner)) (b {v})) (unfold yes 1 ((ctor Never.Again (v inner))) ((v inner)) (refl (ctor Never.Again (v inner)))) (hyp ih1))))))")
    };
    assert_eq!(verdict(&vacuous("true")), Ok("yes.istrue".into()));
    assert_eq!(verdict(&vacuous("false")), Ok("yes.isfalse".into()));
    let contradiction = "(steps 21
      (obligation yes.boom (plain) () (none) (b true) (b false))
      (defs) (consts) (sums (sum Never eq (Never.Again (named Never)))) (recs)
      (sigs (yes ((named Never)) bool) (bad (int) (named Never))) (shrinks)
      (laws (law yes.istrue (plain) ((t (named Never))) (none) (call yes (v t)) (b true)) (law yes.isfalse (plain) ((t (named Never))) (none) (call yes (v t)) (b false)))
      (proof (trans ((b true) (call yes (call bad (i 0))) (b false)) (symm (law yes.istrue ((t (call bad (i 0)))))) (law yes.isfalse ((t (call bad (i 0))))))))";
    assert_eq!(
        verdict(contradiction),
        Err(
            "step proof: function bad has result type Never, which is not evidently inhabited"
                .into()
        )
    );
}

#[test]
fn module_constants_require_the_same_finite_construction() {
    let base = script(
        "int",
        "(sum Never eq (Never.Again (named Never)))",
        "",
        false,
    )
    .replace("(f () int)", "");
    let empty = base.replace(
        "(consts)",
        "(consts (const c (named Never) (ctor Never.Again (v c))))",
    );
    let why = verdict(&empty).expect_err("a module constant cannot supply Never");
    // The existing declaration-cycle gate rejects this even before the
    // inhabitance pass. An opaque supplier must also fail the new check.
    assert_eq!(
        why,
        "step proof: cyclic declaration through module-level binding c"
    );
    let supplied = base
        .replace("(sigs )", "(sigs (supply () (named Never)))")
        .replace("(consts)", "(consts (const c (named Never) (call supply)))");
    assert_eq!(
        verdict(&supplied),
        Err(
            "step proof: function supply has result type Never, which is not evidently inhabited"
                .into()
        )
    );
    let wrapped = base.replace(
        "(consts)",
        "(consts (const c (option (named Never)) (ctor Option.None)))",
    );
    assert_eq!(verdict(&wrapped), Ok("check".into()));
}
