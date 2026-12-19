//! A call and a match are logical values even when the function never returns or no arm
//! applies, so the kernel accepts them only at types that visibly have a value. Without that,
//! a type with no values gets one, and two laws about it give `true = false`.
use aver::proof_kernel::verdict;

fn script(ret: &str, sums: &str, recs: &str, defined: bool) -> String {
    let (defs, sigs) = if defined {
        (format!("(def f ((x {ret})) {ret} () (v x))"), String::new())
    } else {
        (String::new(), format!("(f () {ret} ())"))
    };
    format!(
        "(steps 22 (obligation check (plain) () (none) (i 0) (i 0))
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
}

#[test]
fn a_module_constant_cannot_be_its_own_value() {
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
    assert!(why.contains("cyclic declaration"), "{why}");
    let wrapped = base.replace(
        "(consts)",
        "(consts (const c (option (named Never)) (ctor Option.None)))",
    );
    assert_eq!(verdict(&wrapped), Ok("check".into()));
}

/// Both laws hold of every value of `Never`, which has none. Cited at `term` they give
/// `true = false`, so no term may have that type.
fn contradiction(term: &str, sigs: &str) -> String {
    format!(
        "(steps 22 (obligation yes.boom (plain) () (none) (b true) (b false))
        (defs) (consts) (sums (sum Never eq (Never.Again (named Never)))) (recs)
        (sigs (yes ((named Never)) bool ()) {sigs})
        (shrinks) (laws (law yes.isTrue (plain) ((t (named Never))) (none) (call yes (v t)) (b true))
              (law yes.isFalse (plain) ((t (named Never))) (none) (call yes (v t)) (b false)))
        (proof (trans ((b true) (call yes {term}) (b false))
            (symm (law yes.isTrue ((t {term})))) (law yes.isFalse ((t {term}))))))"
    )
}

#[test]
fn no_term_supplies_a_value_to_an_empty_type() {
    const HEAD: &str = "(match (list) (arm (pcons h t) (v h)))";
    for (term, sigs) in [
        (
            "(call bad (i 0))".to_string(),
            "(bad (int) (named Never) ())",
        ),
        (HEAD.to_string(), ""),
        (
            "(match (ctor Option.None) (arm (pc Option.Some x) (v x)))".to_string(),
            "",
        ),
        (
            "(match (call box (i 0)) (arm (pc Option.Some x) (v x)))".to_string(),
            "(box (int) (option (named Never)) ())",
        ),
        (
            "(match (tuple (ctor Option.None) (i 0)) (arm (pt (pc Option.Some x) (pw)) (v x)))"
                .to_string(),
            "",
        ),
        (format!("(match (i 0) (arm (pl (i 1)) {HEAD}))"), ""),
        (
            format!(
                "(match (ctor Option.None) (arm (pc Option.Some x) (v x)) (arm (pc Option.None) {HEAD}))"
            ),
            "",
        ),
        ("(match (i 0))".to_string(), ""),
    ] {
        let why = verdict(&contradiction(&term, sigs)).expect_err(&term);
        assert!(
            why.contains("not evidently inhabited") || why.contains("no arms"),
            "{term}: {why}"
        );
    }
}
