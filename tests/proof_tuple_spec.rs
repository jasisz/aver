//! One-case tuple elimination in ordinary laws and termination obligations.
//! Malformed scripts go directly to the kernel, bypassing proof search.
use std::{fs, path::Path, process::Command};

#[path = "support/lean_required.rs"]
mod lean_required;

fn run(fixture: &str, out: &Path, backend: &str) -> serde_json::Value {
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", backend, "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures")
                .join(fixture),
        )
        .arg("-o")
        .arg(out)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&output.stderr))),
    )
    .unwrap()
}

#[test]
fn tuple_laws_and_termination_close_in_the_kernel() {
    for (fixture, laws) in [
        ("shrinks_tuple_gap.av", vec!["walk.ends"]),
        ("shrinks_tuple_using.av", vec!["walk.ends"]),
        (
            "proof_steps/tuple_cases.av",
            vec![
                "keep.identity",
                "turn.roundtrip",
                "keepFour.identity",
                "keepData.identity",
                "keepNested.identity",
                "last.same",
            ],
        ),
    ] {
        let out = tempfile::tempdir().unwrap();
        let summary = run(fixture, out.path(), "aver");
        assert_eq!(summary["passed"], true, "{summary}");
        for key in laws {
            assert_eq!(summary["closed_by"][key], "steps", "{summary}");
            let script =
                fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
            assert!(script.contains("case tuple"), "{script}");
            assert_eq!(aver::proof_kernel::verdict(&script), Ok(key.into()));
        }
    }
}

#[test]
fn tuple_fields_do_not_prove_false_laws() {
    let out = tempfile::tempdir().unwrap();
    let summary = run("proof_steps/tuple_cases_refused.av", out.path(), "aver");
    assert_eq!(summary["passed"], false, "{summary}");
    for key in ["first.notAlwaysZero", "first.notAlwaysSecond"] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}

fn kernel_script(types: &str, lhs: &str, rhs: &str, proof: &str) -> String {
    format!(
        "(steps {} (obligation tuple.identity (plain) ((pair (tuple {types}))) (none) {lhs} {rhs})
         (defs (def keep ((pair (tuple {types}))) (tuple {types}) ()
           (match (v pair) (arm (pt (pv first) (pv second)) (tuple (v first) (v second))))))
         (consts) (sums) (recs) (sigs) (shrinks) (laws) (proof {proof}))",
        aver::ir::proof_steps::FORMAT_VERSION,
    )
}

#[test]
fn kernel_derives_tuple_field_types_and_checks_every_position() {
    let script = kernel_script(
        "int int",
        "(call keep (v pair))",
        "(v pair)",
        "(split (v pair) h () (case tuple (x y)
          (trans ((call keep (v pair)) (tuple (v x) (v y)) (v pair))
            (unfold keep 1 ((v pair)) ((v x) (v y)) (hyp h)) (symm (hyp h)))))",
    );
    assert_eq!(
        aver::proof_kernel::verdict(&script),
        Ok("tuple.identity".into())
    );
    for (from, to, reason) in [
        (
            "case tuple (x y)",
            "case tuple (x)",
            "binds 1 names for 2 fields",
        ),
        (
            "case tuple (x y)",
            "case tuple (x y z)",
            "binds 3 names for 2 fields",
        ),
        ("case tuple (x y)", "case tuple (x x)", "not fresh"),
        ("case tuple (x y)", "case tuple (pair y)", "not fresh"),
        ("((v x) (v y)) (hyp h)", "((v y) (v x)) (hyp h)", ""),
        ("((v x) (v y)) (hyp h)", "((v x) (v x)) (hyp h)", ""),
    ] {
        let changed = script.replace(from, to);
        assert_ne!(changed, script);
        let error = aver::proof_kernel::verdict(&changed).unwrap_err();
        assert!(error.contains(reason), "{error}");
    }
    let wrong_type = kernel_script(
        "bool int",
        "(i 0)",
        "(i 0)",
        "(split (v pair) h () (case tuple (x y) (ring (op + (v x) (i 0)) (v x))))",
    );
    let error = aver::proof_kernel::verdict(&wrong_type).unwrap_err();
    assert!(error.contains("Bool"), "{error}");
}

#[test]
fn tuple_elimination_exports_to_lean_without_sorries() {
    if !lean_required::lake_available() {
        return;
    }
    for (fixture, module) in [
        ("shrinks_tuple_gap.av", "ShrinksTupleGap"),
        ("shrinks_tuple_using.av", "ShrinksTupleUsing"),
        ("proof_steps/tuple_cases.av", "TupleCases"),
    ] {
        let out = tempfile::tempdir().unwrap();
        let summary = run(fixture, out.path(), "lean");
        assert_eq!(summary["passed"], true, "{summary}");
        assert_eq!(summary["sorries"], 0, "{summary}");
        let lean = fs::read_to_string(out.path().join(format!("{module}.lean"))).unwrap();
        // The small countdown already has an automatic termination lowering.
        // The transformed list requires the explicit shrinks step proof.
        if module != "ShrinksTupleGap" {
            assert!(lean.contains("Prod.casesOn"), "{lean}");
        }
        if module == "ShrinksTupleUsing" {
            assert!(lean.contains("__aver_termination_"), "{lean}");
        }
    }
}
