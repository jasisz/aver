//! Existing finite enumeration steps under constructor elimination.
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
fn finite_locals_close_with_existing_kernel_steps() {
    // A split on a value from a tuple or a record now closes most of these
    // directly; the nested and sum-typed locals still need the enumeration.
    let mut enumerated = 0;
    for fixture in ["tuple_bool_split_gap.av", "proof_steps/finite_locals.av"] {
        let out = tempfile::tempdir().unwrap();
        let summary = run(fixture, out.path(), "aver");
        assert_eq!(summary["passed"], true, "{summary}");
        for (key, status) in summary["closed_by"].as_object().unwrap() {
            assert_eq!(status, "steps", "{summary}");
            let script =
                fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
            assert_eq!(aver::proof_kernel::verdict(&script), Ok(key.clone()));
            if script.contains("(enum ") {
                enumerated += 1;
            }
        }
    }
    assert!(
        enumerated >= 2,
        "the enumeration of finite locals went unused"
    );
}

#[test]
fn finite_locals_require_every_branch_and_do_not_enumerate_ints() {
    let out = tempfile::tempdir().unwrap();
    let summary = run("proof_steps/finite_locals_refused.av", out.path(), "aver");
    assert_eq!(summary["passed"], false, "{summary}");
    for key in [
        "choose.notAlwaysPositive",
        "chooseSum.notAlwaysNonnegative",
        "integer.notAlwaysNonnegative",
    ] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}

#[test]
fn finite_locals_export_to_lean_without_sorries() {
    if !lean_required::lake_available() {
        return;
    }
    let out = tempfile::tempdir().unwrap();
    let summary = run("proof_steps/finite_locals.av", out.path(), "lean");
    assert_eq!(summary["passed"], true, "{summary}");
    assert_eq!(summary["sorries"], 0, "{summary}");
    let lean = fs::read_to_string(out.path().join("FiniteLocals.lean")).unwrap();
    assert!(lean.contains("Prod.casesOn"), "{lean}");
    assert!(lean.contains("__aver_termination_"), "{lean}");
}
