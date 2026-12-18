//! Nested builtin sum matches use the existing constructor-case step.
use std::{fs, path::Path, process::Command};

#[path = "support/lean_required.rs"]
mod lean_required;

fn run(fixture: &str, out: &Path, backend: &str) -> serde_json::Value {
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", backend, "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps")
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
fn nested_builtin_sums_close_in_kernel() {
    let out = tempfile::tempdir().unwrap();
    let summary = run("nested_builtin_sums.av", out.path(), "aver");
    assert_eq!(summary["passed"], true, "{summary}");
    for key in ["optional.zero", "result.zero", "visit.ends", "visits.ends"] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let script =
            fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&script), Ok(key.to_string()));
    }
}

#[test]
fn nested_builtin_sums_cannot_skip_false_branches() {
    let out = tempfile::tempdir().unwrap();
    let summary = run("nested_builtin_sums_refused.av", out.path(), "aver");
    assert_eq!(summary["passed"], false, "{summary}");
    for key in [
        "optional.notAlwaysZero",
        "result.notAlwaysZero",
        "increasing.doesNotEnd",
    ] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}

#[test]
fn nested_builtin_sums_export_without_sorries() {
    if !lean_required::lake_available() {
        return;
    }
    let out = tempfile::tempdir().unwrap();
    let summary = run("nested_builtin_sums.av", out.path(), "lean");
    assert_eq!(summary["passed"], true, "{summary}");
    assert_eq!(summary["sorries"], 0, "{summary}");
    let lean = fs::read_to_string(out.path().join("NestedBuiltinSums.lean")).unwrap();
    assert!(lean.contains("__aver_termination_"), "{lean}");
    assert!(!lean.contains("partial def visit"), "{lean}");
}
