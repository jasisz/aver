//! Nested equality uses the existing checked reflection rule and a structural
//! Lean comparison. Float and missing premises must still be refused.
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
fn nested_records_and_sequence_equality_reflect_in_the_kernel() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(
        "proof_steps/nested_container_equality.av",
        out.path(),
        "aver",
    );
    assert_eq!(summary["passed"], true, "{summary}");
    for key in [
        "sameRows.reflect",
        "sameRows.reflexive",
        "sameList.reflect",
        "sameOptional.reflect",
        "sameInts.reflect",
        "sameMixed.reflect",
    ] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let text = fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(key.into()));
    }
    let original = tempfile::tempdir().unwrap();
    let summary = run("nested_vector_equality_gap.av", original.path(), "aver");
    assert_eq!(summary["closed_by"]["same.values"], "steps", "{summary}");
}

#[test]
fn floats_missing_premises_and_wrong_polarity_stay_open() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(
        "proof_steps/nested_container_equality_refused.av",
        out.path(),
        "aver",
    );
    for key in [
        "same.reflexive",
        "equalTrees.noPremise",
        "equalTrees.wrongPolarity",
    ] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}

#[test]
fn kernel_rechecks_nested_fields_and_the_equality_premise() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(
        "proof_steps/nested_container_equality.av",
        out.path(),
        "aver",
    );
    assert_eq!(summary["passed"], true, "{summary}");
    let text = fs::read_to_string(out.path().join("proof_steps/sameList.reflect.steps")).unwrap();
    let text = aver::ir::proof_steps::shared::unshare(&text).unwrap();
    let floats = text.replace("(Tree.Leaf int)", "(Tree.Leaf float)");
    assert_ne!(floats, text);
    assert!(
        aver::proof_kernel::verdict(&floats)
            .unwrap_err()
            .contains("is not equality")
    );
    let missing = text.replace("(hyp h_steps1)", "(refl (b true))");
    assert_ne!(missing, text);
    assert!(aver::proof_kernel::verdict(&missing).is_err());
}

#[test]
fn same_named_types_in_other_modules_do_not_change_equality() {
    let out = tempfile::tempdir().unwrap();
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/proof_steps/scoped_nested_equality");
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args([
            "proof",
            "--backend",
            "aver",
            "--check-json",
            "--module-root",
        ])
        .arg(&root)
        .arg(root.join("main.av"))
        .arg("-o")
        .arg(out.path())
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let summary: serde_json::Value = serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&output.stderr))),
    )
    .unwrap();
    assert_eq!(summary["closed_by"]["good.reflect"], "steps", "{summary}");
    assert_eq!(summary["closed_by"]["bad.reflexive"], "open", "{summary}");
    let script = fs::read_to_string(out.path().join("proof_steps/good.reflect.steps")).unwrap();
    assert_eq!(
        aver::proof_kernel::verdict(&script),
        Ok("good.reflect".into())
    );
    if lean_required::lake_available() {
        let output = Command::new(env!("CARGO_BIN_EXE_aver"))
            .args([
                "proof",
                "--backend",
                "lean",
                "--check-json",
                "--module-root",
            ])
            .arg(&root)
            .arg(root.join("accepted.av"))
            .arg("-o")
            .arg(out.path().join("lean"))
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&output.stdout);
        let summary: serde_json::Value = serde_json::from_str(
            stdout
                .lines()
                .rev()
                .find(|line| line.starts_with('{'))
                .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&output.stderr))),
        )
        .unwrap();
        assert_eq!(summary["passed"], true, "{summary}");
        assert_eq!(summary["sorries"], 0, "{summary}");
    }
}

#[test]
fn lean_checks_the_structural_comparison_and_its_reflection() {
    if !lean_required::lake_available() {
        return;
    }
    let out = tempfile::tempdir().unwrap();
    let summary = run(
        "proof_steps/nested_container_equality.av",
        out.path(),
        "lean",
    );
    assert_eq!(summary["passed"], true, "{summary}");
    assert_eq!(summary["sorries"], 0, "{summary}");
    let lean = fs::read_to_string(out.path().join("NestedContainerEquality.lean")).unwrap();
    assert!(lean.contains("Tree.__averEqSound"), "{lean}");
    assert!(!lean.contains("Tree.compDecEq"), "{lean}");
    assert!(!lean.contains("native_decide"), "{lean}");
}
