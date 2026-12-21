//! Search may inspect lawful structural equalities, but cannot discard the
//! hypothesis or one of the lookup branches. The existing kernel replays it.
use std::{fs, path::Path, process::Command};

#[test]
fn lookup_hypothesis_keeps_the_premise_and_both_branches() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/hypothesis_lookup.av"),
        )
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
    assert_eq!(
        summary["closed_by"]["picked.headOrTail"], "steps",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["picked.cannotForgetTail"], "open",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["picked.cannotForgetPremise"], "open",
        "{summary}"
    );
    let proof = fs::read_to_string(out.path().join("proof_steps/picked.headOrTail.steps")).unwrap();
    assert_eq!(
        aver::proof_kernel::verdict(&proof),
        Ok("picked.headOrTail".into())
    );
}

#[test]
fn cited_boolean_premise_keeps_its_guard_and_arguments() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/cited_bool_premise.av"),
        )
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
    assert_eq!(summary["closed_by"]["boxed.appended"], "steps", "{summary}");
    assert_eq!(
        summary["closed_by"]["boxed.missingAgreement"], "open",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["boxed.differentSuffix"], "open",
        "{summary}"
    );
    let proof = fs::read_to_string(out.path().join("proof_steps/boxed.appended.steps")).unwrap();
    assert_eq!(
        aver::proof_kernel::verdict(&proof),
        Ok("boxed.appended".into())
    );
}

#[test]
fn nested_list_induction_keeps_its_premises() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/nested_conditional_list.av"),
        )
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
    assert_eq!(
        summary["closed_by"]["total.nonnegative"], "steps",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["total.missingGuard"], "open",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["total.strictlyPositive"], "open",
        "{summary}"
    );
    let proof = fs::read_to_string(out.path().join("proof_steps/total.nonnegative.steps")).unwrap();
    assert_eq!(
        aver::proof_kernel::verdict(&proof),
        Ok("total.nonnegative".into())
    );
}
