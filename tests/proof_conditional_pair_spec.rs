//! A looping equality may be applied once to a goal, with both sides binding
//! its parameters. The original guard and shared parameters remain mandatory.
use std::{fs, path::Path, process::Command};

#[test]
fn conditional_pair_application_preserves_guards_and_shared_givens() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/conditional_pair_application.av"),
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
            .find(|l| l.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}")),
    )
    .unwrap();
    assert_eq!(summary["closed_by"]["agrees.answers"], "steps", "{summary}");
    assert_eq!(summary["closed_by"]["boxed.agreed"], "steps", "{summary}");
    assert_eq!(
        summary["closed_by"]["boxed.missingGuard"], "open",
        "{summary}"
    );
    assert_eq!(
        summary["closed_by"]["boxed.changedWord"], "open",
        "{summary}"
    );
    let text = fs::read_to_string(out.path().join("proof_steps/boxed.agreed.steps")).unwrap();
    assert!(text.contains("(law agrees.answers "), "{text}");
    assert_eq!(
        aver::proof_kernel::verdict(&text),
        Ok("boxed.agreed".into())
    );
}
