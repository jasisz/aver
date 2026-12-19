//! An unrelated list computation must not hide a bounded child container.
//! Single cited modal equalities retain their child premise and shared values.
use std::{fs, path::Path, process::Command};

#[test]
fn nested_maps_with_computed_histories_use_checked_modal_equalities() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/nested_history_input.av"),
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
    for key in [
        "allAgree.parts",
        "every.duplicates",
        "change.sureStep",
        "change.possibleStep",
        "change.duplicated",
        "wrapper.followsActualCall",
    ] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let text = fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(key.into()));
    }
    for key in ["wrapper.addedObservation", "change.changedChild"] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}
