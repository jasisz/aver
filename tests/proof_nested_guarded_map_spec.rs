//! Nested list search emits existing congruence, induction, and subterm steps.
//! The kernel replays the conditional proofs; dropping either guard stays open.
use std::{fs, path::Path, process::Command};

#[test]
fn guarded_nested_maps_keep_element_and_tail_premises() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/nested_guarded_map.av"),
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
        "allNonnegative.parts",
        "change.equalUnderGuard",
        "change.fixedPremise",
        "agrees.mappedEqual",
        "change.preserves",
    ] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let text = fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(key.into()));
    }
    for key in ["change.missingGuard", "change.missingPredicate"] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}
