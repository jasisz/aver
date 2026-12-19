//! Reuse the kernel's existing polymorphic inequality rule. No new facts.
use std::{fs, path::Path, process::Command};

#[test]
fn inequality_complements_decidable_equality_and_keeps_refusals() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/decidable_inequality.av"),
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
        "different.negated",
        "different.fromNotEq",
        "different.toNotEq",
        "different.swapped",
        "numbers.nonempty",
        "numbers.emptyOnLeft",
        "numbers.consIsNotEmpty",
        "numbers.emptyConsContradicts",
        "optional.negated",
        "rows.negated",
    ] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let text = fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(key.into()));
    }
    for key in [
        "different.missingPremise",
        "different.wrongPolarity",
        "floats.notLawfulEquality",
        "numbers.consCanEqualCons",
    ] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}
