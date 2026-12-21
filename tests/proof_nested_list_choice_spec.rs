//! Nested list patterns use ordinary checked cases, with no new kernel rule.
use std::{fs, path::Path, process::Command};

#[test]
fn nested_list_locals_split_and_false_choices_stay_open() {
    let out = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures/proof_steps/nested_list_choice.av"),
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
    for key in ["fromOption.defaultRow", "choose.definition"] {
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        let text = fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(key.into()));
    }
    for key in ["fromOption.ignoresRow", "choose.ignoresFallback"] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}
