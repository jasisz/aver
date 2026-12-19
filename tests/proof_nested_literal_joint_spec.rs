//! Nested literal splits retain the default arm and strict recursive access.
use std::{fs, path::Path, process::Command};

fn check(source: &str, closed: bool) {
    let temp = tempfile::tempdir().unwrap();
    let input = temp.path().join("case.av");
    let output = temp.path().join("proof");
    fs::write(&input, source).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(&input)
        .arg("-o")
        .arg(&output)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&result.stdout);
    let summary: serde_json::Value = serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&result.stderr))),
    )
    .unwrap();
    for law in ["consume.bounded", "consume.ends"] {
        assert_eq!(
            summary["closed_by"][law],
            if closed { "steps" } else { "open" },
            "{summary}"
        );
        if closed {
            let proof =
                fs::read_to_string(output.join(format!("proof_steps/{law}.steps"))).unwrap();
            assert_eq!(aver::proof_kernel::verdict(&proof), Ok(law.into()));
        }
    }
}

#[test]
fn literal_fields_keep_default_results_and_strict_access() {
    let source = fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/proof_steps/nested_literal_joint.av"),
    )
    .unwrap();
    check(&source, true);
    // At [9], the default adds an element and violates the result bound.
    check(
        &source.replace("_ -> []", "_ -> List.prepend(9, xs)"),
        false,
    );
    // The first recursive call would use the original input.
    check(
        &source.replace("consume(consume(rest))", "consume(consume(xs))"),
        false,
    );
}
