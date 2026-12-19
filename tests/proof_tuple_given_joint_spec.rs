//! Tuple input transport must preserve result bounds and strict call access.
use std::{fs, path::Path, process::Command};

fn check(source: &str, owner: &str, closed: bool) {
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
    for suffix in ["bounded", "ends"] {
        let law = format!("{owner}.{suffix}");
        assert_eq!(
            summary["closed_by"][&law],
            if closed { "steps" } else { "open" },
            "{summary}"
        );
        if closed {
            let proof =
                fs::read_to_string(output.join(format!("proof_steps/{law}.steps"))).unwrap();
            assert!(
                proof.contains("firstPart"),
                "tuple input was not opened before the continuation"
            );
            assert_eq!(aver::proof_kernel::verdict(&proof), Ok(law));
        }
    }
}

#[test]
fn tuple_inputs_keep_result_and_access_obligations() {
    let source = fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/proof_steps/tuple_given_joint.av"),
    )
    .unwrap();
    check(&source, "consume", true);
    check(
        &source.replace("true -> (stop, xs)", "true -> (stop, List.prepend(9, xs))"),
        "consume",
        false,
    );
    check(
        &source.replace("consume((false, rest))", "consume(first)"),
        "consume",
        false,
    );
}

#[test]
fn tuple_projections_beneath_maxima_keep_every_occurrence() {
    let source = fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/proof_steps/tuple_given_max_joint.av"),
    )
    .unwrap();
    check(&source, "finish", true);
    check(
        &source.replace(
            "true -> (flag, xs)",
            "true -> (flag, List.prepend(ceiling + 1, xs))",
        ),
        "finish",
        false,
    );
    check(
        &source.replace("n - 1, ceiling", "n, ceiling"),
        "finish",
        false,
    );
}
