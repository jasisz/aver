//! A known parent supplies only the conjunction fields proved by its equation.
use std::{fs, process::Command};

#[test]
fn known_parent_conjuncts_help_guards_without_admitting_bad_calls() {
    for source in [
        include_str!("fixtures/proof_steps/cited_parent_conjunct.av"),
        include_str!("fixtures/proof_steps/cited_parent_joint.av"),
        include_str!("fixtures/proof_steps/cited_parent_alias_joint.av"),
        include_str!("fixtures/proof_steps/cited_parent_premise_joint.av"),
        include_str!("fixtures/proof_steps/cited_parent_two_premises_joint.av"),
    ] {
        for (text, accepted) in [
            (source.to_string(), true),
            (
                source
                    .replace("consume(one)", "consume(word)")
                    .replace("fuel - 1", "fuel"),
                false,
            ),
            (
                source
                    .replace(
                        "good(Tree.Pair(one, two)) => Bool.and(good(one), good(two))",
                        "good(Tree.Pair(one, two)) => Bool.and(good(one), Bool.not(good(two)))",
                    )
                    .replace("good(one) holds", "Bool.not(good(one)) holds")
                    .replace(
                        "permitted(one, flag) holds",
                        "Bool.not(permitted(one, flag)) holds",
                    ),
                false,
            ),
        ] {
            let dir = tempfile::tempdir().unwrap();
            let input = dir.path().join("case.av");
            let output = dir.path().join("proof");
            fs::write(&input, text).unwrap();
            let result = Command::new(env!("CARGO_BIN_EXE_aver"))
                .args(["proof", "--backend", "aver"])
                .arg(input)
                .arg("-o")
                .arg(&output)
                .output()
                .unwrap();
            let report = String::from_utf8_lossy(&result.stdout);
            assert_eq!(
                report.contains("consume.ends: closed by steps"),
                accepted,
                "{report}\n{}",
                String::from_utf8_lossy(&result.stderr)
            );
            if accepted {
                let proof =
                    fs::read_to_string(output.join("proof_steps/consume.ends.steps")).unwrap();
                // The proofs of the fixtures with `good.first` open `good`
                // instead, and a script lists only the laws it applies.
                if source.contains("law pairFields") {
                    assert!(proof.contains("(law good.pairFields"), "{proof}");
                }
                if source.contains("law bounded") {
                    assert!(proof.contains("(joint "), "{proof}");
                }
                assert_eq!(
                    aver::proof_kernel::verdict(&proof),
                    Ok("consume.ends".to_string())
                );
            }
        }
    }

    // Inferring the missing child from one premise must not assume the other.
    let source = include_str!("fixtures/proof_steps/cited_parent_two_premises_joint.av");
    let dir = tempfile::tempdir().unwrap();
    let input = dir.path().join("missing_premise.av");
    fs::write(
        &input,
        source.replace(
            "consume(one, fuel - 1, flag)",
            "consume(one, fuel - 1, false)",
        ),
    )
    .unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver"])
        .arg(&input)
        .arg("-o")
        .arg(dir.path().join("proof"))
        .output()
        .unwrap();
    let report = String::from_utf8_lossy(&result.stdout);
    assert!(
        !report.contains("consume.ends: closed by steps"),
        "{report}"
    );
}
