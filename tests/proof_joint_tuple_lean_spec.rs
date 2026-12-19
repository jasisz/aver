//! Joint tuple matches/results are re-proved in Lean; false claims stay open.
use std::{fs, path::PathBuf, process::Command};

#[test]
fn tuple_joint_acceptance_and_refusal_in_lean() {
    let Some(lean) = std::env::var_os("AVER_LOCAL_LEAN").map(PathBuf::from) else {
        return;
    };
    assert!(lean.is_absolute() && lean.is_file());
    let bin = lean.parent().unwrap();
    for (source, from, to) in [
        (
            include_str!("fixtures/proof_steps/tuple_given_joint.av").to_string(),
            "consume((false, rest))",
            "consume((false, xs))",
        ),
        (
            include_str!("fixtures/proof_steps/tuple_literal_joint.av").to_string(),
            "consume((false, rest))",
            "consume((false, xs))",
        ),
        (
            include_str!("fixtures/proof_steps/sum_result_joint.av").to_string(),
            "consume(Packet.Next(rest))",
            "consume(Packet.Next(xs))",
        ),
        (
            include_str!("fixtures/proof_steps/sum_result_joint.av").replace("Packet", "Input"),
            "consume(Input.Next(rest))",
            "consume(Input.Next(xs))",
        ),
    ] {
        for (text, accepted) in [
            (source.to_string(), true),
            (source.replace(from, to), false),
            (
                source.replace("List.len(unread(first)) holds", "0 holds"),
                false,
            ),
        ] {
            let directory = tempfile::tempdir().unwrap();
            let input = directory.path().join("case.av");
            let output = directory.path().join("proof");
            fs::write(&input, text).unwrap();
            let result = Command::new(env!("CARGO_BIN_EXE_aver"))
                .args(["proof", "--backend", "lean", "--check-json"])
                .arg(input)
                .arg("-o")
                .arg(&output)
                .env("PATH", format!("{}:/usr/bin:/bin", bin.display()))
                .output()
                .unwrap();
            let report = String::from_utf8_lossy(&result.stdout);
            let manifest: serde_json::Value = serde_json::from_str(
                &fs::read_to_string(output.join("proof_manifest.json")).unwrap(),
            )
            .unwrap();
            for law in ["consume.bounded", "consume.ends"] {
                let record = manifest["laws"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .find(|r| r["law"] == law);
                if !accepted && record.is_none() {
                    continue;
                }
                let record =
                    record.unwrap_or_else(|| panic!("missing {law}: {manifest}\n{report}"));
                assert_eq!(
                    record["tier"] == "universal",
                    accepted,
                    "{record}\n{report}"
                );
                if accepted {
                    assert!(
                        record["axioms"]
                            .as_array()
                            .unwrap()
                            .iter()
                            .all(|a| matches!(
                                a.as_str(),
                                Some("propext" | "Classical.choice" | "Quot.sound")
                            )),
                        "{record}"
                    );
                }
            }
            if accepted {
                assert!(result.status.success(), "{report}");
            }
        }
    }
}
