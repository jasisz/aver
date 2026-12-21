//! A failed member must not hide another failed joint body or publish any law.
use std::{fs, process::Command};

#[test]
fn every_joint_body_is_attempted_before_a_group_is_refused() {
    let source = include_str!("fixtures/proof_steps/joint_diagnostics.av");
    for (text, failures) in [
        (source.to_string(), vec![]),
        (source.replace("left(rest)", "left(xs)"), vec!["left"]),
        (
            source
                .replace("left(rest)", "left(xs)")
                .replace("right(rest)", "right(xs)"),
            vec!["left", "right"],
        ),
    ] {
        let directory = tempfile::tempdir().unwrap();
        let input = directory.path().join("case.av");
        let output = directory.path().join("proof");
        fs::write(&input, text).unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_aver"))
            .env("AVER_STEPS_DEBUG", "1")
            .args(["proof", "--backend", "aver"])
            .arg(input)
            .arg("-o")
            .arg(&output)
            .output()
            .unwrap();
        let report = String::from_utf8_lossy(&result.stdout);
        let diagnostics = String::from_utf8_lossy(&result.stderr);
        for owner in ["left", "right"] {
            assert!(
                diagnostics.contains(&format!("joint: {owner}.jointBody: search")),
                "{diagnostics}"
            );
            let status = if failures.contains(&owner) {
                "open"
            } else {
                "closed"
            };
            assert!(
                diagnostics.contains(&format!("joint: {owner}.jointBody: {status} after")),
                "{diagnostics}"
            );
            for suffix in ["bounded", "ends"] {
                let law = format!("{owner}.{suffix}");
                if failures.is_empty() {
                    assert!(
                        report.contains(&format!("{law}: closed by steps")),
                        "{report}"
                    );
                    let proof = fs::read_to_string(output.join(format!("proof_steps/{law}.steps")))
                        .unwrap();
                    assert_eq!(aver::proof_kernel::verdict(&proof), Ok(law));
                } else {
                    assert!(!report.contains(&format!("{law}: closed")), "{report}");
                }
            }
            assert_eq!(
                report.contains(&format!("joint goal {owner}.jointBody remains open")),
                failures.contains(&owner),
                "{report}"
            );
        }
    }
}
