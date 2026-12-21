//! A cited helper contract must travel with a joint guard, and must be proved.
use std::{fs, process::Command};

#[test]
fn joint_guard_carries_its_recursive_helpers_contract() {
    let source = include_str!("fixtures/proof_steps/joint_guard_helper.av");
    for (text, accepted) in [
        (source.to_string(), true),
        (source.replace("shrinks Int.max(n, 0)", "shrinks 0"), false),
    ] {
        let dir = tempfile::tempdir().unwrap();
        let input = dir.path().join("guard.av");
        let output = dir.path().join("proof");
        fs::write(&input, text).unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_aver"))
            .args(["proof", "--backend", "aver"])
            .arg(&input)
            .arg("-o")
            .arg(&output)
            .output()
            .unwrap();
        let report = String::from_utf8_lossy(&result.stdout);
        assert_eq!(report.contains("ready.ends: closed"), accepted, "{report}");
        for owner in ["left", "right"] {
            for suffix in ["ends", "bounded"] {
                let law = format!("{owner}.{suffix}");
                assert_eq!(
                    report.contains(&format!("{law}: closed by steps")),
                    accepted,
                    "{report}\n{}",
                    String::from_utf8_lossy(&result.stderr)
                );
                if accepted {
                    let proof = fs::read_to_string(output.join(format!("proof_steps/{law}.steps")))
                        .unwrap();
                    assert!(proof.contains("(joint "), "{proof}");
                    assert!(proof.contains("(shrink ready "), "{proof}");
                    assert_eq!(aver::proof_kernel::verdict(&proof), Ok(law));
                }
            }
        }
    }
}
