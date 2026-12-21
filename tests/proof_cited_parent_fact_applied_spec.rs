//! Check the proof node, not merely the script's table of available laws.
use aver::ir::proof_steps::read::{Sx, parse};
use std::{fs, process::Command};

fn is_atom(sx: &Sx, text: &str) -> bool {
    matches!(sx, Sx::Atom(atom) if atom == text)
}

fn applies_member(sx: &Sx) -> bool {
    let Sx::List(xs) = sx else { return false };
    (xs.len() == 4 && is_atom(&xs[0], "law") && is_atom(&xs[1], "allPositive.first"))
        || xs.iter().any(applies_member)
}

#[test]
fn missing_law_argument_is_recovered_from_a_proved_parent_premise() {
    let source = include_str!("fixtures/proof_steps/cited_parent_fact_applied.av");
    let (parent, selected) = source
        .split_once("verify allPositive law selected")
        .unwrap();
    for (text, accepted) in [
        (source.to_string(), true),
        (
            format!(
                "{parent}verify allPositive law selected{}",
                selected.replace("    when allPositive(List.concat(xs, extra))\n", "")
            ),
            false,
        ),
        (
            source.replace("allPositive(xs) holds", "Bool.not(allPositive(xs)) holds"),
            false,
        ),
    ] {
        let dir = tempfile::tempdir().unwrap();
        let input = dir.path().join("parent.av");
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
        assert_eq!(
            report.contains("allPositive.selected: closed by steps"),
            accepted,
            "{report}\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        if accepted {
            let proof =
                fs::read_to_string(output.join("proof_steps/allPositive.selected.steps")).unwrap();
            let Sx::List(parts) =
                aver::ir::proof_steps::shared::expand(parse(&proof).unwrap()).unwrap()
            else {
                panic!("expected a script")
            };
            let body = parts
                .iter()
                .find_map(|part| match part {
                    Sx::List(xs) if xs.len() == 2 && is_atom(&xs[0], "proof") => Some(&xs[1]),
                    _ => None,
                })
                .expect("the script has a proof body");
            assert!(
                applies_member(body),
                "the premise law was not applied: {proof}"
            );
            assert_eq!(
                aver::proof_kernel::verdict(&proof),
                Ok("allPositive.selected".into())
            );
        }
    }
}
