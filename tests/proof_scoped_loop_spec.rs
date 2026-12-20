//! A foreign function with the same name must not create a local proof loop.
use std::{fs, process::Command};

const REMOTE: &str = "module Remote\n    exposes [gate]\n\nfn gate(x: Bool) -> Bool\n    x\n";
const LOCAL: &str = r#"module Local
    exposes [gate, all]
    depends [Remote]

fn gate(xs: List<Bool>) -> Bool
    Bool.and(true, all(xs))

fn all(xs: List<Bool>) -> Bool
    match xs
        [] -> true
        [x, ..rest] -> Bool.and(Remote.gate(x), all(rest))

verify gate law isAll
    given xs: List<Bool> = [[], [true], [false]]
    using []
    gate(xs) => all(xs)

verify gate law wrongAnswer
    given xs: List<Bool> = [[]]
    using []
    gate(xs) => false
"#;

fn check(local: &str, accepted: bool) {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("remote.av"), REMOTE).unwrap();
    fs::write(directory.path().join("local.av"), local).unwrap();
    let input = directory.path().join("main.av");
    fs::write(&input, "module Main\n    depends [Local]\n").unwrap();
    let output = directory.path().join("proof");
    let result = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--module-root"])
        .arg(directory.path())
        .arg(&input)
        .arg("-o")
        .arg(&output)
        .output()
        .unwrap();
    let report = String::from_utf8_lossy(&result.stdout);
    assert!(
        result.status.success(),
        "{report}\n{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert_eq!(
        report.contains("Local.gate.isAll: closed by steps"),
        accepted,
        "{report}"
    );
    assert!(
        !report.contains("Local.gate.wrongAnswer: closed"),
        "{report}"
    );
    if accepted {
        let proof = fs::read_to_string(output.join("proof_steps/Local.gate.isAll.steps")).unwrap();
        assert_eq!(
            aver::proof_kernel::verdict(&proof),
            Ok("Local.gate.isAll".to_string())
        );
    }
}

#[test]
fn foreign_same_name_is_not_a_local_cycle() {
    check(LOCAL, true);
}

#[test]
fn real_non_decreasing_local_cycle_is_still_refused() {
    check(&LOCAL.replace("Remote.gate(x)", "gate(xs)"), false);
}
