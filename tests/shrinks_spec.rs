#[path = "support/aver_cmd.rs"]
mod aver_cmd;

use aver_cmd::format_output;
use std::path::PathBuf;
use std::process::Command;

fn proof(fixture: &str) -> String {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join(fixture);
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .arg("proof")
        .arg(path)
        .arg("--backend")
        .arg("aver")
        .env("NO_COLOR", "1")
        .output()
        .expect("expected the Aver proof backend to run");
    assert!(output.status.success(), "{}", format_output(&output));
    format_output(&output)
}

fn verify(fixture: &str) -> (bool, String) {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join(fixture);
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .arg("verify")
        .arg(path)
        .env("NO_COLOR", "1")
        .output()
        .expect("expected Aver verify to run");
    (output.status.success(), format_output(&output))
}

fn assert_closed(report: &str, laws: &[&str]) {
    for law in laws {
        assert!(
            report.contains(&format!("{law}: closed")),
            "expected {law} to close:\n{report}"
        );
    }
}

#[test]
fn guarded_countdown_shrinks_closes_and_opens_the_function() {
    let report = proof("shrinks_count.av");
    assert_closed(&report, &["count.ends", "count.atLimit"]);
}

#[test]
fn three_function_cycle_with_explicit_steps_closes() {
    let report = proof("shrinks_mutual_three.av");
    assert_closed(
        &report,
        &["first.ends", "second.ends", "third.ends", "first.atZero"],
    );
}

#[test]
fn fixed_point_restart_uses_the_lexicographic_measure() {
    let report = proof("shrinks_fixed_point.av");
    assert_closed(&report, &["grow.ends", "grown.ends", "joined.ends"]);
}

#[test]
fn termination_combines_list_and_bool_splits_with_helper_unfolding() {
    let report = proof("shrinks_split_cases.av");
    assert_closed(&report, &["walk.ends"]);
    assert!(
        !report.contains("stuck.ends: closed"),
        "the restart that preserves every entry must stay open:\n{report}"
    );
}

#[test]
fn invalid_measures_do_not_close() {
    let report = proof("shrinks_rejections.av");
    for law in [
        "unchanged.ends",
        "mutualA.ends",
        "mutualB.ends",
        "belowZero.ends",
        "movingBound.ends",
        "hidden.ends",
        "lostWhen.ends",
        "mismatchA.ends",
        "mismatchB.ends",
        "helperMeasured.ends",
        "samplesOnly.ends",
        "restart.ends",
    ] {
        assert!(
            !report.contains(&format!("{law}: closed")),
            "invalid law {law} unexpectedly closed:\n{report}"
        );
    }
    assert!(
        report.contains("entry count mismatch"),
        "the group mismatch should be named:\n{report}"
    );
    assert!(
        report.contains("terminating measure helper") || report.contains("helperLoop"),
        "the divergent helper should be named:\n{report}"
    );
}

#[test]
fn declared_samples_check_calls_guards_and_concrete_measure_values() {
    let (success, report) = verify("shrinks_samples.av");
    assert!(!success, "the two bad sample laws must fail:\n{report}");
    assert!(
        report.contains("call1@") && report.contains("entry1"),
        "the recursive call place and entry should be named:\n{report}"
    );
    assert!(
        report.contains("(false, 2, 2)"),
        "the unchanged call should report pass flag, before, and after:\n{report}"
    );
    assert!(
        report.contains("guard") && report.contains("(false, 1, 0)"),
        "the failed inner guard should report before and after:\n{report}"
    );
}

#[test]
fn termination_uses_only_closed_explicit_citations() {
    let report = proof("shrinks_using.av");
    assert_closed(&report, &["turned.length", "drain.ends"]);
    for key in ["bare.ends", "wrong.ends", "openCitation.ends"] {
        assert!(!report.contains(&format!("{key}: closed")), "{report}");
    }
    assert!(
        report.contains("turned.falseLength has no closed proof"),
        "{report}"
    );
}

#[test]
fn termination_rejects_source_scc_and_citation_cycles() {
    let dir = tempfile::tempdir().unwrap();
    for (using, helper_using, message, source_valid) in [
        ("peer.reflexive", "", "no shrinks contract", true),
        (
            "helper.identity",
            "    using [drain.ends]\n",
            "cyclic 'using'",
            false,
        ),
    ] {
        let source = format!(
            "module Refused\n    intent = \"Refused termination citations.\"\n    effects []\n\nfn drain(xs: List<Int>) -> Int\n    match xs\n        [] -> 0\n        [_, ..rest] -> peer(rest)\n\nfn peer(xs: List<Int>) -> Int\n    drain(xs)\n\nverify peer law reflexive\n    given xs: List<Int> = [[]]\n    peer(xs) => peer(xs)\n\nfn helper(n: Int) -> Int\n    n\n\nverify helper law identity\n    given n: Int = [0]\n{helper_using}    helper(n) => n\n\nverify drain law ends\n    using [{using}]\n    shrinks List.len(xs)\n"
        );
        let path = dir.path().join("refused.av");
        std::fs::write(&path, source).unwrap();
        let out = Command::new(env!("CARGO_BIN_EXE_aver"))
            .args(["proof", "--backend", "aver"])
            .arg(path)
            .output()
            .unwrap();
        assert_eq!(
            out.status.success(),
            source_valid,
            "{}",
            format_output(&out)
        );
        assert!(
            format_output(&out).contains(message),
            "{}",
            format_output(&out)
        );
    }
}

#[test]
fn kernel_checks_termination_citation_closure_independently() {
    let dir = tempfile::tempdir().unwrap();
    let source =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/shrinks_using_closed.av");
    let out = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver"])
        .arg(source)
        .arg("-o")
        .arg(dir.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", format_output(&out));
    let read = |key| {
        let text =
            std::fs::read_to_string(dir.path().join(format!("proof_steps/{key}.steps"))).unwrap();
        aver::ir::proof_steps::shared::unshare(&text).unwrap()
    };
    let root = read("drain.ends");
    let helper = read("turned.length");
    let check = aver::proof_kernel::termination_citations;
    assert_eq!(
        check(&root, std::slice::from_ref(&helper)),
        Ok("drain.ends".into())
    );
    assert!(check(&root, &[]).unwrap_err().contains("no closed proof"));
    // The statement is unchanged; changing its source owner to the recursive
    // function must be refused even though the helper proof still checks.
    let own_root = root.replace("turned.length", "drain.reflexive");
    let own_helper = helper.replace("turned.length", "drain.reflexive");
    assert!(
        aver::proof_kernel::verdict(&own_root)
            .unwrap_err()
            .contains("same recursive component")
    );
    assert!(
        check(&own_root, &[own_helper])
            .unwrap_err()
            .contains("same recursive component")
    );
    // A transitive edge back to the termination is forbidden regardless of
    // whether it appears as an applied rewrite or as unfolding evidence.
    let ob_start = root.find("(obligation ").unwrap();
    let bytes = root.as_bytes();
    let mut depth = 0;
    let mut end = ob_start;
    for (i, b) in bytes.iter().enumerate().skip(ob_start) {
        if *b == b'(' {
            depth += 1;
        }
        if *b == b')' {
            depth -= 1;
            if depth == 0 {
                end = i + 1;
                break;
            }
        }
    }
    let citation = root[ob_start..end].replacen("(obligation ", "(law ", 1);
    let dependent = helper.replacen("(laws", &format!("(laws {citation}"), 1);
    assert!(
        check(&root, &[dependent, root.clone()])
            .unwrap_err()
            .contains("same recursive component")
    );
}

#[path = "support/lean_required.rs"]
mod lean_required;

#[test]
fn termination_citation_proof_exports_to_lean() {
    if !lean_required::lake_available() {
        return;
    }
    let dir = tempfile::tempdir().unwrap();
    let source =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/shrinks_using_closed.av");
    let out = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "lean", "--check-json"])
        .arg(source)
        .arg("-o")
        .arg(dir.path())
        .output()
        .unwrap();
    let report = format_output(&out);
    let summary: serde_json::Value = serde_json::from_str(
        report
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{report}")),
    )
    .unwrap();
    assert_eq!(summary["passed"], true, "{report}");
    assert_eq!(summary["sorries"], 0, "{report}");
    let lean = std::fs::read_to_string(dir.path().join("ShrinksUsing.lean")).unwrap();
    assert!(lean.contains("__aver_termination_"), "{lean}");
    assert!(!lean.contains("partial def"), "{lean}");
}

/// A termination law with samples is reported by the blocks that ran, and only
/// one without samples is called untested.
#[test]
fn only_a_termination_law_without_samples_is_untested() {
    let source = r#"module Sampled
    intent = "One termination law with samples, one without."

fn up(i: Int, limit: Int) -> Int
    match i < limit
        true -> up(i + 1, limit)
        false -> limit

verify up law ends
    given i: Int = [0, 2]
    given limit: Int = [3]
    when i <= limit
    shrinks limit - i

fn bare(i: Int, limit: Int) -> Int
    match i < limit
        true -> bare(i + 1, limit)
        false -> limit

verify bare law ends
    when i <= limit
    shrinks limit - i
"#;
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("sampled.av");
    std::fs::write(&file, source).unwrap();
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_aver"))
        .arg("verify")
        .arg(&file)
        .output()
        .unwrap();
    let text = String::from_utf8_lossy(&out.stdout);
    let untested: Vec<&str> = text.lines().filter(|l| l.contains("untested")).collect();
    assert_eq!(untested.len(), 1, "{text}");
    assert!(untested[0].contains("bare law ends"), "{text}");
    assert!(text.contains("up law ends.call1"), "{text}");
}
