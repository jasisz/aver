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
