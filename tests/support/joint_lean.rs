//! Ordinary-project regressions; opt in with a local, absolute Lean executable.
use super::{ACCEPTANCES, aver_cmd, refusals, run};
use serde_json::Value;
use std::path::{Path, PathBuf};
use std::process::Command;

fn toolchain() -> Option<PathBuf> {
    let executable = PathBuf::from(std::env::var_os("AVER_LOCAL_LEAN")?);
    assert!(executable.is_absolute() && executable.is_file());
    assert!(
        !std::fs::symlink_metadata(&executable)
            .unwrap()
            .file_type()
            .is_symlink()
    );
    let bin = executable.parent().unwrap().to_path_buf();
    assert!(bin.join("lake").is_file());
    Some(bin)
}

fn check(
    source: &Path,
    directory: &Path,
    bin: &Path,
    root: Option<&Path>,
) -> (std::process::Output, Option<Value>) {
    let mut command = Command::new(aver_cmd::aver_bin());
    command
        .args(["proof", "--backend", "lean", "--check-json", "--explain"])
        .arg(source)
        .arg("-o")
        .arg(directory)
        // Use the installed executables directly, never an elan download shim.
        .env("PATH", format!("{}:/usr/bin:/bin", bin.display()));
    if let Some(root) = root {
        command.arg("--module-root").arg(root);
    }
    let output = run(command, source, 180);
    let manifest = std::fs::read_to_string(directory.join("proof_manifest.json"))
        .ok()
        .map(|text| serde_json::from_str(&text).unwrap());
    (output, manifest)
}

fn closed(manifest: &Value, law: &str) {
    let record = manifest["laws"]
        .as_array()
        .unwrap()
        .iter()
        .find(|r| r["law"] == law)
        .unwrap_or_else(|| panic!("missing {law}: {manifest}"));
    assert_eq!(record["tier"], "universal", "{law}: {record}");
    let axioms = record["axioms"].as_array().unwrap();
    assert!(
        axioms.iter().all(|a| matches!(
            a.as_str(),
            Some("propext" | "Classical.choice" | "Quot.sound")
        )),
        "{law}: {axioms:?}"
    );
    eprintln!("LEAN {law}: {}", record["axioms"]);
}

#[test]
fn ordinary_joint_acceptance_projects_and_axioms() {
    let Some(bin) = toolchain() else { return };
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_accept");
    for &(fixture, laws) in ACCEPTANCES {
        let directory = tempfile::tempdir().unwrap();
        let (output, manifest) = check(
            &root.join(format!("{fixture}.av")),
            directory.path(),
            &bin,
            None,
        );
        let report = aver_cmd::format_output(&output);
        let manifest = manifest.unwrap_or_else(|| panic!("{fixture}: {report}"));
        for law in laws {
            closed(&manifest, law);
        }
        if fixture != "nonterminating_helper" {
            assert!(output.status.success(), "{fixture}: {report}");
        } else {
            assert!(
                manifest["laws"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .any(|r| r["law"] == "helper.opaqueValue" && r["tier"] != "universal")
            );
        }
        let model = std::fs::read_dir(directory.path())
            .unwrap()
            .filter_map(|e| e.ok())
            .map(|e| e.path())
            .filter(|p| p.extension().is_some_and(|s| s == "lean"))
            .map(|p| std::fs::read_to_string(p).unwrap())
            .collect::<String>();
        assert_eq!(
            model.matches("WellFounded.fix (wf)").count(),
            1,
            "{fixture}"
        );
        assert!(!model.contains("theorem original"));
        for line in model.lines().filter(|l| l.contains("_law_ends :")) {
            assert!(!line.contains("() = ()"), "{fixture}: {line}");
        }
    }
}

#[test]
fn ordinary_joint_refusals_never_publish_group_laws() {
    let Some(bin) = toolchain() else { return };
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_refused");
    for case in refusals() {
        let directory = tempfile::tempdir().unwrap();
        let (output, manifest) = check(&root.join(&case.fixture), directory.path(), &bin, None);
        let report = aver_cmd::format_output(&output);
        if let Some(manifest) = manifest {
            // All group claims in these fixtures must remain uncredited.
            for record in manifest["laws"].as_array().unwrap() {
                assert_ne!(
                    record["tier"], "universal",
                    "{}: {record}\n{report}",
                    case.fixture
                );
            }
        }
        assert!(
            report.contains(&case.reason) || report.contains("Lean refused"),
            "{}: {report}",
            case.fixture
        );
    }
}

#[test]
fn joint_model_is_shared_by_modules_and_later_laws() {
    let Some(bin) = toolchain() else { return };
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_modules");
    let directory = tempfile::tempdir().unwrap();
    let (output, manifest) = check(&root.join("main.av"), directory.path(), &bin, Some(&root));
    assert!(
        output.status.success(),
        "{}",
        aver_cmd::format_output(&output)
    );
    let manifest = manifest.unwrap();
    for law in [
        "Lib.down.ends",
        "Lib.down.small",
        "Lib.down.atZero",
        "wrapped.small",
        "wrapped.atZero",
        "plus.identity",
    ] {
        closed(&manifest, law);
    }
}
