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
    let started = std::time::Instant::now();
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_accept");
    for &(fixture, laws) in ACCEPTANCES {
        eprintln!("LEAN PROJECT {fixture}");
        let directory = tempfile::tempdir().unwrap();
        let (output, manifest) = check(
            &root.join(format!("{fixture}.av")),
            directory.path(),
            &bin,
            None,
        );
        let report = aver_cmd::format_output(&output);
        let manifest = manifest.unwrap_or_else(|| panic!("{fixture}: {report}"));
        let backend = std::fs::read_to_string(directory.path().join("proof_backend.log")).unwrap();
        let mut model_theorems = 0;
        // Lean may wrap an axiom list across several output lines.
        let mut remaining = backend.as_str();
        while let Some((prefix, rest)) = remaining.split_once("depends on axioms:") {
            let end = rest.find(']').expect("complete Lean axiom listing");
            let axioms = rest[..=end]
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ");
            remaining = &rest[end + 1..];
            let theorem = prefix.rsplit('\'').nth(1).unwrap_or("");
            if !theorem.contains("__aver_joint_") {
                continue;
            }
            assert!(
                axioms.trim_matches(['[', ']']).split(',').all(|a| matches!(
                    a.trim(),
                    "" | "propext" | "Classical.choice" | "Quot.sound"
                )),
                "{fixture}: {theorem}: {axioms}"
            );
            model_theorems += 1;
            eprintln!("LEAN MODEL {fixture}: {theorem}: {axioms}");
        }
        assert!(
            model_theorems > laws.len(),
            "missing guarded equation audit: {fixture}"
        );
        for law in laws {
            closed(&manifest, law);
        }
        let summary: Value = serde_json::from_str(
            String::from_utf8_lossy(&output.stdout)
                .lines()
                .rev()
                .find(|l| l.starts_with('{'))
                .unwrap(),
        )
        .unwrap();
        for law in laws {
            assert_eq!(
                summary["closed_by"][*law], "steps",
                "{fixture}: {law}: {summary}"
            );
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
    eprintln!("LEAN acceptance projects: {:?}", started.elapsed());
}

#[test]
fn ordinary_joint_refusals_never_publish_group_laws() {
    let Some(bin) = toolchain() else { return };
    let started = std::time::Instant::now();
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
        eprintln!("LEAN REFUSED {}: {}", case.fixture, case.reason);
    }
    eprintln!("LEAN refusal projects: {:?}", started.elapsed());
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
        "Lib.down.reflexive",
        "wrapped.small",
        "wrapped.atZero",
        "plus.identity",
    ] {
        closed(&manifest, law);
    }
}

#[test]
fn joint_result_premise_can_be_stronger_than_the_guard() {
    let Some(bin) = toolchain() else { return };
    let source = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_stronger.av");
    let directory = tempfile::tempdir().unwrap();
    let (output, manifest) = check(&source, directory.path(), &bin, None);
    assert!(
        output.status.success(),
        "{}",
        aver_cmd::format_output(&output)
    );
    let manifest = manifest.unwrap();
    closed(&manifest, "f.ends");
    closed(&manifest, "f.small");
}

#[test]
fn joint_guard_does_not_publish_outside_values() {
    let Some(bin) = toolchain() else { return };
    let directory = tempfile::tempdir().unwrap();
    let source = directory.path().join("outside.av");
    let mut text = std::fs::read_to_string(
        aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_accept/down.av"),
    )
    .unwrap();
    text.push_str(
        "\nverify down law outside\n    given n: Int = [-1, -2]\n    when n < 0\n    using [down.ends, down.small]\n    down(n) => 0\n",
    );
    std::fs::write(&source, text).unwrap();
    let output_dir = directory.path().join("lean");
    let (output, manifest) = check(&source, &output_dir, &bin, None);
    let manifest = manifest.unwrap_or_else(|| panic!("{}", aver_cmd::format_output(&output)));
    closed(&manifest, "down.ends");
    closed(&manifest, "down.small");
    let outside = manifest["laws"]
        .as_array()
        .unwrap()
        .iter()
        .find(|r| r["law"] == "down.outside");
    assert!(
        outside.is_none_or(|r| r["tier"] != "universal"),
        "{outside:?}"
    );
    assert!(aver_cmd::format_output(&output).contains("down.outside"));
    let model = std::fs::read_to_string(output_dir.join("Nest.lean")).unwrap();
    assert!(model.contains("opaque __aver_src_646f776e2e6f757473696465"));
}

#[test]
fn unsupported_joint_export_keeps_other_laws_available() {
    let Some(bin) = toolchain() else { return };
    let source = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_unsupported.av");
    // This is an export restriction, not a refusal of the source proof.
    let aver = super::proof_path(source.clone());
    let aver_report = aver_cmd::format_output(&aver);
    assert!(
        aver_report.contains("f.ends: closed") && aver_report.contains("f.same: closed"),
        "{aver_report}"
    );
    let directory = tempfile::tempdir().unwrap();
    let (output, manifest) = check(&source, directory.path(), &bin, None);
    let report = aver_cmd::format_output(&output);
    assert!(
        report.contains("joint Lean export does not yet"),
        "{report}"
    );
    let manifest = manifest.unwrap();
    closed(&manifest, "identity.value");
    for r in manifest["laws"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|r| r["law"].as_str().unwrap().starts_with("f."))
    {
        assert_ne!(r["tier"], "universal", "{r}");
    }
    let summary: Value = serde_json::from_str(
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .rev()
            .find(|l| l.starts_with('{'))
            .unwrap(),
    )
    .unwrap();
    assert_eq!(summary["build_succeeded"], true, "{report}");
}

#[test]
#[cfg(unix)]
fn lean_joint_rollback_keeps_the_project_buildable_and_audited() {
    use std::os::unix::fs::PermissionsExt;
    let Some(bin) = toolchain() else { return };
    let wrapper = tempfile::tempdir().unwrap();
    let lake = wrapper.path().join("lake");
    // Change one generated proof immediately before the real local lake runs.
    // The production check, including its independent audit, remains intact.
    std::fs::write(&lake, format!(r#"#!/usr/bin/python3
import os, sys
from pathlib import Path
executable = {executable}
if sys.argv[1:] == ["build"] and not Path(".joint-injected").exists():
    for path in sorted(Path(".").rglob("*.lean")):
        if ".lake" in path.parts:
            continue
        source = path.read_text()
        if "have initial_domain" in source:
            source = source.replace(":= by simpa [Domain] using h", ':= by fail "joint rollback regression"', 1)
            path.write_text(source)
            Path(".joint-injected").write_text(str(path))
            break
os.execv(executable, [executable, *sys.argv[1:]])
"#, executable = serde_json::to_string(&bin.join("lake").to_string_lossy()).unwrap())).unwrap();
    std::fs::set_permissions(&lake, std::fs::Permissions::from_mode(0o755)).unwrap();
    std::os::unix::fs::symlink(bin.join("lean"), wrapper.path().join("lean")).unwrap();
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_modules");
    let directory = tempfile::tempdir().unwrap();
    let (output, manifest) = check(
        &root.join("main.av"),
        directory.path(),
        wrapper.path(),
        Some(&root),
    );
    let report = aver_cmd::format_output(&output);
    assert!(
        directory.path().join(".joint-injected").exists(),
        "{report}"
    );
    let backend = std::fs::read_to_string(directory.path().join("proof_backend.log")).unwrap();
    assert!(
        backend.contains("Joint group left open") && backend.contains("joint rollback regression"),
        "{backend}"
    );
    let summary: Value = serde_json::from_str(
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .rev()
            .find(|l| l.starts_with('{'))
            .unwrap(),
    )
    .unwrap();
    assert_eq!(summary["build_succeeded"], true, "{report}");
    let manifest = manifest.unwrap();
    closed(&manifest, "plus.identity");
    for record in manifest["laws"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|r| r["law"] != "plus.identity")
    {
        assert_ne!(record["tier"], "universal", "{record}\n{report}");
    }
}
