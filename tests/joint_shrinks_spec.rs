//! Joint result laws: positive examples and reason-specific refusals.

#[path = "support/aver_cmd.rs"]
mod aver_cmd;

use std::collections::BTreeSet;
use std::io::Read;
use std::path::PathBuf;
use std::process::{Command, Output, Stdio};
use std::time::{Duration, Instant};

#[derive(serde::Deserialize)]
struct Refusal {
    fixture: String,
    law: String,
    reason: String,
}

fn corpus() -> PathBuf {
    aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_refused")
}

fn refusals() -> Vec<Refusal> {
    serde_json::from_str(include_str!("fixtures/joint_shrinks_refused/cases.json")).unwrap()
}

fn proof(case: &Refusal) -> Output {
    proof_path(corpus().join(&case.fixture))
}

fn proof_path(path: PathBuf) -> Output {
    proof_to(path, None)
}

fn proof_to(path: PathBuf, output: Option<&std::path::Path>) -> Output {
    let mut command = Command::new(aver_cmd::aver_bin());
    command.args(["proof", "--backend", "aver"]).arg(&path);
    if let Some(output) = output {
        command.arg("-o").arg(output);
    }
    let mut child = command
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("start Aver proof");
    let drain = |mut pipe: Box<dyn Read + Send>| {
        std::thread::spawn(move || {
            let mut bytes = Vec::new();
            pipe.read_to_end(&mut bytes).unwrap();
            bytes
        })
    };
    let stdout = drain(Box::new(child.stdout.take().unwrap()));
    let stderr = drain(Box::new(child.stderr.take().unwrap()));
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().expect("poll Aver proof") {
            break status;
        }
        if started.elapsed() > Duration::from_secs(60) {
            let _ = child.kill();
            let _ = child.wait();
            let _ = stdout.join();
            let _ = stderr.join();
            panic!("{} exceeded its 60-second proof limit", path.display());
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    Output {
        status,
        stdout: stdout.join().unwrap(),
        stderr: stderr.join().unwrap(),
    }
}

fn check_reason(case: &Refusal) -> Result<(), String> {
    let source = std::fs::read_to_string(corpus().join(&case.fixture)).unwrap();
    aver::source::parse_source(&source)
        .map_err(|why| format!("{}: source did not parse: {why}", case.fixture))?;
    let out = proof(case);
    let report = aver_cmd::format_output(&out);
    if matches!(out.status.code(), Some(0 | 1))
        && !report.contains(&format!("{}: closed", case.law))
        && report.contains(&case.reason)
    {
        Ok(())
    } else {
        Err(format!(
            "{}: expected refusal containing {:?}\n{report}",
            case.fixture, case.reason
        ))
    }
}

#[test]
fn joint_refusal_catalog_covers_every_source_and_sources_parse() {
    let cases = refusals();
    let names: BTreeSet<_> = cases.iter().map(|case| case.fixture.as_str()).collect();
    assert_eq!(names.len(), cases.len(), "duplicate fixture in catalog");
    let files: BTreeSet<_> = std::fs::read_dir(corpus())
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "av"))
        .map(|path| path.file_name().unwrap().to_str().unwrap().to_owned())
        .collect();
    assert_eq!(names, files.iter().map(String::as_str).collect());
    for case in cases {
        let source = std::fs::read_to_string(corpus().join(&case.fixture)).unwrap();
        aver::source::parse_source(&source).unwrap_or_else(|why| panic!("{}: {why}", case.fixture));
    }
}

#[test]
fn existing_external_citation_cycle_has_its_specific_refusal() {
    let case = refusals()
        .into_iter()
        .find(|case| case.fixture == "external_cycle.av")
        .unwrap();
    check_reason(&case).unwrap();
}

#[test]
fn joint_refusals_report_the_intended_reason() {
    let mut failures = Vec::new();
    let cases = refusals();
    for case in &cases {
        match check_reason(case) {
            Ok(()) => eprintln!("PASS {}", case.fixture),
            Err(why) => failures.push(why),
        }
    }
    assert!(
        failures.is_empty(),
        "{}/{} intended-reason assertions failed:\n{}",
        failures.len(),
        cases.len(),
        failures.join("\n")
    );
}

#[test]
fn joint_acceptance_laws_close_together() {
    let root = aver_cmd::repo_root().join("tests/fixtures/joint_shrinks_accept");
    let mut failures = Vec::new();
    for (file, laws) in [
        ("down", vec!["down.ends", "down.small"]),
        ("capture", vec!["down.ends", "down.small"]),
        (
            "mutual",
            vec!["first.ends", "second.ends", "first.small", "second.small"],
        ),
        ("reader", vec!["read.ends", "read.small"]),
        ("lexicographic", vec!["f.ends", "f.small"]),
        ("two_laws", vec!["f.ends", "f.lower", "f.upper"]),
        ("match_subject", vec!["f.ends", "f.small"]),
        ("bindings", vec!["f.ends", "f.small"]),
        ("unused_argument", vec!["f.ends", "f.small"]),
        ("nonterminating_helper", vec!["f.ends", "f.nonnegative"]),
    ] {
        let directory = tempfile::tempdir().unwrap();
        let output = proof_to(root.join(format!("{file}.av")), Some(directory.path()));
        let report = aver_cmd::format_output(&output);
        if file == "nonterminating_helper" {
            assert!(
                report.contains("helper.opaqueValue: not closed"),
                "{report}"
            );
        }
        if output.status.success()
            && laws
                .iter()
                .all(|l| report.contains(&format!("{l}: closed")))
        {
            for law in laws {
                let text = std::fs::read_to_string(
                    directory.path().join(format!("proof_steps/{law}.steps")),
                )
                .unwrap();
                certificate_changes_are_refused(&text, law);
                check_local_lean(directory.path(), law);
            }
            eprintln!("PASS {file}");
        } else {
            failures.push(format!("{file}: {report}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

use aver::ir::proof_steps::read::{Sx, parse};

fn list(node: &mut Sx) -> &mut Vec<Sx> {
    match node {
        Sx::List(xs) => xs,
        _ => panic!("expected a list"),
    }
}
fn form<'a>(node: &'a mut Sx, name: &str) -> &'a mut Vec<Sx> {
    let found = list(node)
        .iter_mut()
        .find(|x| matches!(x, Sx::List(xs) if xs.first()==Some(&Sx::Atom(name.into()))))
        .expect(name);
    list(found)
}
fn joint(node: &mut Sx) -> &mut Vec<Sx> {
    list(&mut form(node, "proof")[1])
}

fn certificate_changes_are_refused(text: &str, law: &str) {
    let text = aver::ir::proof_steps::shared::unshare(text).unwrap();
    assert_eq!(aver::proof_kernel::verdict(&text), Ok(law.into()));
    let original = parse(&text).unwrap();
    let goal_texts = aver::proof_kernel::joint_goals(&text).unwrap();
    let Sx::List(goal) = parse(goal_texts.last().unwrap()).unwrap() else {
        panic!()
    };
    let Sx::List(gs) = &goal[1] else { panic!() };
    let fresh = gs
        .iter()
        .rev()
        .find_map(|g| match g {
            Sx::List(pair) => match &pair[0] {
                Sx::Atom(n) if n.starts_with("__joint_") => Some(n.clone()),
                _ => None,
            },
            _ => None,
        })
        .expect("a recursive call has a fresh result");
    fn result_hyp(node: &Sx) -> Option<String> {
        let Sx::List(xs) = node else { return None };
        if xs.first() == Some(&Sx::Atom("cases".into())) && xs[1].print().contains("__joint_") {
            if let Sx::Atom(n) = &xs[2] {
                return Some(n.clone());
            }
        }
        xs.iter().find_map(result_hyp)
    }
    let scoped_fact = result_hyp(&original).expect("a result fact is scoped to its continuation");
    fn drop_exit(node: &mut Sx) -> bool {
        let Sx::List(xs) = node else { return false };
        if xs.first() == Some(&Sx::Atom("cases".into())) {
            xs[3] = parse("(refl (b true))").unwrap();
            return true;
        }
        if xs.first() == Some(&Sx::Atom("case".into())) {
            *xs.last_mut().unwrap() = parse("(refl (b true))").unwrap();
            return true;
        }
        xs.iter_mut().any(drop_exit)
    }
    for change in [
        "dropped goal",
        "definition",
        "statement",
        "guard",
        "measure",
        "swapped goals",
        "captured result",
        "same-call facts",
        "missing exit",
        "tuple lengths",
    ] {
        let mut modified = original.clone();
        match change {
            "dropped goal" => {
                list(&mut joint(&mut modified)[3]).pop();
            }
            "definition" => {
                let ds = form(&mut modified, "defs");
                let d = list(&mut ds[1]);
                let replacement = if d[3] == Sx::Atom("int".into()) {
                    "(i 1)"
                } else {
                    "(list (i 1))"
                };
                *d.last_mut().unwrap() = parse(replacement).unwrap();
            }
            "statement" => {
                *form(&mut modified, "obligation").last_mut().unwrap() =
                    parse("(b false)").unwrap();
            }
            "guard" => {
                list(&mut form(&mut modified, "shrinks")[1])[3] = parse("(b false)").unwrap();
            }
            "measure" => {
                let h = list(&mut form(&mut modified, "shrinks")[1]);
                list(&mut h[4])[0] = parse("(i -1)").unwrap();
            }
            "tuple lengths" => {
                let h = list(&mut form(&mut modified, "shrinks")[1]);
                list(&mut h[4]).push(parse("(i 0)").unwrap());
            }
            "swapped goals" => {
                let ps = list(&mut joint(&mut modified)[3]);
                let last = ps.len() - 1;
                ps.swap(0, last);
            }
            "same-call facts" => {
                *list(&mut joint(&mut modified)[3]).last_mut().unwrap() =
                    parse(&format!("(hyp {scoped_fact})")).unwrap();
            }
            "missing exit" => {
                assert!(drop_exit(
                    list(&mut joint(&mut modified)[3]).last_mut().unwrap()
                ));
            }
            "captured result" => {
                let p = list(&mut joint(&mut modified)[3]).last_mut().unwrap();
                let body = p.print();
                *p=parse(&format!("(split (ctor Option.Some (i 0)) joint_capture_hyp () (case Option.None () {body}) (case Option.Some ({fresh}) {body}))")).unwrap();
            }
            _ => unreachable!(),
        }
        let why =
            aver::proof_kernel::verdict(&modified.print()).expect_err(&format!("{law}: {change}"));
        let appropriate = match change {
            "dropped goal" => why.contains("proof count"),
            "statement" => why.contains("publication") || why.contains("obligation derived"),
            "captured result" => why.contains("fresh") || why.contains("scope"),
            "same-call facts" => why.contains(&format!("hypothesis {scoped_fact} is not in scope")),
            _ => {
                why.contains("joint goal")
                    || why.contains("proof count")
                    || why.contains("obligation derived")
                    || why.contains("definition")
                    || why.contains("entry count")
                    || (change == "definition" && why.contains("has no member"))
            }
        };
        assert!(appropriate, "{law}: {change}: wrong refusal: {why}");
        eprintln!("REFUSED {law}: {change}: {why}");
    }
}

#[test]
fn ordinary_shrinks_retains_its_existing_helper_policy() {
    let out = proof_path(aver_cmd::repo_root().join("tests/fixtures/shrinks_opaque_measure.av"));
    let report = aver_cmd::format_output(&out);
    assert!(
        out.status.success() && report.contains("f.ends: closed"),
        "{report}"
    );
}

// Opt in with an absolute toolchain executable. This never invokes elan or
// downloads a toolchain; the outer test command also carries a time limit.
fn check_local_lean(directory: &std::path::Path, law: &str) {
    let Some(executable) = std::env::var_os("AVER_LOCAL_LEAN") else {
        return;
    };
    let executable = PathBuf::from(executable);
    assert!(executable.is_absolute() && executable.is_file());
    assert!(
        !std::fs::symlink_metadata(&executable)
            .unwrap()
            .file_type()
            .is_symlink()
    );
    let file = directory.join(format!("proof_steps/{law}.lean"));
    let source = std::fs::read_to_string(&file).expect("joint Lean export exists");
    assert!(source.contains("WellFounded.fix"));
    for forbidden in ["sorry", "native_decide", "\naxiom "] {
        assert!(
            !source.contains(forbidden),
            "{law}: forbidden Lean token {forbidden}"
        );
    }
    let mut child = Command::new(executable)
        .arg(&file)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let drain = |mut pipe: Box<dyn Read + Send>| {
        std::thread::spawn(move || {
            let mut bytes = Vec::new();
            pipe.read_to_end(&mut bytes).unwrap();
            bytes
        })
    };
    let stdout = drain(Box::new(child.stdout.take().unwrap()));
    let stderr = drain(Box::new(child.stderr.take().unwrap()));
    let started = Instant::now();
    while child.try_wait().unwrap().is_none() {
        if started.elapsed() > Duration::from_secs(60) {
            let _ = child.kill();
            let _ = child.wait();
            panic!("{law}: local Lean exceeded 60 seconds");
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    let output = Output {
        status: child.wait().unwrap(),
        stdout: stdout.join().unwrap(),
        stderr: stderr.join().unwrap(),
    };
    let report = aver_cmd::format_output(&output);
    assert!(
        output.status.success() && !report.contains("sorryAx"),
        "{law}: {report}"
    );
    eprintln!("LEAN {law}: checked equation and original publication");
}
