//! Laws proved by the measure of a recursion (`shrinks`), alone and several
//! at once. The Aver kernel checks them, and Lean checks the same proofs.

#[path = "support/aver_cmd.rs"]
mod aver_cmd;
#[path = "support/lean_required.rs"]
mod lean_required;

use aver_cmd::{aver_bin, format_output, repo_root};

use std::process::Command;

const WALK: (&str, &[&str], &[&str]) = (
    "walk",
    &[
        "run.ends",
        "run.moves",
        "size.atLeast",
        "size.ends",
        "size.extra",
        "size.fromLength",
    ],
    &["run.falseMoves", "size.falseExtra"],
);

const TOGETHER: (&str, &[&str], &[&str]) = (
    "together",
    &["down.atLeast", "down.ends", "up.atLeast", "up.ends"],
    &["down.wrong", "up.wrong"],
);

/// Children in a `Vector`, and a function outside the loop it calls into.
const TREES: (&str, &[&str], &[&str]) = (
    "trees",
    &[
        "mirror.ends",
        "mirror.good",
        "mirror.stillGood",
        "mirrorAll.asMirrored",
        "mirrorAll.ends",
        "mirrorAll.good",
        "mirrored.ends",
        "mirrored.stillGood",
    ],
    &["mirror.wrong", "mirrorAll.wrong"],
);

/// A `shrinks` law with a condition, which a proof must state at each call.
const GUARDED: (&str, &[&str], &[&str]) = (
    "guarded",
    &["steps.atThree", "steps.atZero", "steps.below", "steps.ends"],
    &["steps.belowZero", "steps.wrong"],
);

const GUARDED_BY_FUNCTION: (&str, &[&str], &[&str]) = (
    "guarded_by_function",
    &["steps.atThree", "steps.atZero", "steps.ends"],
    &["steps.wrong"],
);

/// What `aver proof` says of each law, by the law's name.
fn verdicts(file: &str, more: &[&str]) -> Vec<(String, bool)> {
    let out = std::env::temp_dir().join(format!(
        "aver-measure-{file}-{}-{}",
        more.len(),
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&out);
    let run = Command::new(aver_bin())
        .args(["proof", &format!("tests/fixtures/proof_measure/{file}.av")])
        .args(["-o", out.to_str().expect("path")])
        .args(more)
        .current_dir(repo_root())
        .output()
        .expect("aver runs");
    let _ = std::fs::remove_dir_all(&out);
    let said: Vec<_> = String::from_utf8_lossy(&run.stdout)
        .lines()
        .filter_map(|l| l.strip_prefix("  ")?.split_once(": "))
        .filter(|(law, _)| law.contains('.') && !law.contains(' '))
        .map(|(law, how)| (law.to_string(), how.starts_with("closed by steps")))
        .collect();
    assert!(!said.is_empty(), "{}", format_output(&run));
    said
}

fn check((file, closed, open): (&str, &[&str], &[&str]), more: &[&str]) {
    let said = verdicts(file, more);
    for (laws, want) in [(closed, true), (open, false)] {
        for law in laws {
            let got = said.iter().find(|(l, _)| l == law);
            assert_eq!(got.map(|(_, c)| *c), Some(want), "{law} in {said:?}");
        }
    }
}

#[test]
fn a_law_is_proved_by_the_measure_of_its_recursion() {
    check(WALK, &["--backend", "aver"]);
}

#[test]
fn laws_that_need_each_other_are_proved_together_or_not_at_all() {
    check(TOGETHER, &["--backend", "aver"]);
}

#[test]
fn laws_about_trees_with_children_in_a_vector_are_proved_together() {
    check(TREES, &["--backend", "aver"]);
}

#[test]
fn a_function_opens_where_the_condition_of_its_shrinks_law_is_stated() {
    check(GUARDED, &["--backend", "aver"]);
    check(GUARDED_BY_FUNCTION, &["--backend", "aver"]);
}

#[test]
fn lean_accepts_the_same_proofs() {
    if !lean_required::lake_available() {
        return;
    }
    check(WALK, &["--check"]);
    check(TOGETHER, &["--check"]);
    check(TREES, &["--check"]);
    check(GUARDED, &["--check"]);
    check(GUARDED_BY_FUNCTION, &["--check"]);
}
