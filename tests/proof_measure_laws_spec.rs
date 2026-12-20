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

/// A `match` on a value that may be a negative number.
const NEGATIVE: (&str, &[&str], &[&str]) = (
    "negative_match",
    &["walk.byCost", "walk.byTable", "walk.oneMore"],
    &["walk.wrong"],
);

/// Measures of eight entries, compared entry by entry. Not checked by Lean,
/// which is given `agrees` and `agreeAll` with fuel, and cannot open those.
const EIGHT: (&str, &[&str], &[&str]) = (
    "eight_entries",
    &[
        "answer.ends",
        "answer.sameStores",
        "answerAll.ends",
        "answerAll.sameStores",
        "mass.positive",
        "masses.headSmaller",
        "masses.nonnegative",
        "masses.tailSmaller",
        "resumed.ends",
        "resumed.sameStores",
    ],
    &["answer.wrong"],
);

/// A fact about a call read with the value the case knows the call has.
const KEPT: (&str, &[&str], &[&str]) = (
    "kept_reference",
    &[
        "mass.leftBound",
        "mass.positive",
        "mass.rightBound",
        "read.ends",
        "read.keepsReference",
        "refs.tupleProjection",
        "resume.ends",
        "resume.keepsReference",
    ],
    &["read.wrong"],
);

/// A recursion with an accumulator said as two that have none.
const PLAIN: (&str, &[&str], &[&str]) = (
    "plain_reads",
    &[
        "bothSides.asPlain",
        "bothSides.ends",
        "lineValue.asPlain",
        "lineValue.ends",
        "mass.leftBound",
        "mass.positive",
        "mass.rightBound",
    ],
    &["lineValue.wrong"],
);

/// Two names known to be equal, and a statement a goal makes twice.
const MEMBERS: (&str, &[&str], &[&str]) = (
    "members",
    &[
        "bitBelow.sameLine",
        "readsBelow.implied",
        "readsBelow.member",
        "readsBelow.memberOpen",
        "readsIn.impliesBelow",
    ],
    &["readsBelow.wrong"],
);

/// The loop of the claim inside an argument of another recursive call, and
/// its condition inside a wider one.
const INSIDE: (&str, &[&str], &[&str]) = (
    "inside_a_list_walk",
    &["grow.ends", "grow.staysSmall"],
    &["grow.wrong"],
);

/// Two loops that go round together, in one claim. Not checked by Lean:
/// the export does not publish a joint proof about two groups of loops.
const TWO_LOOPS: (&str, &[&str], &[&str]) = (
    "two_loops",
    &[
        "grow.ends",
        "grown.ends",
        "grownSeen.agrees",
        "grownSeen.ends",
        "joined.ends",
        "joinedSeen.agrees",
        "joinedSeen.ends",
        "seen.agrees",
        "seen.ends",
    ],
    &["seen.wrong"],
);

/// A function with a termination law that a proof leaves closed, beside one
/// it calls that has a termination law too. Not checked by Lean: the export
/// gives its own termination check no starting condition of a loop of two.
const LEFT_CLOSED: (&str, &[&str], &[&str]) = (
    "closed_helper",
    &[
        "copied.empty",
        "copied.ends",
        "count.ends",
        "count.zero",
        "follow.empty",
        "follow.ends",
        "wrapped.empty",
    ],
    &[],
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
fn a_negative_number_is_one_value_however_it_is_written() {
    check(NEGATIVE, &["--backend", "aver"]);
}

#[test]
fn measures_of_many_entries_are_compared_entry_by_entry() {
    check(EIGHT, &["--backend", "aver"]);
}

#[test]
fn a_fact_is_read_with_the_value_the_case_knows() {
    check(KEPT, &["--backend", "aver"]);
    check(PLAIN, &["--backend", "aver"]);
}

#[test]
fn equal_names_and_repeated_statements_settle_a_case() {
    check(MEMBERS, &["--backend", "aver"]);
}

#[test]
fn the_call_of_the_claim_is_followed_inside_an_argument() {
    check(INSIDE, &["--backend", "aver"]);
}

#[test]
fn two_loops_in_one_claim_are_followed_together() {
    check(TWO_LOOPS, &["--backend", "aver"]);
}

#[test]
fn a_script_carries_only_the_contracts_its_proof_opens() {
    check(LEFT_CLOSED, &["--backend", "aver"]);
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
    check(NEGATIVE, &["--check"]);
    check(KEPT, &["--check"]);
    check(PLAIN, &["--check"]);
    check(MEMBERS, &["--check"]);
    check(INSIDE, &["--check"]);
}
