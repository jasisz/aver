//! Whole-component structural recursion and size induction, with adversarial
//! scripts checked by the kernel independently of the producer's selection.
use std::{fs, path::Path, process::Command};

#[path = "support/lean_required.rs"]
mod lean_required;

fn run(source: &Path, out: &Path, backend: &str) -> serde_json::Value {
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", backend, "--check-json"])
        .arg(source)
        .arg("-o")
        .arg(out)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|l| l.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&output.stderr))),
    )
    .unwrap()
}

fn fixture(name: &str) -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/proof_steps")
        .join(name)
}

#[test]
fn nested_recursion_unfolds_and_inducts_with_checked_steps() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(&fixture("nested_recursion.av"), out.path(), "aver");
    assert_eq!(summary["passed"], true, "{summary}");
    for name in [
        "size.leaf",
        "size.nested",
        "size.positive",
        "covered.always",
        "count.nested",
        "count.positive",
        "total.nested",
    ] {
        assert_eq!(summary["closed_by"][name], "steps", "{summary}");
        let text =
            fs::read_to_string(out.path().join(format!("proof_steps/{name}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(name.to_string()));
    }
    let text = fs::read_to_string(out.path().join("proof_steps/count.positive.steps")).unwrap();
    assert!(
        text.contains("sizeinduct") && text.contains("subterm"),
        "{text}"
    );
    let text = aver::ir::proof_steps::shared::unshare(&text).unwrap();
    let false_bound = text.replacen("(i 1)", "(i 2)", 1);
    assert!(aver::proof_kernel::verdict(&false_bound).is_err());

    let text = fs::read_to_string(out.path().join("proof_steps/size.positive.steps")).unwrap();
    let text = aver::ir::proof_steps::shared::unshare(&text).unwrap();
    assert!(
        text.contains("(listinduct (bi List.fromVector")
            && text.contains("(subterm (bi List.fromVector"),
        "{text}"
    );

    let text = fs::read_to_string(out.path().join("proof_steps/covered.always.steps")).unwrap();
    let text = aver::ir::proof_steps::shared::unshare(&text).unwrap();
    assert!(
        text.contains("sizeinduct") && text.contains("(listinduct (bi List.fromVector"),
        "{text}"
    );

    let text = fs::read_to_string(out.path().join("proof_steps/size.leaf.steps")).unwrap();
    let text = aver::ir::proof_steps::shared::unshare(&text).unwrap();
    assert!(
        text.contains("(def sizeAll "),
        "the entire group must be checked: {text}"
    );
    let changed = text.replace("(call sizeAll (v rest))", "(call sizeAll (v xs))");
    assert_ne!(changed, text);
    assert!(aver::proof_kernel::verdict(&changed).is_err());
}

#[test]
fn nested_recursion_refuses_unchanged_rebuilt_and_eager_cycles() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(&fixture("nested_recursion_refused.av"), out.path(), "aver");
    assert_eq!(summary["passed"], false, "{summary}");
    for name in [
        "stuck.leaf",
        "rebuilt.leaf",
        "eager.leaf",
        "viewStuck.leaf",
        "viewRebuilt.leaf",
    ] {
        assert_eq!(summary["closed_by"][name], "open", "{summary}");
        assert!(
            !out.path()
                .join(format!("proof_steps/{name}.steps"))
                .exists()
        );
    }
}

#[test]
fn vector_view_folds_and_updated_accumulators_use_checked_steps() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(&fixture("vector_view_fold.av"), out.path(), "aver");
    assert_eq!(summary["passed"], false, "{summary}");
    for name in [
        "falseCount.trueInSameContextDoesNotRaiseCount",
        "falseCount.setTrueDoesNotRaiseCount",
        "inRange.falseIsOutside",
        "falseCount.setTrueNeverRaisesCount",
        "falseCount.afterSetTrueNeverRaisesCount",
        "setEvery.doesNotRaiseCount",
        "accumulated.staysNonnegative",
    ] {
        assert_eq!(summary["closed_by"][name], "steps", "{summary}");
        let text =
            fs::read_to_string(out.path().join(format!("proof_steps/{name}.steps"))).unwrap();
        assert_eq!(aver::proof_kernel::verdict(&text), Ok(name.to_string()));
    }
    for name in [
        "falseCount.setFalseDoesNotRaiseCount",
        "accumulated.neverChanges",
        "subtractPositive.unsoundGeneralization",
    ] {
        assert_eq!(summary["closed_by"][name], "open", "{summary}");
        assert!(
            !out.path()
                .join(format!("proof_steps/{name}.steps"))
                .exists()
        );
    }
    let set = fs::read_to_string(
        out.path()
            .join("proof_steps/setEvery.doesNotRaiseCount.steps"),
    )
    .unwrap();
    let set = aver::ir::proof_steps::shared::unshare(&set).unwrap();
    assert!(
        set.contains("(have ")
            && set.contains("falseCount.afterSetTrueNeverRaisesCount")
            && set.contains("(induct "),
        "{set}"
    );
    let view = fs::read_to_string(
        out.path()
            .join("proof_steps/falseCount.setTrueDoesNotRaiseCount.steps"),
    )
    .unwrap();
    assert!(
        view.contains("vector.to_list.set") && view.contains("vector.to_list.at"),
        "{view}"
    );
}

#[test]
fn structural_size_rules_refuse_a_nonstrict_part_and_a_circular_hypothesis() {
    let script = |lhs: &str, rhs: &str, proof: &str| {
        format!(
            "(steps {} (obligation check (plain) ((x int) (xs (list int))) (none) {lhs} {rhs}) \
        (defs) (consts) (sums) (recs) (sigs) (shrinks) (laws) (proof {proof}))",
            aver::ir::proof_steps::FORMAT_VERSION
        )
    };
    let size = "(bi __proof_size (v x))";
    let cell = "(bi List.prepend (v x) (v xs))";
    let good = script(
        &format!("(op < {size} (bi __proof_size {cell}))"),
        "(b true)",
        &format!("(subterm (v x) {cell} ())"),
    );
    assert_eq!(aver::proof_kernel::verdict(&good), Ok("check".into()));
    let same = script(
        &format!("(op < {size} {size})"),
        "(b true)",
        "(subterm (v x) (v x) ())",
    );
    assert!(aver::proof_kernel::verdict(&same).is_err());
    let vector = "(bi Vector.fromList (v xs))";
    let view = format!("(bi List.fromVector {vector})");
    let view_step = script(
        &format!("(op < (bi __proof_size {view}) (bi __proof_size {vector}))"),
        "(b true)",
        &format!("(subterm {view} {vector} ())"),
    );
    assert_eq!(aver::proof_kernel::verdict(&view_step), Ok("check".into()));
    let reverse = "(bi List.reverse (v xs))";
    let false_view = script(
        &format!("(op < (bi __proof_size {reverse}) (bi __proof_size (v xs)))"),
        "(b true)",
        &format!("(subterm {reverse} (v xs) ())"),
    );
    assert!(aver::proof_kernel::verdict(&false_view).is_err());
    let singleton = script(
        &format!("(op < {size} (bi __proof_size (tuple (v x))))"),
        "(b true)",
        "(subterm (v x) (tuple (v x)) ())",
    );
    assert!(aver::proof_kernel::verdict(&singleton).is_err());
    let circular = script(
        "(i 0)",
        "(i 1)",
        "(sizeinduct x (i 0) (i 1) () (bound bounded smaller) \
        (law smaller ((x (v x))) (hyp bounded)))",
    );
    let refusal = aver::proof_kernel::verdict(&circular).unwrap_err();
    assert!(refusal.contains("premise"), "{refusal}");
}

#[test]
fn a_false_nested_induction_law_stays_open_even_when_its_samples_pass() {
    let out = tempfile::tempdir().unwrap();
    let source = fs::read_to_string(fixture("nested_recursion.av"))
        .unwrap()
        .replace(
            "[Rose.Tip, Rose.Branch([]), Rose.Branch([Rose.Tip])]",
            "[Rose.Branch([Rose.Tip])]",
        )
        .replace("count(tree) >= 1", "count(tree) >= 2")
        .replace(
            "[Tree.Leaf, Tree.Node(Vector.fromList([])), Tree.Node(Vector.fromList([Tree.Leaf]))]",
            "[Tree.Node(Vector.fromList([Tree.Leaf, Tree.Leaf]))]",
        )
        .replace("size(tree) >= 0", "size(tree) >= 1");
    let file = out.path().join("false.av");
    fs::write(&file, source).unwrap();
    let summary = run(&file, &out.path().join("proof"), "aver");
    assert_eq!(summary["closed_by"]["count.positive"], "open", "{summary}");
    assert_eq!(summary["closed_by"]["size.positive"], "open", "{summary}");
}

#[test]
fn nested_recursion_lean_checks_the_same_steps_without_new_axioms() {
    if !lean_required::lake_available() {
        return;
    }
    let out = tempfile::tempdir().unwrap();
    let summary = run(&fixture("nested_recursion.av"), out.path(), "lean");
    assert_eq!(summary["passed"], true, "{summary}");
    assert_eq!(summary["build_errors"], 0, "{summary}");
    assert_eq!(summary["sorries"], 0, "{summary}");
    assert_eq!(summary["closed_by"]["count.positive"], "steps", "{summary}");
    assert_eq!(summary["closed_by"]["size.positive"], "steps", "{summary}");
    assert_eq!(summary["closed_by"]["size.leaf"], "steps", "{summary}");
    assert_eq!(summary["universal_laws"], 7, "{summary}");
    assert_eq!(summary["declined"].as_u64().unwrap_or(0), 0, "{summary}");
    let lean = fs::read_to_string(out.path().join("NestedRecursion.lean")).unwrap();
    assert!(
        !lean.contains("partial def") && !lean.contains("__fuel"),
        "{lean}"
    );
    let manifest: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(out.path().join("proof_manifest.json")).unwrap())
            .unwrap();
    for law in manifest["laws"].as_array().unwrap() {
        for axiom in law["axioms"].as_array().unwrap() {
            assert!(
                matches!(
                    axiom.as_str(),
                    Some("propext" | "Classical.choice" | "Quot.sound")
                ),
                "{law}"
            );
        }
    }
}

#[test]
fn vector_view_folds_export_the_same_checked_steps_to_lean() {
    if !lean_required::lake_available() {
        return;
    }
    let out = tempfile::tempdir().unwrap();
    let summary = run(&fixture("vector_view_fold.av"), out.path(), "lean");
    assert_eq!(summary["build_errors"], 0, "{summary}");
    assert_eq!(summary["sorries"], 2, "{summary}");
    assert_eq!(summary["declined"], 1, "{summary}");
    for name in [
        "falseCount.setTrueDoesNotRaiseCount",
        "falseCount.afterSetTrueNeverRaisesCount",
        "setEvery.doesNotRaiseCount",
        "accumulated.staysNonnegative",
    ] {
        assert_eq!(summary["closed_by"][name], "steps", "{summary}");
    }
}
