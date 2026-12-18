//! Indexed structural descent is checked from typed source definitions and
//! in-scope successful-read equations, independently of the search producer.
use std::{fs, path::Path, process::Command};

#[path = "support/lean_required.rs"]
mod lean_required;

fn run(fixture: &str, out: &Path, backend: &str) -> serde_json::Value {
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", backend, "--check-json"])
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/fixtures")
                .join(fixture),
        )
        .arg("-o")
        .arg(out)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&output.stderr))),
    )
    .unwrap()
}

#[test]
fn indexed_children_and_nested_reads_close_in_the_kernel() {
    for (fixture, keys) in [
        ("indexed_vector_recursion_gap.av", vec!["walk.nonnegative"]),
        (
            "proof_steps/indexed_children.av",
            vec!["walk.nonnegative", "walk.nested", "direct.nonnegative"],
        ),
        ("proof_steps/size_equations.av", vec!["kept.irrelevant"]),
    ] {
        let out = tempfile::tempdir().unwrap();
        let summary = run(fixture, out.path(), "aver");
        assert_eq!(summary["passed"], true, "{summary}");
        for key in keys {
            assert_eq!(summary["closed_by"][key], "steps", "{summary}");
            let script =
                fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
            assert_eq!(aver::proof_kernel::verdict(&script), Ok(key.into()));
            if key.ends_with("nonnegative") {
                assert!(
                    script.contains("sizeinduct") && script.contains("subterm"),
                    "{script}"
                );
            }
        }
    }
}

#[test]
fn unrelated_rebuilt_and_false_indexed_claims_stay_open() {
    let out = tempfile::tempdir().unwrap();
    let summary = run(
        "proof_steps/indexed_children_refused.av",
        out.path(),
        "aver",
    );
    for key in ["unrelated.leaf", "rebuilt.leaf", "wrong.nonnegative"] {
        assert_eq!(summary["closed_by"][key], "open", "{summary}");
    }
}

fn indexed_script(larger: &str, evidence: &str) -> String {
    let get = "(bi Vector.get (v v) (v i))";
    let order =
        |x: &str| format!("(op < (bi __proof_size (v {x})) (bi __proof_size (v {larger})))");
    let claim = format!(
        "(match {get} (arm (pc Option.None) (b true)) (arm (pc Option.Some x) {}))",
        order("x")
    );
    format!("(steps {} (obligation indexed (plain) ((v (vector int)) (w (vector int)) (i int)) (none) {claim} (b true))
      (defs) (consts) (sums) (recs) (sigs) (shrinks) (laws)
      (proof (split {get} h ()
        (case Option.None () (arm 1 () {claim} (hyp h)))
        (case Option.Some (child)
          (trans ({claim} {} (b true))
            (arm 2 ((v child)) {claim} (hyp h))
            (subterm (v child) (v {larger}) ({evidence})))))))",
        aver::ir::proof_steps::FORMAT_VERSION, order("child"))
}

#[test]
fn kernel_requires_the_exact_successful_read_and_valid_scope() {
    let good = indexed_script("v", "h");
    assert_eq!(aver::proof_kernel::verdict(&good), Ok("indexed".into()));
    for bad in [
        indexed_script("w", "h"),        // A read from v says nothing about w.
        indexed_script("v", ""),         // A bare read is not an element witness.
        indexed_script("v", "invented"), // An unproved Some equality.
        good.replace("(subterm (v child)", "(subterm (v outside)"),
        good.replace("(case Option.Some (child)", "(case Option.Some (v)"), // Capture.
        good.replace(
            "(case Option.Some (child)",
            "(case Option.Some (child extra)",
        ),
        good.replace("(subterm (v child) (v v)", "(subterm (v v) (v v)"),
        good.replace("(vector int)", "int"), // Read on a non-vector.
        good.replace("(hyp h)", "(refl (ctor Option.Some (i 0)))"), // Forged read evidence.
    ] {
        assert_ne!(bad, good);
        assert!(
            aver::proof_kernel::verdict(&bad).is_err(),
            "accepted: {bad}"
        );
    }
}

#[test]
fn indexed_children_export_native_recursion_and_axiom_clean_lean() {
    if !lean_required::lake_available() {
        return;
    }
    for (fixture, name, key) in [
        (
            "indexed_vector_recursion_gap.av",
            "IndexedVectorRecursionGap",
            "walk.nonnegative",
        ),
        (
            "proof_steps/indexed_children.av",
            "IndexedChildren",
            "walk.nonnegative",
        ),
        (
            "proof_steps/size_equations.av",
            "SizeEquations",
            "kept.irrelevant",
        ),
    ] {
        let out = tempfile::tempdir().unwrap();
        let summary = run(fixture, out.path(), "lean");
        assert_eq!(summary["passed"], true, "{summary}");
        assert_eq!(summary["sorries"], 0, "{summary}");
        assert_eq!(summary["build_errors"], 0, "{summary}");
        assert_eq!(summary["closed_by"][key], "steps", "{summary}");
        if name == "IndexedChildren" {
            assert_eq!(
                summary["closed_by"]["direct.nonnegative"], "steps",
                "{summary}"
            );
            assert_eq!(summary["closed_by"]["walk.nested"], "steps", "{summary}");
        }
        let lean = fs::read_to_string(out.path().join(format!("{name}.lean"))).unwrap();
        assert!(
            !lean.contains("partial def") && !lean.contains("__fuel"),
            "{lean}"
        );
        let manifest: serde_json::Value = serde_json::from_str(
            &fs::read_to_string(out.path().join("proof_manifest.json")).unwrap(),
        )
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
}

#[test]
fn equation_induction_refuses_false_results_and_missing_descent() {
    let out = tempfile::tempdir().unwrap();
    let source = fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/proof_steps/size_equations.av")).unwrap()
        .replace("[Tree.Leaf(0), Tree.Wrap(Tree.Leaf(2)), Tree.Branch(Vector.fromList([Tree.Wrap(Tree.Leaf(3))]))]", "[Tree.Leaf(0)]")
        .replace("kept(tree, left) => kept(tree, right)", "kept(tree, left) => Tree.Leaf(0)");
    let file = out.path().join("false.av");
    fs::write(&file, source).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--backend", "aver", "--check-json"])
        .arg(&file)
        .arg("-o")
        .arg(out.path().join("false-proof"))
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let summary: serde_json::Value = serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap(),
    )
    .unwrap();
    assert_eq!(summary["closed_by"]["kept.irrelevant"], "open", "{summary}");
    let proof_dir = out.path().join("good");
    let summary = run("proof_steps/size_equations.av", &proof_dir, "aver");
    assert_eq!(summary["passed"], true, "{summary}");
    let script = fs::read_to_string(proof_dir.join("proof_steps/kept.irrelevant.steps")).unwrap();
    let script = aver::ir::proof_steps::shared::unshare(&script).unwrap();
    // Keep the source well typed but rebuild the parent instead of descending.
    let mutant = script.replace(
        "(call kept (v child) (v spare))",
        "(call kept (ctor Tree.Branch (v children)) (v spare))",
    );
    assert_ne!(mutant, script);
    assert!(aver::proof_kernel::verdict(&mutant).is_err());
}
