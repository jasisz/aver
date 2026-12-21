//! Definitional vector/list reads, including signed out-of-range indices.
use std::{fs, path::Path, process::Command};

#[path = "support/lean_required.rs"]
mod lean_required;

fn run(source: &Path, out: &Path, backend: &str) -> serde_json::Value {
    let result = Command::new(env!("CARGO_BIN_EXE_aver"))
        .args(["proof", "--check-json", "--backend", backend])
        .arg(source)
        .arg("-o")
        .arg(out)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&result.stdout);
    serde_json::from_str(
        stdout
            .lines()
            .rev()
            .find(|line| line.starts_with('{'))
            .unwrap_or_else(|| panic!("{stdout}\n{}", String::from_utf8_lossy(&result.stderr))),
    )
    .unwrap()
}

fn fixture() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/proof_steps/vector_get_list.av")
}

#[test]
fn list_built_vector_reads_agree_with_selection_in_both_kernels() {
    for backend in ["aver", "lean"] {
        if backend == "lean" && !lean_required::lake_available() {
            continue;
        }
        let out = tempfile::tempdir().unwrap();
        let summary = run(&fixture(), out.path(), backend);
        assert_eq!(summary["passed"], true, "{summary}");
        for key in ["at.negative", "at.indexed", "first.head", "next.tail"] {
            assert_eq!(summary["closed_by"][key], "steps", "{summary}");
            let script =
                fs::read_to_string(out.path().join(format!("proof_steps/{key}.steps"))).unwrap();
            assert_eq!(aver::proof_kernel::verdict(&script), Ok(key.into()));
        }
        if backend == "lean" {
            assert_eq!(summary["sorries"], 0, "{summary}");
        }
    }
}

#[test]
fn tail_rule_requires_a_nonzero_index_and_matching_element_type() {
    let script = |index: i64, premise: &str| {
        format!(
            "(steps {} (obligation read (plain) ((x int) (xs (list int))) (none)
          (bi Vector.get (bi Vector.fromList (bi List.prepend (v x) (v xs))) (i {index}))
          (bi Vector.get (bi Vector.fromList (v xs)) (op - (i {index}) (i 1))))
         (defs) (consts) (sums) (recs) (sigs) (shrinks) (laws)
         (proof (rule vector.get.cons_next ((x (v x)) (l (v xs)) (i (i {index}))) {premise})))",
            aver::ir::proof_steps::FORMAT_VERSION
        )
    };
    let good = script(1, "(compute (op != (i 1) (i 0)) (b true))");
    assert_eq!(aver::proof_kernel::verdict(&good), Ok("read".into()));
    assert_eq!(
        aver::proof_kernel::verdict(&script(-1, "(compute (op != (i -1) (i 0)) (b true))")),
        Ok("read".into())
    );
    for bad in [
        script(0, "(compute (op != (i 0) (i 0)) (b true))"),
        script(1, ""),
        script(1, "(hyp invented)"),
        good.replace("(x int)", "(x bool)"),
        good.replacen("(op - (i 1) (i 1))", "(i 1)", 1),
    ] {
        assert!(aver::proof_kernel::verdict(&bad).is_err(), "{bad}");
    }
}

#[test]
fn a_false_head_claim_is_not_proved_by_passing_samples() {
    let out = tempfile::tempdir().unwrap();
    let source = fs::read_to_string(fixture())
        .unwrap()
        .replace("given x: Int = [0, 5]", "given x: Int = [0]")
        .replace(
            "first(x, xs) => Option.Some(x)",
            "first(x, xs) => Option.Some(0)",
        );
    let file = out.path().join("false.av");
    fs::write(&file, source).unwrap();
    let summary = run(&file, &out.path().join("proof"), "aver");
    assert_eq!(summary["closed_by"]["first.head"], "open", "{summary}");
}
