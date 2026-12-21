//! A nested match's named equation must not prevent a step from opening its
//! outer arm. Check the emitted proof in Lean, including the laws that cite it.

#[test]
fn steps_unfold_a_constructor_arm_with_a_nested_named_match() {
    check_steps(
        include_str!("../../../../proof-corpus/decomposed/prod/lemma_14.av"),
        &[
            "Lemma14.even_law_evenSuccSucc",
            "Lemma14.even_law_evenLengthAppendTwo",
        ],
    );
}

#[test]
fn a_countdowns_outer_guard_does_not_defer_its_induction_hypotheses() {
    check_steps(
        r#"module Countdown
    intent = "An outer recursion guard is already in scope in its induction case."

fn pow2(n: Int) -> Int
    match n <= 0
        true -> 1
        false -> 2 * pow2(n - 1)

verify pow2 law homomorphism
    given m: Int = [0, 1, 4]
    given n: Int = [0, 2, 3]
    when m >= 0
    when n >= 0
    pow2(m + n) => pow2(m) * pow2(n)
"#,
        &["Countdown.pow2_law_homomorphism"],
    );
}

fn check_steps(aver: &str, theorems: &[&str]) {
    let mut ctx = super::ctx_from_source(aver, "nested_unfold");
    let out = super::transpile_for_proof_mode(&mut ctx, super::VerifyEmitMode::NativeDecide);
    let mut source = out
        .files
        .iter()
        .find(|(name, _)| name == "AverCommon.lean")
        .expect("prelude")
        .1
        .clone();
    for (name, body) in &out.files {
        if name.ends_with(".lean") && name != "AverCommon.lean" && name != "lakefile.lean" {
            source.push_str(&body.replace("import AverCommon\n", ""));
        }
    }
    for theorem in theorems {
        source.push_str(&format!("\n#print axioms {theorem}\n"));
    }
    let dir = tempfile::Builder::new()
        .prefix("aver-nested-unfold-")
        .tempdir()
        .unwrap();
    std::fs::write(
        dir.path().join("lean-toolchain"),
        super::super::prelude::generate_toolchain(),
    )
    .unwrap();
    std::fs::write(dir.path().join("Nested.lean"), source).unwrap();
    let output = match std::process::Command::new("lean")
        .arg("Nested.lean")
        .current_dir(dir.path())
        .output()
    {
        Ok(output) => output,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            super::lean_not_found();
            return;
        }
        Err(error) => panic!("run pinned Lean nested-unfold regression: {error}"),
    };
    let transcript = format!(
        "{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(output.status.success(), "{transcript}");
    for theorem in theorems {
        assert!(transcript.contains(theorem), "{transcript}");
    }
    assert!(!transcript.contains("sorryAx"), "{transcript}");
    assert!(!transcript.contains("AVER_STEPS_REJECTED:"), "{transcript}");
}
