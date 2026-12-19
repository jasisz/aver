//! Functions that call each other for ever look finished one at a time. The kernel refuses a
//! script that defines one of them and gives another by its signature alone, and a `shrinks`
//! law whose loop has a member that neither has a contract nor ends by itself.
#[path = "support/aver_cmd.rs"]
mod aver_cmd;

use aver::proof_kernel::verdict;

/// `name(n) = 1 + other(n ± 1)`, with `other` given by its signature.
fn half(name: &str, other: &str, op: &str, in_loop: &str) -> String {
    let next = format!("(op + (i 1) (call {other} (op {op} (v n) (i 1))))");
    format!(
        "(steps 22 (obligation {name}.step (plain) ((n int)) (none) (call {name} (v n)) {next})
        (defs (def {name} ((n int)) int () {next})) (consts) (sums) (recs)
        (sigs ({other} (int) int ({in_loop}))) (shrinks) (laws)
        (proof (unfold {name} 0 ((v n)) ())))"
    )
}

#[test]
fn a_loop_shown_in_part_is_refused() {
    // Together the two equations give f(1) = f(1) + 2.
    for (name, other, op) in [("f", "h", "-"), ("h", "f", "+")] {
        assert_eq!(
            verdict(&half(name, other, op, name)),
            Err(format!(
                "step proof: function {other} calls back into {name}, so the script must define it"
            ))
        );
        // A partner outside the loop stays a plain closed symbol.
        assert_eq!(
            verdict(&half(name, other, op, "")),
            Ok(format!("{name}.step"))
        );
    }
}

#[test]
fn a_signature_must_state_its_loop() {
    let text = half("f", "h", "-", "").replace("(h (int) int ())", "(h (int) int)");
    assert_eq!(verdict(&text), Err("malformed signature".into()));
}

#[test]
fn shrinks_refuses_a_loop_member_that_does_not_end() {
    for file in ["partner_without_a_contract", "partner_walks_a_list"] {
        let path = aver_cmd::repo_root().join(format!("tests/fixtures/open_loops/{file}.av"));
        let out = aver_cmd::aver_command()
            .args(["proof", path.to_str().unwrap(), "--backend", "aver"])
            .output()
            .unwrap();
        let report = aver_cmd::format_output(&out);
        assert!(
            report.contains("f also recurses through h, which needs a shrinks law of its own"),
            "{file}: {report}"
        );
        assert!(!report.contains(": closed"), "{file}: {report}");
    }
}
