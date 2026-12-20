//! Repeated sample code must not spend a VM function id per occurrence.
use aver::diagnostics::vm_verify::run_verify_for_items_vm;

#[test]
fn repeated_samples_all_run_and_false_results_still_fail() {
    for (expected, should_pass) in [(1, true), (2, false)] {
        // Previously each of the 33,000 samples made two functions, which
        // exceeded the VM's 16-bit function operand before any sample ran.
        let source = format!(
            r#"module Repeated
    intent = "Repeated sample code."

fn identity(n: Int) -> Int
    n

verify identity law repeated
    given unused: Int = 0..32999
    identity(1) => {expected}
"#
        );
        let items = aver::source::parse_source_with_verify_max_cases(&source, 40_000)
            .expect("the declared domain fits the explicit parser limit");
        let results = run_verify_for_items_vm(items, None, None, "repeated.av")
            .expect("repeated code fits the VM function operands");
        assert_eq!(results.len(), 1);
        let result = &results[0];
        assert_eq!(result.passed + result.failed, 33_000);
        assert_eq!(result.passed == 33_000, should_pass);
        assert_eq!(result.failed == 33_000, !should_pass);
    }
}
