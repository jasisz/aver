//! Repeated sample code must not spend a VM function id per occurrence.
use aver::diagnostics::vm_verify::run_verify_for_items_vm;

#[test]
fn cartesian_law_uses_indexed_helpers_instead_of_one_function_per_sample() {
    let source = r#"module Cartesian
    intent = "Small domains must not exhaust VM function operands."

fn gather(a: Int, b: Int, c: Int, d: Int, e: Int) -> Tuple<Int, Int, Int, Int, Int>
    (a, b, c, d, e)

verify gather law cartesian
    given a: Int = 0..7
    given b: Int = 0..7
    given c: Int = 0..7
    given d: Int = 0..7
    given e: Int = 0..7
    when gather(a, b, c, d, e) != (-1, -1, -1, -1, -1)
    gather(a, b, c, d, e) => (a, b, c, d, e)
"#;
    // 32,768 distinct samples used to need 98,304 distinct helper bodies.
    // Bounded ranges of case-indexed helpers fit without shared given values.
    let items = aver::source::parse_source_with_verify_max_cases(source, 40_000).unwrap();
    let results = run_verify_for_items_vm(items, None, None, "cartesian.av")
        .expect("a Cartesian law must fit the VM function operands");
    assert_eq!(results.len(), 1);
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].skipped),
        (32_768, 0, 0)
    );
    assert_eq!(results[0].declined, 0);
}

#[test]
fn indexed_law_preserves_failures_givens_and_when_skips() {
    let source = r#"module Reports
    intent = "Keep reports and guarded skips unchanged."

fn identity(n: Int) -> Int
    n

verify identity law guarded
    given n: Int = [-1, 0, 1]
    when n != 0
    identity(n) => 1
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results = run_verify_for_items_vm(items, None, None, "reports.av").unwrap();
    let result = &results[0];
    assert_eq!((result.passed, result.failed, result.skipped), (1, 1, 1));
    assert_eq!(
        result.failures,
        vec![(
            "case 1/3 [identity(-1) == 1]".to_string(),
            "1".to_string(),
            "-1".to_string(),
        )]
    );
    assert_eq!(
        result.case_results[0].law_context.as_ref().unwrap().givens,
        vec![("n".to_string(), "-1".to_string())]
    );
    assert!(matches!(
        result.case_results[1].outcome,
        aver::checker::VerifyCaseOutcome::Skipped
    ));
    assert!(matches!(
        result.case_results[2].outcome,
        aver::checker::VerifyCaseOutcome::Pass
    ));
}

#[test]
fn fresh_heap_givens_survive_multiple_calls_and_cases() {
    let source = r#"module HeapGivens
    intent = "Keep case values alive across VM collections and independent side calls."

fn changed(v: Vector<String>) -> Option<Vector<String>>
    Vector.set(v, 0, "changed")

verify changed law original
    given v: Vector<String> = [Vector.fromList(["one"]), Vector.fromList(["two"])]
    given xs: List<String> = [["one"], ["two"], []]
    when match List.len(xs) >= 0
        true -> true
        false -> false
    when changed(v) == Option.Some(Vector.fromList(["changed"]))
    (changed(v), List.len(xs), v, Vector.get(v, 0) != Option.Some("changed")) => (Option.Some(Vector.fromList(["changed"])), List.len(xs), v, true)
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results = run_verify_for_items_vm(items, None, None, "heap_givens.av").unwrap();
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].skipped),
        (6, 0, 0)
    );
}

#[test]
fn consuming_helpers_borrow_map_and_vector_givens_across_guard_and_sides() {
    let source = r#"module BorrowedGivens
    intent = "Host-retained samples cannot be consumed by a law helper or its callees."

fn put(m: Map<Int, Int>) -> Map<Int, Int>
    Map.set(m, 2, 9)

fn change(v: Vector<Int>) -> Option<Vector<Int>>
    Vector.set(v, 0, 9)

verify put law bothSides
    given m: Map<Int, Int> = [Map.fromList([(1, 3)]), Map.fromList([(1, 4)])]
    put(m) => Map.set(m, 2, 9)

verify put law guardPreservesSample
    given m: Map<Int, Int> = [Map.fromList([(1, 3)]), Map.fromList([(1, 4)])]
    when Map.get(put(m), 2) == Option.Some(9)
    Map.get(m, 2) => Option.None

verify change law bothSides
    given v: Vector<Int> = [Vector.fromList([3]), Vector.fromList([4])]
    change(v) => Vector.set(v, 0, 9)

verify change law guardPreservesSample
    given v: Vector<Int> = [Vector.fromList([3]), Vector.fromList([4])]
    when change(v) == Option.Some(Vector.fromList([9]))
    Vector.get(v, 0) != Option.Some(9) => true
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results = run_verify_for_items_vm(items, None, None, "borrowed_givens.av").unwrap();
    assert_eq!(results.len(), 4);
    for result in results {
        assert_eq!(
            (
                result.passed,
                result.failed,
                result.skipped,
                result.declined
            ),
            (2, 0, 0, 0),
            "{:?}",
            result.failures
        );
    }
}

#[test]
fn imported_sum_givens_keep_their_nominal_identity_across_helper_calls() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("shapes.av"),
        r#"module Shapes
    exposes [Word, founded]
type Word
    Is(Int, Int)
    Surely(Word)
fn founded(word: Word) -> Bool
    true
"#,
    )
    .unwrap();
    let source = r#"module ImportedGivens
    depends [Shapes]

type Word
    Other

fn looks(places: List<Int>, word: Shapes.Word) -> Bool
    match word
        Shapes.Word.Is(place, _) -> List.contains(places, place)
        Shapes.Word.Surely(inner) -> looks(places, inner)

verify looks law guarded
    given places: List<Int> = [[], [1], [0, 1]]
    given word: Shapes.Word = [Shapes.Word.Is(0, 1), Shapes.Word.Surely(Shapes.Word.Is(1, 1))]
    given unused: Int = [0, 1]
    when looks(places, word)
    when Shapes.founded(word)
    match true
        true -> looks(places, word)
        false -> false
    => true
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results = run_verify_for_items_vm(items, None, dir.path().to_str(), "imported.av").unwrap();
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].skipped),
        (6, 0, 6)
    );
}

#[test]
fn unused_and_guarded_out_givens_are_not_forced() {
    let source = r#"module UnusedGivens
    intent = "An unused sample expression must never run."

fn spin() -> Int
    spin()

fn identity(n: Int) -> Int
    n

verify identity law unused
    given unused: Int = [spin()]
    identity(1) => 1

verify identity law skipped
    given n: Int = [spin()]
    when false
    identity(n) => n
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results = run_verify_for_items_vm(items, None, None, "unused_givens.av").unwrap();
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].declined),
        (1, 0, 0)
    );
    assert_eq!(
        (results[1].skipped, results[1].failed, results[1].declined),
        (1, 0, 0)
    );
}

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

/// Reverse-order mode only affects independent products (none in these
/// fixtures) and forces the original helper path. Compare all reporting
/// fields apart from the reverse-eval label
/// deliberately introduced to select that path.
fn compare_original_helpers(source: &str) -> Vec<aver::checker::VerifyResult> {
    let items = aver::source::parse_source(source).unwrap();
    let mut original = items.clone();
    for item in &mut original {
        if let aver::ast::TopLevel::Verify(block) = item {
            block.case_reverse_order = vec![true; block.cases.len()];
        }
    }
    let current = run_verify_for_items_vm(items, None, None, "conditional.av").unwrap();
    let original = run_verify_for_items_vm(original, None, None, "conditional.av").unwrap();
    assert_eq!(current.len(), original.len());
    for (current, original) in current.iter().zip(&original) {
        assert_eq!(
            (
                current.passed,
                current.failed,
                current.skipped,
                current.declined
            ),
            (
                original.passed,
                original.failed,
                original.skipped,
                original.declined
            )
        );
        assert_eq!(current.failures, original.failures);
        assert_eq!(current.budget, original.budget);
        assert_eq!(current.case_results.len(), original.case_results.len());
        for (current, original) in current.case_results.iter().zip(&original.case_results) {
            let current = current.clone();
            let mut original = original.clone();
            assert_eq!(current.hostile_profile, None);
            assert_eq!(original.hostile_profile.as_deref(), Some("reverse-eval"));
            original.hostile_profile = None;
            assert_eq!(format!("{current:?}"), format!("{original:?}"));
        }
    }
    current
}

#[test]
fn conditional_plain_data_preserves_values_shadowing_failures_and_skips() {
    let results = compare_original_helpers(
        r#"
record Packet
    values: List<Tuple<Int, Float>>

type Choice
    Empty
    Full(Packet)

fn keep(choice: Choice) -> Choice
    choice

verify keep law data
    given choice: Choice = [Choice.Empty, Choice.Full(Packet(values = [(1, -1.5), (-9223372036854775809, 0.0)]))]
    given flag: Bool = [true, false]
    given n: Int = [1, 2]
    when match flag
        true -> true
        false -> false
    match Option.Some(7)
        Option.Some(n) -> (n, keep(choice), ["data"], Unit)
        Option.None -> (0, Choice.Empty, [], Unit)
    => (7, choice, ["data"], Unit)

verify keep law failure
    given choice: Choice = [Choice.Empty, Choice.Full(Packet(values = []))]
    match true
        true -> keep(choice)
        false -> Choice.Empty
    => Choice.Empty
"#,
    );
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].skipped),
        (4, 0, 4)
    );
    assert_eq!((results[1].passed, results[1].failed), (1, 1));
}

#[test]
fn error_propagation_in_sides_and_guards_preserves_reports() {
    let results = compare_original_helpers(
        r#"
fn keep(n: Int) -> Int
    n

verify keep law propagation
    given value: Result<Int, String> = [Result.Ok(1), Result.Err("side failed")]
    keep(value?) => 1

verify keep law rightPropagation
    given value: Result<Int, String> = [Result.Ok(1), Result.Err("right failed")]
    keep(1) => value?

verify keep law guardPropagation
    given flag: Result<Bool, String> = [Result.Ok(true), Result.Ok(false), Result.Err("guard failed")]
    when flag?
    keep(1) => 1
"#,
    );
    assert_eq!((results[0].passed, results[0].failed), (1, 1));
    assert_eq!((results[1].passed, results[1].failed), (1, 1));
    assert_eq!(
        (results[2].passed, results[2].failed, results[2].skipped),
        (1, 1, 1)
    );
}

#[test]
fn failing_or_diverging_givens_in_untaken_match_arms_are_not_forced() {
    let results = compare_original_helpers(
        r#"
fn spin() -> Int
    spin()

fn keep(n: Int) -> Int
    n

verify keep law untakenFailure
    given n: Int = [Int.div(1, 0)?]
    match false
        true -> keep(n)
        false -> 7
    => 7

verify keep law untakenLoop
    given n: Int = [spin()]
    match false
        true -> keep(n)
        false -> 7
    => 7
"#,
    );
    for result in results {
        assert_eq!((result.passed, result.failed, result.declined), (1, 0, 0));
    }
}

#[test]
fn uppercase_module_functions_are_not_plain_data_constructors() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("trap.av"),
        "module Trap\n    exposes [Loop]\n\nfn Loop(n: Int) -> Int\n    Loop(n)\n",
    )
    .unwrap();
    let source = r#"module UppercaseCall
    depends [Trap]

fn keep(n: Int) -> Int
    n

verify keep law untaken
    given n: Int = [Trap.Loop(0)]
    match false
        true -> keep(n)
        false -> 7
    => 7
"#;
    let items = aver::source::parse_source(source).unwrap();
    let results =
        run_verify_for_items_vm(items, None, dir.path().to_str(), "uppercase.av").unwrap();
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].declined),
        (1, 0, 0)
    );
}

#[test]
fn indexed_ranges_keep_pattern_bindings_within_vm_local_operands() {
    let source = r#"fn tuple(n: Int) -> Tuple<Int, Int, Int, Int>
    match n <= 0
        true -> (0, 1, 2, 3)
        false -> tuple(n - 1)

verify tuple law fields
    given n: Int = 0..127
    match tuple(n)
        (a, b, c, d) -> a + b + c + d
    => 6
"#;
    // One 128-case helper would allocate more than 512 locals, even though
    // each original case fits. Splitting ranges must preserve all cases and
    // their costs, not make Match expressions ineligible for indexed helpers.
    let results = compare_original_helpers(source);
    assert_eq!(
        (results[0].passed, results[0].failed, results[0].declined),
        (128, 0, 0)
    );
}
