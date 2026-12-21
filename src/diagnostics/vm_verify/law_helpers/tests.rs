use super::*;

const LAW: &str = "fn pair(a: Int, b: Int) -> Tuple<Int, Int>\n    (a, b)\n\nverify pair law product\n    given a: Int = [1, 1, 2]\n    given b: Int = [3, 4, 5]\n    when a < b\n    pair(a, b) => (a, b)\n";

fn block() -> VerifyBlock {
    let items = crate::source::parse_source(LAW).unwrap();
    merge_verify_blocks(&items).remove(0)
}

#[test]
fn helper_count_is_distinct_domains_plus_sides_and_guard() {
    let block = block();
    let mut items = Vec::new();
    let plans = build_verify_vm_plans(&mut items, &[block], &[]);
    assert_eq!(items.len(), 2 + 3 + 3);
    assert_eq!(plans[0].cases.len(), 9);
    assert!(plans[0].cases.iter().all(|c| c.arguments.is_some()));
    assert!(
        plans[0]
            .cases
            .iter()
            .all(|c| c.left == plans[0].cases[0].left)
    );
    let TopLevel::FnDef(left) = &items[0] else {
        panic!("left helper")
    };
    assert_eq!(
        left.params,
        vec![("a".into(), "Int".into()), ("b".into(), "Int".into())]
    );
}

#[test]
fn exceptional_cases_use_the_original_path_individually() {
    let mut block = block();
    block.case_hostile_origins[0] = true;
    block.case_hostile_profiles[1] = vec![("Time.now".into(), "frozen".into())];
    block.case_reverse_order[2] = true;
    block.cases[3].0 = Spanned::bare(Expr::Literal(crate::ast::Literal::Int(99)));
    let VerifyKind::Law(law) = &mut block.kind else {
        unreachable!()
    };
    law.sample_guards[4] = Spanned::bare(Expr::Literal(crate::ast::Literal::Bool(false)));
    block.case_givens[5].clear();
    let plans = build_verify_vm_plans(&mut Vec::new(), &[block], &[]);
    assert!(plans[0].cases[..6].iter().all(|c| c.arguments.is_none()));
    assert!(plans[0].cases[6..].iter().all(|c| c.arguments.is_some()));
}

#[test]
fn trace_process_cases_and_callable_givens_keep_original_helpers() {
    for variant in 0..5 {
        let mut block = block();
        match variant {
            0 => block.trace = true,
            1 => {
                block.process_verification = Some(crate::ast::ProcessVerification {
                    source_fn_name: "pair".into(),
                    driver: "driver".into(),
                })
            }
            2 => block.kind = VerifyKind::Cases,
            3 | 4 => {
                let VerifyKind::Law(law) = &mut block.kind else {
                    unreachable!()
                };
                law.givens[0].type_name = if variant == 3 {
                    "Time.now"
                } else {
                    "Fn(Int) -> Int"
                }
                .into();
            }
            _ => unreachable!(),
        }
        let plans = build_verify_vm_plans(&mut Vec::new(), &[block], &[]);
        assert!(
            plans[0].cases.iter().all(|c| c.arguments.is_none()),
            "variant {variant}"
        );
    }
}

#[test]
fn substitution_sensitive_templates_keep_original_helpers() {
    for claim in [
        "Int.div(a, b) => 0",
        "Vector.new(a, b) => Vector.fromList([])",
    ] {
        let source = LAW.replace("pair(a, b) => (a, b)", claim);
        let items = crate::source::parse_source(&source).unwrap();
        let plans = build_verify_vm_plans(&mut Vec::new(), &merge_verify_blocks(&items), &[]);
        assert!(
            plans[0].cases.iter().all(|c| c.arguments.is_none()),
            "{claim}"
        );
    }
}

fn plans_for(source: &str) -> (Vec<TopLevel>, Vec<VmVerifyPlan>) {
    let mut items = crate::source::parse_source(source).unwrap();
    let blocks = merge_verify_blocks(&items);
    let start = items.len();
    let plans = build_verify_vm_plans(&mut items, &blocks, &[]);
    (items.split_off(start), plans)
}

#[test]
fn match_templates_accept_each_plain_data_shape() {
    for (ty, value) in [
        ("Int", "1"),
        ("Int", "-1"),
        ("Int", "-9223372036854775809"),
        ("Float", "-1.5"),
        ("Bool", "true"),
        ("String", "\"data\""),
        ("Unit", "Unit"),
        ("List<Int>", "[1, -2]"),
        ("Vector<Int>", "Vector.fromList([])"),
        ("Vector<Int>", "Vector.fromList([1, -2])"),
        (
            "Vector<Choice>",
            "Vector.fromList([Choice.Empty, Choice.Full(Packet(values = [1]))])",
        ),
        ("Tuple<Int, Bool>", "(1, true)"),
        ("Packet", "Packet(values = [1, -2])"),
        ("Choice", "Choice.Empty"),
        ("Choice", "Choice.Full(Packet(values = [1]))"),
        ("Option<Int>", "Option.None"),
        ("Option<Int>", "Option.Some(-1)"),
        ("Result<Option<Int>, String>", "Result.Ok(Option.Some(1))"),
        ("Result<Int, String>", "Result.Err(\"data\")"),
    ] {
        let source = format!(
            "record Packet\n    values: List<Int>\n\ntype Choice\n    Empty\n    Full(Packet)\n\nfn keep(value: {ty}) -> {ty}\n    value\n\nverify keep law conditional\n    given value: {ty} = [{value}]\n    given flag: Bool = [true, false]\n    match flag\n        true -> keep(value)\n        false -> value\n    => value\n"
        );
        let (_, plans) = plans_for(&source);
        assert!(
            plans[0].cases.iter().all(|c| c.arguments.is_some()),
            "{value}"
        );
    }
}

#[test]
fn match_templates_refuse_computed_values_per_case() {
    let source = "fn spin() -> Int\n    spin()\n\nfn keep(n: Int) -> Int\n    n\n\nverify keep law conditional\n    given n: Int = [1, spin(), Int.div(1, 0)?, 1 + 2]\n    match false\n        true -> keep(n)\n        false -> 7\n    => 7\n";
    let (_, plans) = plans_for(source);
    assert!(plans[0].cases[0].arguments.is_some());
    assert!(plans[0].cases[1..].iter().all(|c| c.arguments.is_none()));

    for value in [
        "Option.Some(spin())",
        "Result.Ok(spin())",
        "[spin()]",
        "(1, spin())",
        "Packet(value = spin())",
        "Vector.fromList([spin()])",
        "Vector.fromList(makeList())",
    ] {
        let source = source.replace("[1, spin(), Int.div(1, 0)?, 1 + 2]", &format!("[{value}]"));
        let (_, plans) = plans_for(&source);
        assert!(plans[0].cases[0].arguments.is_none(), "{value}");
    }
}

#[test]
fn error_propagation_templates_require_plain_givens() {
    for claim in ["Result.Ok(a)? => a", "pair(Result.Ok(a)?, b) => (a, b)"] {
        let (_, plans) = plans_for(&LAW.replace("pair(a, b) => (a, b)", claim));
        assert!(plans[0].cases.iter().all(|c| c.arguments.is_some()));
        let (_, plans) = plans_for(
            &LAW.replace("pair(a, b) => (a, b)", claim)
                .replace("[3, 4, 5]", "[spin()]"),
        );
        assert!(plans[0].cases.iter().all(|c| c.arguments.is_none()));
    }
}

#[test]
fn conditional_guards_and_shadowed_pattern_bindings_share_helpers() {
    let source = "fn keep(n: Int) -> Int\n    n\n\nverify keep law shadowed\n    given n: Int = [1, 2]\n    given flag: Bool = [true, false]\n    when match flag\n        true -> Result.Ok(true)?\n        false -> false\n    match Option.Some(7)\n        Option.Some(n) -> keep(n)\n        Option.None -> 0\n    => 7\n";
    let (helpers, plans) = plans_for(source);
    assert_eq!(
        helpers.len(),
        3 + 2,
        "the shadowed n needs no value helpers"
    );
    assert!(plans[0].cases.iter().all(|c| c.arguments.is_some()));
    assert!(plans[0].cases[0].arguments.as_ref().unwrap().used[0].is_empty());
}

#[test]
fn unused_givens_emit_no_value_helpers() {
    let source = LAW
        .replace("pair(a, b) => (a, b)", "pair(1, 2) => (1, 2)")
        .replace("    when a < b\n", "");
    let (helpers, plans) = plans_for(&source);
    assert_eq!(helpers.len(), 2);
    assert_eq!(plans[0].cases.len(), 9);
    assert!(plans[0].cases.iter().all(|c| {
        c.arguments
            .as_ref()
            .unwrap()
            .values
            .iter()
            .all(Option::is_none)
    }));
}

#[test]
fn plain_data_helpers_share_code_across_blocks_and_locations() {
    let source = "fn keep(n: Option<List<Int>>) -> Option<List<Int>>\n    n\n\nverify keep law first\n    given n: Option<List<Int>> = [Option.Some([1, -2]), Option.None]\n    keep(n) => n\n\nverify keep law second\n    given other: Option<List<Int>> = [Option.Some([1, -2]), Option.None]\n    keep(other) => other\n";
    let (helpers, plans) = plans_for(source);
    assert_eq!(
        helpers.len(),
        2 + 2 * 2,
        "two data helpers and two sides per law"
    );
    for (first, second) in plans[0].cases.iter().zip(&plans[1].cases) {
        assert_eq!(
            first.arguments.as_ref().unwrap().values,
            second.arguments.as_ref().unwrap().values
        );
    }
}
