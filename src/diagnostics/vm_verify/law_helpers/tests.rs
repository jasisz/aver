use super::*;

const LAW: &str = "fn pair(a: Int, b: Int) -> Tuple<Int, Int>\n    (a, b)\n\nverify pair law product\n    given a: Int = [1, 1, 2]\n    given b: Int = [3, 4, 5]\n    when a < b\n    pair(a, b) => (a, b)\n";

fn block() -> VerifyBlock {
    let items = crate::source::parse_source(LAW).unwrap();
    merge_verify_blocks(&items).remove(0)
}

#[test]
fn one_indexed_helper_per_side_and_guard() {
    let block = block();
    let mut items = Vec::new();
    let plans = build_verify_vm_plans(&mut items, &[block]);
    assert_eq!(items.len(), 3);
    assert_eq!(plans[0].cases.len(), 9);
    assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_some()));
    assert!(
        plans[0]
            .cases
            .iter()
            .all(|c| c.left.name == plans[0].cases[0].left.name)
    );
    let TopLevel::FnDef(left) = &items[0] else {
        panic!("left helper")
    };
    assert_eq!(left.params, vec![(INDEX.into(), "Int".into())]);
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
    let plans = build_verify_vm_plans(&mut Vec::new(), &[block]);
    assert!(
        plans[0].cases[..3]
            .iter()
            .all(|c| c.left.dispatch.is_none())
    );
    assert!(
        plans[0].cases[3..]
            .iter()
            .all(|c| c.left.dispatch.is_some())
    );
}

#[test]
fn trace_and_process_cases_keep_original_helpers() {
    for process in [false, true] {
        let mut block = block();
        if process {
            block.process_verification = Some(crate::ast::ProcessVerification {
                source_fn_name: "pair".into(),
                driver: "driver".into(),
            });
        } else {
            block.trace = true;
        }
        let plans = build_verify_vm_plans(&mut Vec::new(), &[block]);
        assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_none()));
    }
}

#[test]
fn substitution_sensitive_templates_use_the_expanded_case() {
    for claim in [
        "Int.div(a, b) => 0",
        "Vector.new(a, b) => Vector.fromList([])",
    ] {
        let source = LAW.replace("pair(a, b) => (a, b)", claim);
        let items = crate::source::parse_source(&source).unwrap();
        let plans = build_verify_vm_plans(&mut Vec::new(), &merge_verify_blocks(&items));
        assert!(
            plans[0].cases.iter().all(|c| c.left.dispatch.is_some()),
            "{claim}"
        );
    }
}

fn plans_for(source: &str) -> (Vec<TopLevel>, Vec<VmVerifyPlan>) {
    let mut items = crate::source::parse_source(source).unwrap();
    let blocks = merge_verify_blocks(&items);
    let start = items.len();
    let plans = build_verify_vm_plans(&mut items, &blocks);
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
            plans[0].cases.iter().all(|c| c.left.dispatch.is_some()),
            "{value}"
        );
    }
}

#[test]
fn match_templates_keep_computed_values_inside_their_branches() {
    let source = "fn spin() -> Int\n    spin()\n\nfn keep(n: Int) -> Int\n    n\n\nverify keep law conditional\n    given n: Int = [1, spin(), Int.div(1, 0)?, 1 + 2]\n    match false\n        true -> keep(n)\n        false -> 7\n    => 7\n";
    let (_, plans) = plans_for(source);
    assert!(plans[0].cases[0].left.dispatch.is_some());
    assert!(
        plans[0].cases[1..]
            .iter()
            .all(|c| c.left.dispatch.is_some())
    );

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
        assert!(plans[0].cases[0].left.dispatch.is_some(), "{value}");
    }
}

#[test]
fn error_propagation_templates_keep_computed_givens() {
    for claim in ["Result.Ok(a)? => a", "pair(Result.Ok(a)?, b) => (a, b)"] {
        let (_, plans) = plans_for(&LAW.replace("pair(a, b) => (a, b)", claim));
        assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_some()));
        let (_, plans) = plans_for(
            &LAW.replace("pair(a, b) => (a, b)", claim)
                .replace("[3, 4, 5]", "[spin()]"),
        );
        assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_some()));
    }
}

#[test]
fn conditional_guards_and_shadowed_pattern_bindings_share_helpers() {
    let source = "fn keep(n: Int) -> Int\n    n\n\nverify keep law shadowed\n    given n: Int = [1, 2]\n    given flag: Bool = [true, false]\n    when match flag\n        true -> Result.Ok(true)?\n        false -> false\n    match Option.Some(7)\n        Option.Some(n) -> keep(n)\n        Option.None -> 0\n    => 7\n";
    let (helpers, plans) = plans_for(source);
    assert_eq!(helpers.len(), 3);
    assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_some()));
}

#[test]
fn unused_givens_emit_no_value_helpers() {
    let source = LAW
        .replace("pair(a, b) => (a, b)", "pair(1, 2) => (1, 2)")
        .replace("    when a < b\n", "");
    let (helpers, plans) = plans_for(&source);
    assert_eq!(helpers.len(), 2);
    assert_eq!(plans[0].cases.len(), 9);
    assert!(plans[0].cases.iter().all(|c| c.left.dispatch.is_some()));
}

#[test]
fn large_blocks_use_bounded_ranges_and_logarithmic_selection() {
    let source = LAW.replace("[1, 1, 2]", "0..299");
    let (helpers, plans) = plans_for(&source);
    assert!(
        helpers.len() < 60,
        "{} helpers for 900 cases",
        helpers.len()
    );
    for (i, case) in plans[0].cases.iter().enumerate() {
        let d = case.left.dispatch.as_ref().unwrap();
        assert_eq!(d.index, i);
        assert!(d.prefix_steps <= 3 * 7);
    }
    let source =
        "fn keep(n: Int) -> Int\n    n\n\nverify keep\n    keep(1) => 1\n    keep(2) => 2\n";
    let (helpers, plans) = plans_for(source);
    assert_eq!(helpers.len(), 2);
    assert_eq!(plans[0].cases[0].left.name, plans[0].cases[1].left.name);
}

#[test]
fn indexed_helpers_match_original_values_errors_and_steps() {
    let source = "fn keep(n: Int) -> Int\n    n\n\nfn divide(n: Int) -> Result<Int, String>\n    Int.div(7, n)\n\nverify keep law fresh\n    given n: Int = [0, 1, 2, 3, 4]\n    when n >= 0\n    keep(n) => n\n";
    for claim in [
        "keep(n) => n",
        "Result.Ok(keep(n))? => n",
        "divide(n)? => 7",
        "match n == 0\n        true -> keep(n)\n        false -> n + 1\n    => n",
    ] {
        let source = source.replace("keep(n) => n", claim);
        let mut items = crate::source::parse_source(&source).unwrap();
        let len = items.len();
        let tc = crate::ir::pipeline::front_gate(
            &mut items,
            &crate::ir::TypecheckMode::Full { base_dir: None },
            len,
            &Default::default(),
        );
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        let blocks = merge_verify_blocks(&items);
        let plans = build_verify_vm_plans(&mut items, &blocks);
        let block = &blocks[0];
        let mut originals = Vec::new();
        for (i, (lhs, rhs)) in block.cases.iter().enumerate() {
            for (side, expr, wrapped) in [
                ("left", lhs, true),
                ("right", rhs, true),
                ("guard", guard(block, i).unwrap(), false),
            ] {
                let name = format!("__original_{i}_{side}");
                items.push(make_verify_helper(
                    name.clone(),
                    block.line,
                    expr.clone(),
                    wrapped,
                ));
                originals.push(VerifyHelper::plain(name));
            }
        }
        let lowered = lower_verify_items(&mut items, &[], &tc.capabilities);
        let mut arena = Arena::new();
        vm::register_service_types(&mut arena);
        let (code, globals) = vm::compile_program_with_modules(
            &lowered.resolved_items,
            &lowered.symbol_table,
            &mut arena,
            None,
            "costs.av",
            lowered.analysis.as_ref(),
        )
        .unwrap();
        let mut machine = vm::VM::new(code, globals, arena);
        for (i, case) in plans[0].cases.iter().enumerate() {
            for (side, helper) in [&case.left, &case.right, case.guard.as_ref().unwrap()]
                .into_iter()
                .enumerate()
            {
                let mut zero_steps = 0;
                assert!(matches!(
                    helper.call(&mut machine, 0, &mut zero_steps),
                    Err(VerifyCallFailure::StepLimit { limit: 0 })
                ));
                assert_eq!(zero_steps, 0);
                let mut actual_steps = 0;
                let mut original_steps = 0;
                let actual = helper
                    .call(&mut machine, 1_000_000, &mut actual_steps)
                    .map_err(|e| e.message());
                let original = originals[3 * i + side]
                    .call(&mut machine, 1_000_000, &mut original_steps)
                    .map_err(|e| e.message());
                assert_eq!(
                    format!("{actual:?}"),
                    format!("{original:?}"),
                    "{claim} case {i} side {side}"
                );
                assert_eq!(actual_steps, original_steps, "{claim} case {i} side {side}");
            }
        }
    }
}
