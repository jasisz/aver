//! Induction on a measure (`(measure (claim …)…)`): each claim may be cited
//! only where its measure is nonnegative and smaller than the current one.

const GIVENS: &str = "((n int))";

fn script(goal: &str, claims: &str) -> String {
    format!(
        "(steps 22 (obligation k (plain) {GIVENS} (none) {goal} (b true)) (defs) (consts) \
         (sums) (recs) (sigs) (shrinks) (laws) (proof (measure {claims})))"
    )
}

fn claim(key: &str, goal: &str, entries: &str, proof: &str) -> String {
    format!("(claim (law {key} (plain) {GIVENS} (none) {goal} (b true)) ({entries}) {proof})")
}

fn verdict(text: &str) -> Result<String, String> {
    aver::proof_kernel::verdict(text)
}

/// `a = true` and `b = true` give `(a and b) = true`.
fn both(a: &str, b: &str, pa: &str, pb: &str) -> String {
    format!(
        "(trans ((bi Bool.and {a} {b}) (bi Bool.and (b true) {b}) {b} (b true)) \
         (congr (bi Bool.and (hole) {b}) {pa}) (rule bool.and.true_l ((b {b}))) {pb})"
    )
}

const FALSE: &str = "(op <= (v n) (i 0))";
const TRUE: &str = "(op == (v n) (v n))";

/// The claim cited at `at`, its two lines each claimed by the proof given.
fn cite(at: &str, nonnegative: &str, smaller: &str) -> String {
    let a = format!("(op <= (i 0) {at})");
    let less = format!("(op < {at} (v __measure_1))");
    let never = format!("(bi Bool.and (op == {at} (v __measure_1)) (b false))");
    let b = format!("(bi Bool.or {less} {never})");
    let or = format!(
        "(trans ({b} (bi Bool.or (b true) {never}) (b true)) \
         (congr (bi Bool.or (hole) {never}) {smaller}) (rule bool.or.true_l ((b {never}))))"
    );
    format!(
        "(law ih ((__smaller_n {at})) {})",
        both(&a, &b, nonnegative, &or)
    )
}

fn linear(goal: &str, hyps: &str, weights: &str) -> String {
    format!("(linear {goal} true ({hyps}) ({weights}))")
}

/// Where `n` is positive, cite the claim at `n - 1`; otherwise close by
/// reflexivity. Every side condition is proved.
#[test]
fn a_claim_is_cited_at_a_smaller_nonnegative_measure() {
    let at = "(op - (v n) (i 1))";
    let cited = format!(
        "(have used (op == {at} {at}) {} (rule bool.beq.refl ((a (v n)))))",
        cite(
            at,
            &linear(&format!("(op <= (i 0) {at})"), "c", "1 1"),
            &linear(&format!("(op < {at} (v __measure_1))"), "le", "1 1"),
        )
    );
    let le = "(op <= (v n) (v __measure_1))";
    let proof = format!(
        "(have le {le} (trans ({le} (op <= (v __measure_1) (v __measure_1)) (b true)) \
         (congr (op <= (hole) (v __measure_1)) (rule int.eq.of_beq ((a (v n)) (b (v __measure_1))) (hyp when))) \
         (linear (op <= (v __measure_1) (v __measure_1)) true () (1))) \
         (cases (op > (v n) (i 0)) c {cited} (rule bool.beq.refl ((a (v n))))))"
    );
    assert_eq!(
        verdict(&script(TRUE, &claim("ih", TRUE, "(v n)", &proof))),
        Ok("k".into())
    );
}

#[test]
fn a_claim_cannot_be_cited_at_its_own_measure() {
    let cited = cite(
        "(v n)",
        "(hyp c)",
        &linear("(op < (v n) (v __measure_1))", "", "1"),
    );
    // Only `n < n` is left to prove where `n` is not negative.
    let proof = format!(
        "(cases (op <= (i 0) (v n)) c {cited} {})",
        linear(FALSE, "c", "1 1")
    );
    let why = verdict(&script(FALSE, &claim("ih", FALSE, "(v n)", &proof))).unwrap_err();
    assert!(
        why.contains("cases.true/premise.0/trans.2") && why.contains("the weights do not add up"),
        "{why}"
    );
}

/// `n - 1` is smaller but may be negative: the descent would never end.
#[test]
fn a_claim_cannot_be_cited_at_a_negative_measure() {
    let at = "(op - (v n) (i 1))";
    let le = "(op <= (v n) (v __measure_1))";
    let smaller = format!(
        "(have le {le} (trans ({le} (op <= (v __measure_1) (v __measure_1)) (b true)) \
         (congr (op <= (hole) (v __measure_1)) (rule int.eq.of_beq ((a (v n)) (b (v __measure_1))) (hyp when))) \
         (linear (op <= (v __measure_1) (v __measure_1)) true () (1))) {})",
        linear(&format!("(op < {at} (v __measure_1))"), "le", "1 1")
    );
    let why = verdict(&script(
        FALSE,
        &claim(
            "ih",
            FALSE,
            "(v n)",
            &format!(
                "(have used (op <= {at} (i 0)) {} {})",
                cite(
                    at,
                    &linear(&format!("(op <= (i 0) {at})"), "", "1"),
                    &smaller
                ),
                linear(FALSE, "used", "1 1")
            ),
        ),
    ))
    .unwrap_err();
    assert!(
        why.contains("measure claim ih") && why.contains("the weights do not add up"),
        "{why}"
    );
}

#[test]
fn the_premise_of_a_claim_cannot_be_left_out() {
    let why = verdict(&script(
        FALSE,
        &claim("ih", FALSE, "(v n)", "(law ih ((__smaller_n (v n))))"),
    ))
    .unwrap_err();
    assert!(why.contains("premise"), "{why}");
}

/// The bound of the current measure is a variable: an inner induction that
/// varied it would make the hypothesis hold at every measure.
#[test]
fn an_inner_induction_over_the_bound_drops_the_claims() {
    let goal = "(op == (bi List.len (v xs)) (i 0))";
    let givens = "((n int) (xs (list int)))";
    let inner = format!(
        "(leninduct xs {goal} (b true) (__measure_1) (b hb lh) (law ih ((__smaller_n (v n)) (__smaller_xs (v xs))) (hyp hb)))"
    );
    let text = format!(
        "(steps 22 (obligation k (plain) {givens} (none) {goal} (b true)) (defs) (consts) (sums) \
         (recs) (sigs) (shrinks) (laws) (proof (measure (claim (law ih (plain) {givens} (none) \
         {goal} (b true)) ((v n)) {inner}))))"
    );
    let why = verdict(&text).unwrap_err();
    assert!(why.contains("law ih is not cited"), "{why}");
}

#[test]
fn the_shape_of_the_induction_is_checked() {
    let refl = "(rule bool.beq.refl ((a (v n))))";
    let other = "(op == (i 1) (i 1))";
    let nested = format!("(measure {})", claim("inner", TRUE, "(v n)", refl));
    for (claims, want) in [
        (String::new(), "differ in length or are empty"),
        (claim("ih", TRUE, "", refl), "differ in length or are empty"),
        (
            claim("a", TRUE, "(v n)", refl) + &claim("b", TRUE, "(v n) (v n)", refl),
            "differ in length or are empty",
        ),
        (
            claim("ih", other, "(v n)", "(compute (op == (i 1) (i 1)) (b true))"),
            "is the statement to prove",
        ),
        (claim("ih", TRUE, "(b true)", refl), "is not an Int"),
        (
            claim("ih", TRUE, "(v n)", refl) + &claim("ih", TRUE, "(v n)", refl),
            "repeat",
        ),
        (claim("ih", TRUE, "(v n)", &nested), "requires an ordinary proof"),
        (
            "(claim (law ih (ends f) ((n int)) (none) (op == (v n) (v n)) (b true)) ((v n)) (hyp h))".into(),
            "cannot say that f ends",
        ),
        (
            claim("a", TRUE, "(v n)", refl) + &claim("b", FALSE, "(v n)", "(hyp when)"),
            "measure claim b",
        ),
    ] {
        let why = verdict(&script(TRUE, &claims)).expect_err(want);
        assert!(why.contains(want), "wanted {want}, got {why}");
    }
}
