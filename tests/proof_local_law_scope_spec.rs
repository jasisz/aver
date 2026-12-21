//! An induction inside another one may give a name of the outer scope a new
//! meaning. What the outer induction assumes about that name must not be
//! usable there.

/// "Every list is empty when another one is not": the inner induction
/// generalises the bound `n` of the outer one, whose law `ih` reads it.
const FALSE_CLAIM: &str = r"(steps 22 (obligation k (plain) ((xs (list int)) (zs (list int))) (op > (bi List.len (v zs)) (i 0)) (op == (bi List.len (v xs)) (i 0)) (b true)) (defs) (consts) (sums) (recs) (sigs) (shrinks) (laws) (proof (leninduct xs (op == (bi List.len (v xs)) (i 0)) (b true) (carry when) (zs) (n hn ih) (have hh (op < (bi List.len (v xs)) (op + (v n) (bi List.len (v zs)))) (linear (op < (bi List.len (v xs)) (op + (v n) (bi List.len (v zs)))) true (hn when) (1 1 1)) (leninduct zs (op == (bi List.len (v xs)) (i 0)) (b true) (carry hh) (n) (m hm ih2) (have l0 (op <= (bi List.len (list)) (i 0)) (compute (op <= (bi List.len (list)) (i 0)) (b true)) (cases (op > (bi List.len (v zs)) (i 0)) hz (law ih2 ((zs (list)) (n (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))))) (trans ((bi Bool.and (op < (bi List.len (list)) (v m)) (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list))))) (bi Bool.and (b true) (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list))))) (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list)))) (b true)) (congr (bi Bool.and (hole) (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list))))) (linear (op < (bi List.len (list)) (v m)) true (l0 hz hm) (1 1 1 1))) (rule bool.and.true_l ((b (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list))))))) (linear (op < (bi List.len (v xs)) (op + (op - (op + (bi List.len (v xs)) (i 1)) (bi List.len (list))) (bi List.len (list)))) true () (1)))) (law ih ((xs (v xs)) (zs (list (i 0)))) (trans ((bi Bool.and (op < (bi List.len (v xs)) (v n)) (op > (bi List.len (list (i 0))) (i 0))) (bi Bool.and (b true) (op > (bi List.len (list (i 0))) (i 0))) (op > (bi List.len (list (i 0))) (i 0)) (b true)) (congr (bi Bool.and (hole) (op > (bi List.len (list (i 0))) (i 0))) (linear (op < (bi List.len (v xs)) (v n)) true (hh hz) (1 1 1))) (rule bool.and.true_l ((b (op > (bi List.len (list (i 0))) (i 0))))) (compute (op > (bi List.len (list (i 0))) (i 0)) (b true)))))))))))";

/// The inner induction leaves the bound alone, so the outer law stays usable.
const TRUE_CLAIM: &str = r"(steps 22 (obligation k (plain) ((xs (list int)) (zs (list int))) (none) (op == (bi List.len (v xs)) (bi List.len (v xs))) (b true)) (defs) (consts) (sums) (recs) (sigs) (shrinks) (laws) (proof (leninduct xs (op == (bi List.len (v xs)) (bi List.len (v xs))) (b true) () (n hn ih) (leninduct zs (op == (bi List.len (v xs)) (bi List.len (v xs))) (b true) () (m hm ih2) (cases (op < (bi List.len (v xs)) (v n)) c (law ih ((xs (v xs))) (hyp c)) (rule bool.beq.refl ((a (bi List.len (v xs))))))))))";

#[test]
fn an_outer_induction_law_is_dropped_when_its_bound_is_generalised() {
    let refusal = aver::proof_kernel::verdict(FALSE_CLAIM).unwrap_err();
    assert!(refusal.contains("law ih is not cited"), "{refusal}");
}

#[test]
fn an_outer_induction_law_survives_an_unrelated_inner_induction() {
    assert_eq!(aver::proof_kernel::verdict(TRUE_CLAIM), Ok("k".to_string()));
}
