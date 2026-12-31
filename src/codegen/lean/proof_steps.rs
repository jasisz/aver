//! Lean rendering of proof steps (`crate::ir::proof_steps`).
//!
//! A step script becomes one explicit term: `Eq.trans`, `Eq.symm`,
//! `congrArg`, and an application of one lemma per rule. The Lean-specific
//! parts are exactly two tables: wall rule → `AverSteps.*` lemma name (the
//! lemmas live in the prelude, proved once), and law → theorem name.
//! Definitions are opened through `__aver_unfold_<n>` lemmas stated next
//! to the law, one per (function, arm), never through Lean's own equation
//! numbering. An intermediate equation is stated with `show` where its
//! term does not already say it, so the kernel checks the data and
//! elaboration never searches.

use std::collections::BTreeMap;

use crate::ast::{BinOp, Spanned, VerifyKind};
use crate::codegen::CodegenContext;
use crate::ir::hir::{ResolvedCallee, ResolvedExpr, ResolvedPattern};
use crate::ir::identity::FnId;
use crate::ir::proof_steps::claim::{Hyps, arm_equation, claim_with};
use crate::ir::proof_steps::term::{self, HOLE, Term};
use crate::ir::proof_steps::{Eqn, Proof, Script, WallRule};

use super::expr::{aver_name_to_lean, emit_expr};
use super::types::type_to_lean;

mod finite_locals;
mod tuple_split;

/// The prelude section the rendered terms rely on. Each lemma is the Lean
/// statement of one wall rule (`crate::ir::proof_steps::rules`).
pub(crate) const LEAN_PRELUDE_AVER_STEPS: &str = r#"namespace AverSteps
-- `==` on a type with decidable equality is lawful by evaluation. Core's
-- instance is proved with `propext` and `Quot.sound`; this one with neither,
-- so a step that reads `a == b` as `a = b` on an `Int` adds no axiom. Both
-- prove a `Prop`, so which one is found changes no term.
instance (priority := high) lawfulBEqOfDecidableEq {α : Type _} [DecidableEq α] :
    LawfulBEq α where
  eq_of_beq h := of_decide_eq_true h
  rfl := decide_eq_true rfl
theorem bool_cases {P : Prop} (c : Bool) (hf : c = false → P) (ht : c = true → P) : P := by
  cases c
  · exact hf rfl
  · exact ht rfl
theorem and_true_l (b : Bool) : (true && b) = b := rfl
theorem and_false_l (b : Bool) : (false && b) = false := rfl
theorem and_true_r (a : Bool) : (a && true) = a := by cases a <;> rfl
theorem and_false_r (a : Bool) : (a && false) = false := by cases a <;> rfl
theorem or_true_l (b : Bool) : (true || b) = true := rfl
theorem or_false_l (b : Bool) : (false || b) = b := rfl
theorem or_true_r (a : Bool) : (a || true) = true := by cases a <;> rfl
theorem or_false_r (a : Bool) : (a || false) = a := by cases a <;> rfl
theorem ne_def {α : Type} [BEq α] (a b : α) : (a != b) = !(a == b) := rfl
theorem and_elim_l (a b : Bool) (h : (a && b) = true) : a = true := by
  cases a <;> cases b <;> first | rfl | exact absurd h (by decide)
theorem and_elim_r (a b : Bool) (h : (a && b) = true) : b = true := by
  cases a <;> cases b <;> first | rfl | exact absurd h (by decide)
theorem eq_of_le_ge (a b : Int) (h1 : decide (a <= b) = true) (h2 : decide (a >= b) = true) :
    (a == b) = true :=
  beq_iff_eq.mpr (Int.le_antisymm (of_decide_eq_true h1) (of_decide_eq_true h2))
theorem mul_nonneg (a b : Int) (h1 : decide (0 <= a) = true) (h2 : decide (0 <= b) = true) :
    decide (0 <= a * b) = true :=
  decide_eq_true (Int.mul_nonneg (of_decide_eq_true h1) (of_decide_eq_true h2))
theorem eq_false_of_lt (a b : Int) (h : decide (a < b) = true) : (a == b) = false :=
  beq_eq_false_iff_ne.mpr (Int.ne_of_lt (of_decide_eq_true h))
theorem eq_false_of_gt (a b : Int) (h : decide (a > b) = true) : (a == b) = false :=
  beq_eq_false_iff_ne.mpr (Int.ne_of_gt (of_decide_eq_true h))
theorem eq_of_beq {α : Type} [BEq α] [LawfulBEq α] (a b : α) (h : (a == b) = true) : a = b :=
  beq_iff_eq.mp h
theorem beq_refl {α : Type} [BEq α] [ReflBEq α] (a : α) : (a == a) = true := beq_self_eq_true a
theorem beq_symm {α : Type} [BEq α] [LawfulBEq α] (a b : α) : (a == b) = (b == a) :=
  Bool.eq_iff_iff.mpr (by rw [beq_iff_eq, beq_iff_eq]; exact eq_comm)
theorem int_div_ok (a k : Int) (h : (k == 0) = false) :
    (if k == 0 then Except.error "division by zero" else Except.ok (a / k) : Except String Int) =
      Except.ok (a / k) := by
  simp [h]
theorem int_mod_ok (a k : Int) (h : (k == 0) = false) :
    (if k == 0 then Except.error "division by zero" else Except.ok (a % k) : Except String Int) =
      Except.ok (a % k) := by
  simp [h]
theorem mod_range (a k : Int) (h : decide (k > 0) = true) :
    (decide (0 <= a % k) && decide (a % k < k)) = true := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h ⊢
  exact ⟨Int.emod_nonneg a (by omega), Int.emod_lt_of_pos a h⟩
theorem int_min_le (a b : Int) (h : decide (a <= b) = true) : min a b = a :=
  Int.min_eq_left (of_decide_eq_true h)
theorem int_min_gt (a b : Int) (h : decide (a <= b) = false) : min a b = b :=
  Int.min_eq_right (Int.le_of_lt (Int.not_le.mp (of_decide_eq_false h)))
theorem int_max_le (a b : Int) (h : decide (a <= b) = true) : max a b = b :=
  Int.max_eq_right (of_decide_eq_true h)
theorem int_max_gt (a b : Int) (h : decide (a <= b) = false) : max a b = a :=
  Int.max_eq_left (Int.le_of_lt (Int.not_le.mp (of_decide_eq_false h)))
theorem int_abs_neg (a : Int) (h : decide (a < 0) = true) : ((a : Int).natAbs : Int) = 0 - a := by
  rw [Int.zero_sub]; exact Int.ofNat_natAbs_of_nonpos (Int.le_of_lt (of_decide_eq_true h))
theorem int_abs_nonneg (a : Int) (h : decide (a < 0) = false) : ((a : Int).natAbs : Int) = a :=
  Int.natAbs_of_nonneg (Int.not_lt.mp (of_decide_eq_false h))
theorem int_measure_induct {P : Int → Prop} (g : Int → Bool)
    (on_true : ∀ n, g n = true → (∀ m, m.toNat < n.toNat → P m) → P n)
    (on_false : ∀ n, g n = false → (∀ m, m.toNat < n.toNat → P m) → P n) (n : Int) : P n := by
  have key : ∀ (k : Nat) (x : Int), x.toNat ≤ k → P x := by
    intro k
    induction k with
    | zero =>
      intro x hx
      have below : ∀ m, m.toNat < x.toNat → P m := fun m hm => absurd hm (by omega)
      cases h : g x
      · exact on_false x h below
      · exact on_true x h below
    | succ k ih =>
      intro x hx
      have below : ∀ m, m.toNat < x.toNat → P m := fun m hm => ih m (by omega)
      cases h : g x
      · exact on_false x h below
      · exact on_true x h below
  exact key n.toNat n (Nat.le_refl _)
theorem list_length_induct {α : Type} {motive : List α → Prop} (nil : motive [])
    (cons : ∀ (h : α) (t : List α),
      (∀ m : List α, m.length < (h :: t).length → motive m) → motive (h :: t))
    (l : List α) : motive l := by
  have key : ∀ (n : Nat) (x : List α), x.length ≤ n → motive x := by
    intro n
    induction n with
    | zero =>
      intro x hx
      cases x with
      | nil => exact nil
      | cons h t => simp at hx
    | succ n ih =>
      intro x hx
      cases x with
      | nil => exact nil
      | cons h t => exact cons h t (fun m hm => ih m (by simp at hm hx; omega))
  exact key l.length l (Nat.le_refl _)
theorem list_measure_induct {α : Type} {motive : List α → Prop}
    (step : ∀ (n : Int) (v : List α), decide ((v.length : Int) ≤ n) = true →
      (∀ w : List α, decide ((w.length : Int) < n) = true → motive w) → motive v)
    (l : List α) : motive l := by
  have key : ∀ (k : Nat) (x : List α), x.length ≤ k → motive x := by
    intro k
    induction k with
    | zero =>
      intro x hx
      exact step (x.length : Int) x (decide_eq_true (Int.le_refl _))
        (fun w hw => absurd (of_decide_eq_true hw) (by omega))
    | succ k ih =>
      intro x hx
      exact step (x.length : Int) x (decide_eq_true (Int.le_refl _))
        (fun w hw => ih w (by have := of_decide_eq_true hw; omega))
  exact key l.length l (Nat.le_refl _)
theorem size_measure_induct {α : Type} [SizeOf α] {motive : α → Prop}
    (step : ∀ (n : Int) (v : α), decide ((sizeOf v : Int) ≤ n) = true →
      (∀ w : α, decide ((sizeOf w : Int) < n) = true → motive w) → motive v)
    (l : α) : motive l := by
  have key : ∀ (k : Nat) (x : α), sizeOf x ≤ k → motive x := by
    intro k
    induction k with
    | zero =>
      intro x hx
      exact step (sizeOf x : Int) x (decide_eq_true (Int.le_refl _))
        (fun w hw => absurd (of_decide_eq_true hw) (by omega))
    | succ k ih =>
      intro x hx
      exact step (sizeOf x : Int) x (decide_eq_true (Int.le_refl _))
        (fun w hw => ih w (by have := of_decide_eq_true hw; omega))
  exact key (sizeOf l) l (Nat.le_refl _)
def lex_less : List Int → List Int → Bool
  | a :: as, b :: bs => decide (a < b) || (a == b && lex_less as bs)
  | _, _ => false
def none_negative : List Int → Bool → Bool
  | [], rest => rest
  | a :: as, rest => decide (0 <= a) && none_negative as rest
theorem none_negative_rest (w : List Int) (b : Bool) (h : none_negative w b = true) : b = true := by
  induction w with
  | nil => exact h
  | cons a as ih => exact ih (Bool.and_eq_true_iff.mp h).2
theorem none_negative_same (w : List Int) (b c : Bool) (h : none_negative w b = true) (hc : c = true) :
    none_negative w c = true := by
  induction w with
  | nil => exact hc
  | cons a as ih =>
    have h := Bool.and_eq_true_iff.mp h
    exact Bool.and_eq_true_iff.mpr ⟨h.1, ih h.2⟩
def measure_below (w m : List Int) : Prop :=
  w.length = m.length ∧ none_negative w (lex_less w m) = true
theorem measure_below_acc (k : Nat) : ∀ m : List Int, m.length = k → Acc measure_below m := by
  induction k with
  | zero =>
    intro m hm
    cases m with
    | nil =>
      refine Acc.intro _ (fun w hw => ?_)
      have := none_negative_rest _ _ hw.2
      cases w <;> simp [lex_less] at this
    | cons a as => simp at hm
  | succ k ih =>
    have heads : ∀ (n : Nat) (b : Int), b.toNat ≤ n → ∀ t : List Int, t.length = k →
        Acc measure_below (b :: t) := by
      intro n
      induction n with
      | zero =>
        intro b hb t ht
        have inner := ih t ht
        induction inner with
        | intro t _ again =>
          refine Acc.intro _ (fun w hw => ?_)
          cases w with
          | nil => have := hw.1; simp at this
          | cons a s =>
            have parts := Bool.and_eq_true_iff.mp hw.2
            have a0 := of_decide_eq_true parts.1
            have len : s.length = t.length := by have := hw.1; simpa using this
            cases Bool.or_eq_true_iff.mp (none_negative_rest _ _ parts.2) with
            | inl lt => exact absurd (of_decide_eq_true lt) (by omega)
            | inr same =>
              have same := Bool.and_eq_true_iff.mp same
              have eq : a = b := beq_iff_eq.mp same.1
              subst eq
              exact again s ⟨len, none_negative_same _ _ _ parts.2 same.2⟩ (len.trans ht)
      | succ n below =>
        intro b hb t ht
        have inner := ih t ht
        induction inner with
        | intro t _ again =>
          refine Acc.intro _ (fun w hw => ?_)
          cases w with
          | nil => have := hw.1; simp at this
          | cons a s =>
            have parts := Bool.and_eq_true_iff.mp hw.2
            have a0 := of_decide_eq_true parts.1
            have len : s.length = t.length := by have := hw.1; simpa using this
            cases Bool.or_eq_true_iff.mp (none_negative_rest _ _ parts.2) with
            | inl lt =>
              have lt := of_decide_eq_true lt
              exact below a (by omega) s (len.trans ht)
            | inr same =>
              have same := Bool.and_eq_true_iff.mp same
              have eq : a = b := beq_iff_eq.mp same.1
              subst eq
              exact again s ⟨len, none_negative_same _ _ _ parts.2 same.2⟩ (len.trans ht)
    intro m hm
    cases m with
    | nil => simp at hm
    | cons b t => exact heads b.toNat b (Nat.le_refl _) t (by simpa using hm)
theorem measure_induct {P : List Int → Prop}
    (step : ∀ m : List Int, (∀ w : List Int, w.length = m.length →
      none_negative w (lex_less w m) = true → P w) → P m) (m : List Int) : P m := by
  induction measure_below_acc m.length m rfl with
  | intro m _ ih => exact step m (fun w len low => ih w ⟨len, low⟩)
theorem pos_of_le_false {n : Int} (h : decide (n <= 0) = false) : 0 < n := by
  have := of_decide_eq_false h
  omega
theorem pos_of_gt_true {n : Int} (h : decide (n > 0) = true) : 0 < n := of_decide_eq_true h
theorem pos_of_le_lit_false {n : Int} (c : Int) (hc : decide (c >= 0) = true)
    (h : decide (n <= c) = false) : 0 < n := by
  have := of_decide_eq_true hc
  have := of_decide_eq_false h
  omega
theorem pos_of_lt_lit_false {n : Int} (c : Int) (hc : decide (c >= 1) = true)
    (h : decide (n < c) = false) : 0 < n := by
  have := of_decide_eq_true hc
  have := of_decide_eq_false h
  omega
theorem pos_of_gt_lit_true {n : Int} (c : Int) (hc : decide (c >= 0) = true)
    (h : decide (n > c) = true) : 0 < n := by
  have := of_decide_eq_true hc
  have := of_decide_eq_true h
  omega
theorem pos_of_ge_lit_true {n : Int} (c : Int) (hc : decide (c >= 1) = true)
    (h : decide (n >= c) = true) : 0 < n := by
  have := of_decide_eq_true hc
  have := of_decide_eq_true h
  omega
theorem sub_one_lt {n : Int} (h : 0 < n) : (n - 1).toNat < n.toNat := by omega
theorem ediv_lt {n : Int} (k : Int) (hk : decide (k >= 2) = true) (h : 0 < n) :
    (n / k).toNat < n.toNat := by
  have k2 : 2 ≤ k := of_decide_eq_true hk
  have h0 : 0 ≤ n / k := Int.ediv_nonneg (by omega) (by omega)
  have h1 : n / k < n := Int.ediv_lt_of_lt_mul (by omega) (by
    have : n * 1 < n * k := Int.mul_lt_mul_of_pos_left (by omega) h
    omega)
  omega
theorem div_mod_recompose (a k : Int) (_h : decide (k > 0) = true) : a / k * k + a % k = a :=
  Int.ediv_mul_add_emod a k
theorem div_range (a k m n : Int) (h1 : (decide (0 <= a) && decide (a < m)) = true)
    (h2 : (decide (k > 0) && (m == n * k)) = true) :
    (decide (0 <= a / k) && decide (a / k < n)) = true := by
  simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at h1 h2 ⊢
  obtain ⟨h0, hm⟩ := h1
  obtain ⟨hk, rfl⟩ := h2
  exact ⟨Int.ediv_nonneg h0 (Int.le_of_lt hk), (Int.ediv_lt_iff_lt_mul hk).mpr hm⟩
theorem list_concat_nil {α : Type} (b : List α) : (([] : List α) ++ b) = b := rfl
theorem list_concat_cons {α : Type} (x : α) (a b : List α) : ((x :: a) ++ b) = (x :: (a ++ b)) := rfl
theorem list_len_cons {α : Type} (x : α) (a : List α) : (((x :: a)).length : Int) = (a.length : Int) + 1 := rfl
theorem list_take_nil {α : Type} (n : Int) : ([] : List α).take (Int.toNat n) = [] := by
  cases Int.toNat n <;> rfl
theorem list_take_cons_le {α : Type} (x : α) (a : List α) (n : Int) (h : decide (n <= 0) = true) :
    (x :: a).take (Int.toNat n) = [] := by
  rw [Int.toNat_of_nonpos (of_decide_eq_true h)]; rfl
theorem list_take_cons_gt {α : Type} (x : α) (a : List α) (n : Int) (h : decide (n > 0) = true) :
    (x :: a).take (Int.toNat n) = (x :: a.take (Int.toNat (n - 1))) := by
  have e : Int.toNat n = Int.toNat (n - 1) + 1 := by have := of_decide_eq_true h; omega
  rw [e]; rfl
theorem list_drop_nil {α : Type} (n : Int) : ([] : List α).drop (Int.toNat n) = [] := by
  cases Int.toNat n <;> rfl
theorem list_drop_cons_le {α : Type} (x : α) (a : List α) (n : Int) (h : decide (n <= 0) = true) :
    (x :: a).drop (Int.toNat n) = (x :: a) := by
  rw [Int.toNat_of_nonpos (of_decide_eq_true h)]; rfl
theorem list_drop_cons_gt {α : Type} (x : α) (a : List α) (n : Int) (h : decide (n > 0) = true) :
    (x :: a).drop (Int.toNat n) = a.drop (Int.toNat (n - 1)) := by
  have e : Int.toNat n = Int.toNat (n - 1) + 1 := by have := of_decide_eq_true h; omega
  rw [e]; rfl
theorem list_reverse_cons {α : Type} (x : α) (a : List α) : (x :: a).reverse = (a.reverse ++ [x]) :=
  List.reverse_cons
theorem list_contains_nil {α : Type} [BEq α] (y : α) : ([] : List α).contains y = false := rfl
theorem list_contains_cons_found {α : Type} [BEq α] (x : α) (a : List α) (y : α)
    (h : (y == x) = true) : (x :: a).contains y = true := by
  rw [List.contains_cons, h]; rfl
theorem list_contains_cons_other {α : Type} [BEq α] (x : α) (a : List α) (y : α)
    (h : (y == x) = false) : (x :: a).contains y = a.contains y := by
  rw [List.contains_cons, h]; rfl
theorem vector_to_list_of_list {α : Type} (l : List α) : l.toArray.toList = l := List.toList_toArray
theorem vector_of_list_to_list {α : Type} (v : Array α) : v.toList.toArray = v := Array.toArray_toList
theorem vector_len_as_list {α : Type} (v : Array α) : (v.size : Int) = (v.toList.length : Int) := by simp
theorem vector_get_nil {α : Type} (i : Int) :
    (if i < 0 then Option.none else ([] : List α).toArray[i.toNat]?) = none := by
  split <;> simp
theorem vector_get_cons_zero {α : Type} (x : α) (l : List α) :
    (if (0 : Int) < 0 then Option.none else (x :: l).toArray[(0 : Int).toNat]?) = some x := by simp
theorem vector_get_cons_next {α : Type} (x : α) (l : List α) (i : Int)
    (h : (i != 0) = true) :
    (if i < 0 then Option.none else (x :: l).toArray[i.toNat]?) =
      (if i - 1 < 0 then Option.none else l.toArray[(i - 1).toNat]?) := by
  have hi : i ≠ 0 := by simpa using h
  by_cases hn : i < 0
  · simp [hn, show i - 1 < 0 by omega]
  · have hs : i.toNat = (i - 1).toNat + 1 := by omega
    simp only [if_neg hn, if_neg (show ¬ i - 1 < 0 by omega), List.getElem?_toArray]
    rw [hs]
    rfl
theorem vector_get_negative {α : Type} (v : Array α) (i : Int) (h : decide (i < 0) = true) :
    (if i < 0 then Option.none else v[Int.toNat i]?) = Option.none := by
  simp [of_decide_eq_true h]
theorem vector_get_past_end {α : Type} (v : Array α) (i : Int) (h : decide (i >= (v.size : Int)) = true) :
    (if i < 0 then Option.none else v[Int.toNat i]?) = Option.none := by
  have := of_decide_eq_true h
  split
  · rfl
  · apply Array.getElem?_eq_none; omega
theorem vector_set_out_of_range {α : Type} (v : Array α) (i : Int) (x : α)
    (h : (decide (i < 0) || decide (i >= (v.size : Int))) = true) :
    (if i < 0 then Option.none else if i < v.size then Option.some (v.set! (Int.toNat i) x) else Option.none) = Option.none := by
  simp only [Bool.or_eq_true, decide_eq_true_eq] at h
  split
  · rfl
  · split
    · omega
    · rfl
theorem vector_get_set_same {α : Type} (v : Array α) (i : Int) (x : α)
    (h : (decide (0 <= i) && decide (i < (v.size : Int))) = true) :
    (if i < 0 then Option.none else ((if i < 0 then Option.none else if i < v.size then Option.some (v.set! (Int.toNat i) x) else Option.none).getD v)[Int.toNat i]?) = Option.some x := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  have h0 : ¬ i < 0 := by omega
  have h1 : (i < v.size) := h.2
  have h2 : i.toNat < v.size := by omega
  simp [h0, h1, Array.set!, h2]
theorem vector_get_set_other {α : Type} (v : Array α) (i : Int) (x : α) (j : Int)
    (h : (decide (0 <= i) && decide (i < (v.size : Int))) = true) (hj : (i != j) = true) :
    (if j < 0 then Option.none else ((if i < 0 then Option.none else if i < v.size then Option.some (v.set! (Int.toNat i) x) else Option.none).getD v)[Int.toNat j]?) = (if j < 0 then Option.none else v[Int.toNat j]?) := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  have hne : i ≠ j := by simpa using hj
  have h0 : ¬ i < 0 := by omega
  have h1 : (i < v.size) := h.2
  have hne' : ¬ j < 0 → i.toNat ≠ j.toNat := by intro hj0; omega
  by_cases hj0 : j < 0
  · simp [hj0]
  · simp [h0, h1, hj0, Array.set!, hne' hj0]
theorem vector_len_set {α : Type} (v : Array α) (i : Int) (x : α) :
    ((((if i < 0 then Option.none else if i < v.size then Option.some (v.set! (Int.toNat i) x) else Option.none).getD v).size : Int)) = (v.size : Int) := by
  split
  · rfl
  · split <;> simp
theorem vector_to_list_set {α : Type} (v : Array α) (i : Int) (x : α)
    (h : (decide (0 <= i) && decide (i < (v.size : Int))) = true) :
    ((if i < 0 then Option.none else if i < v.size then Option.some (v.set! (Int.toNat i) x) else Option.none).getD v).toList =
      v.toList.take (Int.toNat i) ++ x :: v.toList.drop (Int.toNat (i + 1)) := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  have h0 : ¬ i < 0 := by omega
  have hi : i.toNat < v.size := by omega
  have hone : (i + 1).toNat = i.toNat + 1 := by omega
  simp [h0, h.2, Array.set!, List.set_eq_take_append_cons_drop, hi, hone]
theorem vector_to_list_at {α : Type} (v : Array α) (i : Int) (d : α)
    (h : (decide (0 <= i) && decide (i < (v.size : Int))) = true) :
    v.toList = v.toList.take (Int.toNat i) ++
      (if i < 0 then Option.none else v[Int.toNat i]?).getD d ::
        v.toList.drop (Int.toNat (i + 1)) := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  have h0 : ¬ i < 0 := by omega
  have hiA : i.toNat < v.size := by omega
  have hi : i.toNat < v.toList.length := by simpa using hiA
  have hone : (i + 1).toNat = i.toNat + 1 := by omega
  simp only [h0, ↓reduceIte, Array.getElem?_eq_getElem hiA, Option.getD_some, hone]
  have hget : v[i.toNat] = v.toList[i.toNat] := by simp
  rw [hget]
  calc
    v.toList = v.toList.take i.toNat ++ v.toList.drop i.toNat :=
      (List.take_append_drop i.toNat v.toList).symm
    _ = v.toList.take i.toNat ++ v.toList[i.toNat] :: v.toList.drop (i.toNat + 1) := by
      rw [List.drop_eq_getElem_cons hi]
theorem vector_len_new {α : Type} (n : Int) (x : α) (h : decide (0 <= n) = true) :
    ((Array.replicate (Int.toNat n) x).size : Int) = n := by
  have := of_decide_eq_true h
  simp; omega
theorem vector_get_new {α : Type} (n : Int) (x : α) (i : Int)
    (h : (decide (0 <= i) && decide (i < n)) = true) :
    (if i < 0 then Option.none else (Array.replicate (Int.toNat n) x)[Int.toNat i]?) = Option.some x := by
  simp only [Bool.and_eq_true, decide_eq_true_eq] at h
  have h0 : ¬ i < 0 := by omega
  have h1 : i.toNat < n.toNat := by omega
  simp [h0, h1]
end AverSteps"#;

/// The wall rules about the bit-level view of `Int`, stated over the
/// `AverBits` model; a separate section, since only a program that uses
/// `Bits` has that model in its prelude.
pub(crate) const LEAN_PRELUDE_AVER_STEPS_TEXT: &str = r#"namespace AverSteps
def hasRun : List String → List String → Bool
  | [], y => y == []
  | x :: a, y => ((x :: a).take y.length == y) || hasRun a y
theorem text_has_run_nil (y : List String) : hasRun [] y = (y == []) := rfl
theorem text_has_run_cons (x : String) (a y : List String) :
    hasRun (x :: a) y = (((x :: a).take (Int.toNat (y.length : Int)) == y) || hasRun a y) := by
  simp [hasRun]
theorem text_chars_concat (a b : String) :
    (a ++ b).charsAv = a.charsAv ++ b.charsAv := by
  simp [String.charsAv, String.toList_append]
theorem hasRun_iff (s y : List String) : hasRun s y = true ↔ y <:+: s := by
  induction s with
  | nil => simp [hasRun]
  | cons x a ih =>
    rw [hasRun, Bool.or_eq_true, ih, List.infix_cons_iff, List.prefix_iff_eq_take, beq_iff_eq]
    exact or_congr ⟨Eq.symm, Eq.symm⟩ Iff.rfl
theorem char_text_inj {a b : Char} (h : Char.toString a = Char.toString b) : a = b := by
  have := congrArg String.toList h
  simpa using this
theorem chars_infix {a b : List Char} :
    a.map Char.toString <:+: b.map Char.toString ↔ a <:+: b := by
  constructor
  · rintro ⟨p, q, h⟩
    have h' := h.symm
    rw [List.map_eq_append_iff] at h'
    obtain ⟨l1, l2, rfl, h1, _⟩ := h'
    rw [List.map_eq_append_iff] at h1
    obtain ⟨m1, m2, rfl, _, h2⟩ := h1
    have e : m2 = a := (List.map_inj_right (fun _ _ h => char_text_inj h)).1 h2
    subst e
    exact ⟨m1, l2, rfl⟩
  · exact fun h => h.map _
theorem text_contains_chars (a b : String) :
    a.containsSubstr b = hasRun a.charsAv b.charsAv := by
  rw [Bool.eq_iff_iff, hasRun_iff, String.charsAv, String.charsAv, chars_infix]
  exact String.contains_string_iff
end AverSteps"#;

pub(crate) const LEAN_PRELUDE_AVER_STEPS_BITS: &str = r#"namespace AverSteps
theorem bits_testBit_low (k i : Nat) : (2 ^ k - 1).testBit i = decide (i < k) := by
  induction k generalizing i with
  | zero => simp
  | succ k ih =>
    have e : 2 ^ (k + 1) - 1 = 2 * (2 ^ k - 1) + 1 := by
      have := Nat.one_le_two_pow (n := k)
      rw [Nat.pow_succ]; omega
    rw [e]
    cases i with
    | zero =>
      rw [Nat.testBit_zero]
      have : (2 * (2 ^ k - 1) + 1) % 2 = 1 := by omega
      simp [this]
    | succ i =>
      rw [Nat.testBit_succ]
      have : (2 * (2 ^ k - 1) + 1) / 2 = 2 ^ k - 1 := by omega
      rw [this, ih]
      simp
theorem bits_land_low (x k : Nat) : x &&& (2 ^ k - 1) = x % 2 ^ k := by
  apply Nat.eq_of_testBit_eq
  intro i
  rw [Nat.testBit_and, bits_testBit_low, Nat.testBit_mod_two_pow]
  cases Nat.testBit x i <;> cases decide (i < k) <;> rfl
theorem bits_neg_divmod (K q r : Nat) (hr : r < K) :
    (-((K * q + r : Nat) : Int) - 1) / (K : Int) = -(q : Int) - 1 ∧
    (-((K * q + r : Nat) : Int) - 1) % (K : Int) = ((K - 1 - r : Nat) : Int) := by
  rw [Int.ediv_emod_unique (by omega)]
  push_cast
  rw [Int.mul_sub, Int.mul_neg, Int.mul_one]
  generalize (K : Int) * (q : Int) = p
  refine ⟨?_, ?_, ?_⟩ <;> omega
theorem bits_not (a : Int) : AverBits.not a = 0 - a - 1 := by
  simp only [AverBits.not]; omega
theorem bits_shl (a n k : Int) (h : (decide (0 <= n) && (k == AverBits.shiftLeft 1 n)) = true) :
    AverBits.shiftLeft a n = a * k := by
  simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, AverBits.shiftLeft_eq, Int.one_mul] at h ⊢
  rw [h.2]
theorem bits_and_low (a m k n : Int)
    (h : ((decide (0 <= n) && (m + 1 == k)) && (k == AverBits.shiftLeft 1 n)) = true) :
    AverBits.and a m = a % k := by
  simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, AverBits.shiftLeft_eq, Int.one_mul] at h
  obtain ⟨⟨_, hmk⟩, hk⟩ := h
  subst hk
  have hP : ((2 ^ n.toNat : Nat) : Int) = (2 : Int) ^ n.toNat := by simp
  have h1 : 1 ≤ 2 ^ n.toNat := Nat.one_le_two_pow
  have hM : m = ((2 ^ n.toNat - 1 : Nat) : Int) := by omega
  rcases Int.lt_or_le a 0 with hn | hp
  · rw [AverBits.and_of_neg a m _ hM hn, bits_land_low, ← hP]
    generalize 2 ^ n.toNat = K at *
    obtain ⟨b, rfl⟩ : ∃ b : Nat, a = -((b : Int)) - 1 := ⟨(-a - 1).toNat, by omega⟩
    have hbn : (-(-(b : Int) - 1) - 1).toNat = b := by omega
    rw [hbn]
    have hr := Nat.mod_lt b (show 0 < K by omega)
    have hdm := Nat.div_add_mod b K
    generalize b / K = q at *
    generalize b % K = r at *
    subst hdm
    rw [(bits_neg_divmod K q r hr).2]
  · rw [AverBits.and_of_nonneg a m _ hM hp, bits_land_low, ← hP, Int.natCast_emod,
      Int.toNat_of_nonneg hp]
theorem bits_and_bit (a k n : Int)
    (h : (decide (0 <= n) && (k == AverBits.shiftLeft 1 n)) = true) :
    AverBits.and a k = k * (a / k % 2) := by
  simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, AverBits.shiftLeft_eq, Int.one_mul] at h
  obtain ⟨_, hk⟩ := h
  subst hk
  have hP : ((2 ^ n.toNat : Nat) : Int) = (2 : Int) ^ n.toNat := by simp
  have h1 : 1 ≤ 2 ^ n.toNat := Nat.one_le_two_pow
  rcases Int.lt_or_le a 0 with hn | hp
  · rw [AverBits.and_of_neg a _ (2 ^ n.toNat) hP.symm hn, AverBits.nat_land_bit _ _ n.toNat rfl, ← hP]
    generalize 2 ^ n.toNat = K at *
    obtain ⟨b, rfl⟩ : ∃ b : Nat, a = -((b : Int)) - 1 := ⟨(-a - 1).toNat, by omega⟩
    have hbn : (-(-(b : Int) - 1) - 1).toNat = b := by omega
    rw [hbn]
    have hr := Nat.mod_lt b (show 0 < K by omega)
    have hdm := Nat.div_add_mod b K
    generalize b / K = q at *
    generalize b % K = r at *
    subst hdm
    rw [(bits_neg_divmod K q r hr).1]
    rcases Nat.mod_two_eq_zero_or_one q with h0 | h0
    · have : (-(q : Int) - 1) % 2 = 1 := by omega
      rw [this, h0]; simp
    · have : (-(q : Int) - 1) % 2 = 0 := by omega
      rw [this, h0]; simp
  · rw [AverBits.and_of_nonneg a _ (2 ^ n.toNat) hP.symm hp, AverBits.nat_land_bit _ _ n.toNat rfl,
      ← hP]
    push_cast
    rw [Int.toNat_of_nonneg hp]
end AverSteps"#;

/// The only rule-specific Lean table.
fn lemma(rule: WallRule) -> &'static str {
    match rule {
        WallRule::AndTrueL => "AverSteps.and_true_l",
        WallRule::AndFalseL => "AverSteps.and_false_l",
        WallRule::AndTrueR => "AverSteps.and_true_r",
        WallRule::AndFalseR => "AverSteps.and_false_r",
        WallRule::OrTrueL => "AverSteps.or_true_l",
        WallRule::OrFalseL => "AverSteps.or_false_l",
        WallRule::OrTrueR => "AverSteps.or_true_r",
        WallRule::OrFalseR => "AverSteps.or_false_r",
        WallRule::AndElimL => "AverSteps.and_elim_l",
        WallRule::AndElimR => "AverSteps.and_elim_r",
        WallRule::NeDef => "AverSteps.ne_def",
        WallRule::EqOfLeGe => "AverSteps.eq_of_le_ge",
        WallRule::MulNonneg => "AverSteps.mul_nonneg",
        WallRule::EqFalseOfLt => "AverSteps.eq_false_of_lt",
        WallRule::EqFalseOfGt => "AverSteps.eq_false_of_gt",
        WallRule::EqOfBeq => "AverSteps.eq_of_beq",
        WallRule::BeqRefl => "AverSteps.beq_refl",
        WallRule::BeqSymm => "AverSteps.beq_symm",
        WallRule::DivOk => "AverSteps.int_div_ok",
        WallRule::ModOk => "AverSteps.int_mod_ok",
        WallRule::DivModRecompose => "AverSteps.div_mod_recompose",
        WallRule::DivRange => "AverSteps.div_range",
        WallRule::ModRange => "AverSteps.mod_range",
        WallRule::MinLe => "AverSteps.int_min_le",
        WallRule::MinGt => "AverSteps.int_min_gt",
        WallRule::MaxLe => "AverSteps.int_max_le",
        WallRule::MaxGt => "AverSteps.int_max_gt",
        WallRule::AbsNeg => "AverSteps.int_abs_neg",
        WallRule::AbsNonneg => "AverSteps.int_abs_nonneg",
        WallRule::BitsNot => "AverSteps.bits_not",
        WallRule::BitsShl => "AverSteps.bits_shl",
        WallRule::BitsAndLow => "AverSteps.bits_and_low",
        WallRule::BitsAndBit => "AverSteps.bits_and_bit",
        WallRule::ConcatNil => "AverSteps.list_concat_nil",
        WallRule::ConcatCons => "AverSteps.list_concat_cons",
        WallRule::LenCons => "AverSteps.list_len_cons",
        WallRule::TakeNil => "AverSteps.list_take_nil",
        WallRule::TakeConsLe => "AverSteps.list_take_cons_le",
        WallRule::TakeConsGt => "AverSteps.list_take_cons_gt",
        WallRule::DropNil => "AverSteps.list_drop_nil",
        WallRule::DropConsLe => "AverSteps.list_drop_cons_le",
        WallRule::DropConsGt => "AverSteps.list_drop_cons_gt",
        WallRule::ReverseCons => "AverSteps.list_reverse_cons",
        WallRule::ContainsNil => "AverSteps.list_contains_nil",
        WallRule::ContainsConsFound => "AverSteps.list_contains_cons_found",
        WallRule::ContainsConsOther => "AverSteps.list_contains_cons_other",
        WallRule::TextCharsConcat => "AverSteps.text_chars_concat",
        WallRule::TextContainsChars => "AverSteps.text_contains_chars",
        WallRule::HasRunNil => "AverSteps.text_has_run_nil",
        WallRule::HasRunCons => "AverSteps.text_has_run_cons",
        // The Map rules sit with the map model they read.
        WallRule::MapGetEmpty => "AverMap.step_get_empty",
        WallRule::MapGetSetSame => "AverMap.step_get_set_same",
        WallRule::MapGetSetOther => "AverMap.step_get_set_other",
        WallRule::MapHasEmpty => "AverMap.step_has_empty",
        WallRule::MapHasSetSame => "AverMap.step_has_set_same",
        WallRule::MapHasSetOther => "AverMap.step_has_set_other",
        WallRule::MapLenEmpty => "AverMap.step_len_empty",
        WallRule::MapLenSetPresent => "AverMap.step_len_set_present",
        WallRule::MapLenSetAbsent => "AverMap.step_len_set_absent",
        WallRule::MapSetSetSame => "AverMap.step_set_set_same",
        WallRule::MapSetSetOther => "AverMap.step_set_set_other",
        WallRule::MapGetRemoveSame => "AverMap.step_get_remove_same",
        WallRule::MapGetRemoveOther => "AverMap.step_get_remove_other",
        WallRule::VecToListOfList => "AverSteps.vector_to_list_of_list",
        WallRule::VecOfListToList => "AverSteps.vector_of_list_to_list",
        WallRule::VecLenToList => "AverSteps.vector_len_as_list",
        WallRule::VecGetNegative => "AverSteps.vector_get_negative",
        WallRule::VecGetPastEnd => "AverSteps.vector_get_past_end",
        WallRule::VecGetNil => "AverSteps.vector_get_nil",
        WallRule::VecGetConsZero => "AverSteps.vector_get_cons_zero",
        WallRule::VecGetConsNext => "AverSteps.vector_get_cons_next",
        WallRule::VecSetOutOfRange => "AverSteps.vector_set_out_of_range",
        WallRule::VecGetSetSame => "AverSteps.vector_get_set_same",
        WallRule::VecGetSetOther => "AverSteps.vector_get_set_other",
        WallRule::VecLenSet => "AverSteps.vector_len_set",
        WallRule::VecToListAt => "AverSteps.vector_to_list_at",
        WallRule::VecToListSet => "AverSteps.vector_to_list_set",
        WallRule::VecLenNew => "AverSteps.vector_len_new",
        WallRule::VecGetNew => "AverSteps.vector_get_new",
        // `Option.getD` and `Except.withDefault` on a constructor reduce
        // by definition: the step is `rfl` (see `Self::proof`).
        WallRule::OptionDefaultSome
        | WallRule::OptionDefaultNone
        | WallRule::ResultDefaultOk
        | WallRule::ResultDefaultErr => "rfl",
    }
}

/// A printed term on one line. A step prints its terms in the middle of a
/// line of its own, and Lean reads the arms of a `match` and the fields of
/// a record by their column: an arm or a field after a line break would
/// stand left of the first one, or of an enclosing `match`, and not be
/// read. A line break inside a text literal is printed escaped, so every
/// one here is layout.
fn one_line(printed: &str) -> String {
    let lines: Vec<&str> = printed.split('\n').map(str::trim_start).collect();
    lines.join(" ")
}

/// A rendered step proof: the local unfold lemmas (`have …`) and the term
/// that proves the obligation once the givens and the `when` hypothesis are
/// introduced.
pub(crate) struct Rendered {
    pub support: Vec<String>,
    pub term: String,
}

impl Rendered {
    /// The tactic text of the step branch: every local lemma, then the term.
    pub(crate) fn tactic(&self) -> String {
        let mut s = String::new();
        for h in &self.support {
            s.push_str(h);
            s.push_str("; ");
        }
        s.push_str("exact ");
        s.push_str(&self.term);
        s
    }
}

struct Renderer<'a> {
    script: &'a Script,
    local_finite: Vec<(String, crate::ir::proof_steps::Finite)>,
    ctx: &'a CodegenContext,
    /// Lean theorem names of cited laws, by law key.
    laws: BTreeMap<String, String>,
    raw_laws: std::collections::HashSet<String>,
    /// Emitted unfold lemmas, by (function, arm).
    /// Emitted unfold lemmas, by (function, arm, chosen value of a
    /// catch-all arm).
    unfolds: BTreeMap<(FnId, u32, String), String>,
    support: Vec<String>,
    /// Rendering a builtin fact over `List α`: an empty list is `[] : List α`.
    generic: bool,
    /// Hypotheses the theorem introduces whose term is a bare comparison:
    /// Lean states them `(a < b) = true`, an equation of Props.
    prop_hyps: Vec<String>,
    /// The next step rendered states its equation: the whole proof, and
    /// the step inside a congruence whose hole has no type.
    state_next: bool,
    /// The laws of the length inductions around the step being rendered
    /// ([`Proof::InductLength`]), innermost last.
    local_laws: Vec<crate::ir::proof_steps::LawRef>,
}

/// `t` with every empty list that has no type typed `List α`.
fn over_alpha(t: &Term) -> Term {
    if let ResolvedExpr::List(xs) = &t.node
        && xs.is_empty()
        && t.ty().is_none()
    {
        let out = t.clone();
        out.set_ty(crate::ast::Type::List(Box::new(crate::ast::Type::named(
            "α",
        ))));
        return out;
    }
    term::map_children(t, &mut |c| Ok(over_alpha(c))).expect("total")
}

fn is_prop_comparison(t: &Term) -> bool {
    matches!(
        t.node,
        ResolvedExpr::BinOp(BinOp::Lt | BinOp::Gt | BinOp::Lte | BinOp::Gte, ..)
    )
}

fn is_bool_term(t: &Term) -> bool {
    matches!(t.ty(), Some(crate::ast::Type::Bool))
        || is_prop_comparison(t)
        || term::bool_value(t).is_some()
        || matches!(&t.node, ResolvedExpr::BinOp(BinOp::Eq | BinOp::Neq, ..))
        || matches!(&t.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), _)
            if matches!(b.as_str(), "Bool.and" | "Bool.or" | "Bool.not"))
}

impl Renderer<'_> {
    /// `t` with each read of a module-level binding spelled as Lean names
    /// the binding. A dependency's reads as `Lib.base`; Lean spells each
    /// segment of that path on its own (`Lib.local'`). The entry module's
    /// reads as `.base`, which is `base` in the namespace the proof is
    /// written in. Where a given or a pattern of the term is spelled `base`
    /// too, that name is the local one to Lean, the proof does not build,
    /// and the law falls back to its tactics.
    fn binding_reads(&self, t: &Term) -> Term {
        let qualified: Vec<(String, Term)> = self
            .script
            .consts
            .iter()
            .map(|c| {
                let read = match c.name.strip_prefix('.') {
                    Some(own) => term::var(own),
                    None => term::var(&super::syntax::aver_path_to_lean(&c.name)),
                };
                if let Some(ty) = c.value.ty() {
                    read.set_ty(ty.clone());
                }
                (c.name.clone(), read)
            })
            .collect();
        if qualified.is_empty() {
            return t.clone();
        }
        term::subst(t, &qualified).unwrap_or_else(|_| t.clone())
    }

    fn expr(&self, t: &Term) -> String {
        let generic;
        let t = if self.generic {
            generic = over_alpha(t);
            &generic
        } else {
            t
        };
        let t = &self.binding_reads(t);
        let s = one_line(&emit_expr(t, self.ctx));
        if is_bool_term(t) {
            format!("({s} : Bool)")
        } else {
            format!("({s})")
        }
    }

    fn eqn(&self, e: &Eqn) -> String {
        format!("{} = {}", self.expr(&e.lhs), self.expr(&e.rhs))
    }

    /// Induction along a function whose arms split further around a
    /// recursive call, where Lean's `f.induct` has more cases than the
    /// arms, or under hypotheses it carries: the recursor of the matched
    /// given's type, one case per constructor (the arm that matches it),
    /// with the motive the claim for every value of the varied givens and
    /// under the carried hypotheses. Each hypothesis of a case is the
    /// induction hypothesis of the part its call recurses on, applied to
    /// the call's arguments at the varied places and to the proofs of the
    /// carried hypotheses there.
    #[allow(clippy::too_many_arguments)]
    fn induct_by_cases_of_type(
        &mut self,
        def: &crate::ir::proof_steps::Def,
        rec: &crate::ir::proof_steps::induct::Recursion,
        args: &[Term],
        v: &str,
        general: &[(usize, String)],
        arms: &[crate::ir::hir::ResolvedMatchArm],
        carried: &[String],
        cases: &[crate::ir::proof_steps::InductCase],
        eq: &Eqn,
        hyps: &Hyps,
    ) -> Result<String, String> {
        use crate::ir::proof_steps::induct;
        let lean = super::syntax::aver_name_to_lean;
        let j = rec.at;
        let varying: Vec<String> = std::iter::once(v.to_string())
            .chain(general.iter().map(|(_, g)| g.clone()))
            .collect();
        let mentions = |e: &Eqn| {
            let mut fv = Vec::new();
            term::free_vars(&e.lhs, &mut fv);
            term::free_vars(&e.rhs, &mut fv);
            fv.iter().any(|n| varying.contains(n))
        };
        let mut stated: Vec<(String, Eqn)> = Vec::new();
        for name in carried {
            let (_, e) = hyps
                .iter()
                .rev()
                .find(|(h, _)| h == name)
                .ok_or_else(|| format!("induct: {name} is not in scope"))?;
            stated.push((name.clone(), e.clone()));
        }
        let kept: Hyps = hyps.iter().filter(|(_, e)| !mentions(e)).cloned().collect();
        let gs: Vec<String> = general.iter().map(|(_, g)| lean(g)).collect();
        let hs: Vec<String> = carried.iter().map(|n| self.hyp_name(n)).collect();
        let mut motive = String::new();
        if !gs.is_empty() {
            motive.push_str(&format!("∀ {}, ", gs.join(" ")));
        }
        for (_, e) in &stated {
            motive.push_str(&format!("{} → ", self.eqn(e)));
        }
        motive.push_str(&self.eqn(eq));
        let (recursor, order) = self.recursor(&args[j])?;
        // The carried hypotheses as they stand outside, before the cases
        // rebind them as the equations of Bools the steps read: a carried
        // comparison is a Prop outside and a Bool equation in the motive.
        let outer: Vec<String> = carried
            .iter()
            .map(|n| self.proof(&Proof::Hyp(n.clone()), hyps))
            .collect::<Result<_, _>>()?;
        let saved = self.prop_hyps.clone();
        self.prop_hyps.retain(|h| !carried.contains(h));
        for c in cases {
            self.prop_hyps.retain(|h| {
                !c.binders.contains(h)
                    && !c.ihs.contains(h)
                    && !c.more.iter().any(|(_, m)| &m.name == h)
            });
        }
        let minors = (|| -> Result<Vec<String>, String> {
            let mut minors: Vec<Option<String>> = vec![None; order.len()];
            for (arm, case) in arms.iter().zip(cases) {
                let (ctor, recursive) = self.constructor_fields(&arm.pattern)?;
                let at = order
                    .iter()
                    .position(|c| *c == ctor)
                    .ok_or("induct: an arm matches no constructor of the type")?;
                if recursive.len() != case.binders.len() {
                    return Err("induct: the pattern does not bind every field".into());
                }
                let field_ih = |k: usize| format!("steps_rec_{}", lean(&case.binders[k]));
                let mut names: Vec<String> = case.binders.iter().map(|b| lean(b)).collect();
                names.extend((0..recursive.len()).filter(|k| recursive[*k]).map(field_ih));
                names.extend(gs.iter().cloned());
                names.extend(hs.iter().cloned());
                let stated_case = induct::case(
                    def,
                    &self.script.defs,
                    rec,
                    args,
                    v,
                    general,
                    !carried.is_empty(),
                    arm,
                    &case.binders,
                    &case.ihs,
                    &eq.lhs,
                    &eq.rhs,
                )?;
                let here = [(v.to_string(), stated_case.value.clone())];
                let mut scope = kept.clone();
                for (name, e) in &stated {
                    scope.push((
                        name.clone(),
                        Eqn::new(term::subst(&e.lhs, &here)?, term::subst(&e.rhs, &here)?),
                    ));
                }
                let sources = induct::ih_sources(
                    def,
                    &self.script.defs,
                    args,
                    j,
                    general,
                    arm,
                    &case.binders,
                )?;
                let mut haves = String::new();
                let mut taken = Vec::new();
                let mut held_laws: Vec<String> = Vec::new();
                for (k, ((ih, e), (part, at))) in stated_case.ihs.iter().zip(&sources).enumerate() {
                    if ih == "_" {
                        continue;
                    }
                    if !recursive[*part] {
                        return Err("induct: a call recurses on a field of another type".into());
                    }
                    // A hypothesis over the varied givens: the field's own
                    // induction hypothesis, stated as the law the steps
                    // cite, its premise the conjunction they prove.
                    if stated_case.over[k] {
                        let tau = &stated_case.at[k];
                        let mut facts = Vec::new();
                        for (name, c) in &stated {
                            if term::bool_value(&c.rhs) != Some(true) {
                                return Err(format!("induct: {name} is not a fact"));
                            }
                            facts.push(term::subst(&c.lhs, tau)?);
                        }
                        let types = &self.script.obligation.types;
                        let law = induct::ih_law(ih, general, types, &facts, &e.lhs, &e.rhs);
                        // An inner match can defer a carried premise even
                        // when no given varies. Then the IH is an implication,
                        // without a universal binder in front of it.
                        let mut ih_type = if general.is_empty() {
                            String::new()
                        } else {
                            String::from("∀")
                        };
                        for (_, g) in general {
                            ih_type.push(' ');
                            ih_type.push_str(&match types.iter().find(|(n, _)| n == g) {
                                Some((_, ty)) => format!(
                                    "({} : {})",
                                    lean(g),
                                    super::types::term_type_to_lean(ty)
                                ),
                                None => lean(g),
                            });
                        }
                        if !general.is_empty() {
                            ih_type.push_str(", ");
                        }
                        if let Some(premise) = &law.premise {
                            ih_type.push_str(&format!(
                                "{} → ",
                                self.eqn(&Eqn::new(premise.clone(), term::boolean(true)))
                            ));
                        }
                        ih_type.push_str(&self.eqn(e));
                        let mut params = gs.clone();
                        let mut applied = vec![field_ih(*part)];
                        applied.extend(gs.iter().cloned());
                        if law.premise.is_some() {
                            params.push("steps_p".to_string());
                            let mut rest = "steps_p".to_string();
                            for i in 0..facts.len() {
                                if i + 1 == facts.len() {
                                    applied.push(rest.clone());
                                } else {
                                    applied.push(format!("(AverSteps.and_elim_l _ _ {rest})"));
                                    rest = format!("(AverSteps.and_elim_r _ _ {rest})");
                                }
                            }
                        }
                        haves.push_str(&format!(
                            "have {} : {ih_type} := (fun {} => {}); ",
                            lean(ih),
                            params.join(" "),
                            applied.join(" ")
                        ));
                        self.local_laws.push(law);
                        self.laws.insert(ih.clone(), lean(ih));
                        held_laws.push(ih.clone());
                        continue;
                    }
                    let mut app = field_ih(*part);
                    for a in at {
                        app.push_str(&format!(" ({})", self.expr(a)));
                    }
                    for p in case.carry.get(k).into_iter().flatten() {
                        app.push_str(&format!(" {}", self.proof(p, &scope)?));
                    }
                    haves.push_str(&format!("have {ih} : {} := ({app}); ", self.eqn(e)));
                    taken.push((ih.clone(), e.clone()));
                }
                // The further hypotheses: the same field's hypothesis at other
                // values of the varied givens.
                for (k, ih) in &case.more {
                    let (part, _) = sources.get(*k).ok_or("induct: no such recursive call")?;
                    if !recursive[*part] {
                        return Err("induct: a call recurses on a field of another type".into());
                    }
                    let mut at = vec![(v.to_string(), term::var(&case.binders[*part]))];
                    at.extend(
                        general
                            .iter()
                            .map(|(_, g)| g.clone())
                            .zip(ih.at.iter().cloned()),
                    );
                    let e = Eqn::new(term::subst(&eq.lhs, &at)?, term::subst(&eq.rhs, &at)?);
                    let mut app = field_ih(*part);
                    for a in &ih.at {
                        app.push_str(&format!(" ({})", self.expr(a)));
                    }
                    for p in &ih.carry {
                        app.push_str(&format!(" {}", self.proof(p, &scope)?));
                    }
                    haves.push_str(&format!(
                        "have {} : {} := ({app}); ",
                        self.hyp_name(&ih.name),
                        self.eqn(&e)
                    ));
                    taken.push((ih.name.clone(), e));
                }
                let mut inner = scope.clone();
                inner.extend(taken);
                let body = self.proof(&case.proof, &inner);
                for ih in &held_laws {
                    self.laws.remove(ih);
                    self.local_laws.pop();
                }
                let body = body?;
                minors[at] = Some(if names.is_empty() {
                    format!("({haves}{body})")
                } else {
                    format!("(fun {} => {haves}{body})", names.join(" "))
                });
            }
            minors
                .into_iter()
                .map(|m| m.ok_or_else(|| "induct: a constructor has no arm".to_string()))
                .collect::<Result<_, _>>()
        })();
        self.prop_hyps = saved;
        let minors = minors?;
        let mut s = format!(
            "({recursor} (motive := fun {} => {motive}) {} {}",
            lean(v),
            minors.join(" "),
            lean(v)
        );
        for g in &gs {
            s.push_str(&format!(" {g}"));
        }
        for proof in &outer {
            s.push_str(&format!(" {proof}"));
        }
        s.push(')');
        Ok(s)
    }

    /// The recursor of the type of the given `v`, and its constructors in
    /// the order the recursor takes their cases.
    fn recursor(&self, v: &Term) -> Result<(String, Vec<String>), String> {
        use crate::ast::Type;
        use crate::codegen::proof_recognize::peano_type_named;
        match v.ty() {
            Some(Type::List(_)) => Ok(("List.rec".into(), vec!["nil".into(), "cons".into()])),
            Some(Type::Option(_)) => Ok(("Option.rec".into(), vec!["none".into(), "some".into()])),
            Some(Type::Result(..)) => Ok(("Except.rec".into(), vec!["error".into(), "ok".into()])),
            Some(ty @ Type::Named { .. }) => {
                use crate::codegen::common::{backend_named_type_key, backend_type_def_key};
                let key = backend_named_type_key(self.ctx, ty)
                    .ok_or("induct: the matched type has no name")?;
                // The Peano registry is keyed by the bare name, as the Lean
                // surface is flat.
                let bare = key.rsplit('.').next().unwrap_or(&key);
                if peano_type_named(self.ctx, bare).is_some() {
                    return Ok(("Nat.rec".into(), vec!["zero".into(), "succ".into()]));
                }
                let variants = self
                    .ctx
                    .type_defs
                    .iter()
                    .chain(self.ctx.modules.iter().flat_map(|m| m.type_defs.iter()))
                    .find_map(|t| match t {
                        crate::ast::TypeDef::Sum { variants, .. }
                            if backend_type_def_key(self.ctx, t) == key =>
                        {
                            Some(variants)
                        }
                        _ => None,
                    })
                    .ok_or("induct: no definition of the matched type")?;
                Ok((
                    format!("{}.rec", type_to_lean(ty)),
                    variants
                        .iter()
                        .map(|w| super::syntax::lean_ctor_name(&w.name))
                        .collect(),
                ))
            }
            _ => Err("induct: the matched given is not of a list or a sum type".into()),
        }
    }

    /// The name of the Lean `induction` alternative for an arm's pattern,
    /// and which of its fields are of the matched type itself, each of
    /// which brings an induction hypothesis.
    fn constructor_fields(&self, pat: &ResolvedPattern) -> Result<(String, Vec<bool>), String> {
        use crate::codegen::proof_recognize::{PeanoCtor, peano_ctor_role};
        use crate::ir::hir::ResolvedCtor;
        match pat {
            ResolvedPattern::EmptyList => Ok(("nil".into(), vec![])),
            ResolvedPattern::Cons(_, _) => Ok(("cons".into(), vec![false, true])),
            ResolvedPattern::Ctor(ResolvedCtor::User { type_id, name, .. }, _) => {
                let type_name = self.ctx.symbol_table.type_entry(*type_id).key.name.clone();
                match peano_ctor_role(self.ctx, &type_name, name) {
                    Some(PeanoCtor::Zero) => return Ok(("zero".into(), vec![])),
                    Some(PeanoCtor::Succ) => return Ok(("succ".into(), vec![true])),
                    None => {}
                }
                let variant = self
                    .ctx
                    .type_defs
                    .iter()
                    .chain(self.ctx.modules.iter().flat_map(|m| m.type_defs.iter()))
                    .find_map(|t| match t {
                        crate::ast::TypeDef::Sum {
                            name: n, variants, ..
                        } if *n == type_name => variants.iter().find(|w| w.name == *name),
                        _ => None,
                    })
                    .ok_or("induct: no definition of the matched type")?;
                let mentions = |f: &str| {
                    f.split(|c: char| !c.is_alphanumeric() && c != '_' && c != '.')
                        .any(|w| w == type_name)
                };
                if variant
                    .fields
                    .iter()
                    .any(|f| f != &type_name && mentions(f))
                {
                    return Err("induct: the type nests itself inside another type".into());
                }
                Ok((
                    super::syntax::lean_ctor_name(name),
                    variant.fields.iter().map(|f| *f == type_name).collect(),
                ))
            }
            _ => Err("induct: an arm is not one constructor".into()),
        }
    }

    /// Induction along a function that counts an Int toward zero:
    /// `AverSteps.int_measure_induct`, strong induction on the Int's
    /// `toNat`, split on the comparison the function matches on, with the
    /// claim for every value of the varied givens and under the carried
    /// hypotheses as its motive. Each case binds the given, the comparison's
    /// value, the claim at every Int whose `toNat` is smaller, the varied
    /// givens and the carried hypotheses; each hypothesis of a recursive
    /// call is that claim at the call's Int, which a prelude lemma shows
    /// smaller from the comparison (`n - 1` or `n / k` where `n > 0`).
    #[allow(clippy::too_many_arguments)]
    fn induct_toward_zero(
        &mut self,
        def: &crate::ir::proof_steps::Def,
        rec: &crate::ir::proof_steps::induct::Recursion,
        args: &[Term],
        v: &str,
        general: &[(usize, String)],
        arms: &[crate::ir::hir::ResolvedMatchArm],
        carried: &[String],
        cases: &[crate::ir::proof_steps::InductCase],
        eq: &Eqn,
        hyps: &Hyps,
    ) -> Result<String, String> {
        use crate::ir::proof_steps::induct::{self, Descent};
        let lean = super::syntax::aver_name_to_lean;
        let guard = rec
            .guard
            .as_ref()
            .ok_or("induct: not a count toward zero")?;
        let p = &def.params[rec.at];
        let varying: Vec<String> = std::iter::once(v.to_string())
            .chain(general.iter().map(|(_, g)| g.clone()))
            .collect();
        let mentions = |e: &Eqn| {
            let mut fv = Vec::new();
            term::free_vars(&e.lhs, &mut fv);
            term::free_vars(&e.rhs, &mut fv);
            fv.iter().any(|n| varying.contains(n))
        };
        let mut stated: Vec<(String, Eqn)> = Vec::new();
        for name in carried {
            let (_, e) = hyps
                .iter()
                .rev()
                .find(|(h, _)| h == name)
                .ok_or_else(|| format!("induct: {name} is not in scope"))?;
            stated.push((name.clone(), e.clone()));
        }
        let kept: Hyps = hyps.iter().filter(|(_, e)| !mentions(e)).cloned().collect();
        let gs: Vec<String> = general.iter().map(|(_, g)| lean(g)).collect();
        let hs: Vec<String> = carried.iter().map(|n| self.hyp_name(n)).collect();
        let mut motive = String::new();
        if !gs.is_empty() {
            motive.push_str(&format!("∀ {}, ", gs.join(" ")));
        }
        for (_, e) in &stated {
            motive.push_str(&format!("{} → ", self.eqn(e)));
        }
        motive.push_str(&self.eqn(eq));
        // The carried hypotheses as they stand outside, before the cases
        // rebind them as the equations of Bools the steps read.
        let outer: Vec<String> = carried
            .iter()
            .map(|n| self.proof(&Proof::Hyp(n.clone()), hyps))
            .collect::<Result<_, _>>()?;
        let all = format!("steps_below_{}", lean(v));
        let saved = self.prop_hyps.clone();
        self.prop_hyps.retain(|h| !carried.contains(h));
        for c in cases {
            self.prop_hyps.retain(|h| {
                !c.binders.contains(h)
                    && !c.ihs.contains(h)
                    && !c.more.iter().any(|(_, m)| &m.name == h)
            });
        }
        let rendered = (|| -> Result<(String, String, String), String> {
            let mut on = [String::new(), String::new()];
            let mut subject = String::new();
            for (arm, case) in arms.iter().zip(cases) {
                let stated_case = induct::case(
                    def,
                    &self.script.defs,
                    rec,
                    args,
                    v,
                    general,
                    !carried.is_empty(),
                    arm,
                    &case.binders,
                    &case.ihs,
                    &eq.lhs,
                    &eq.rhs,
                )?;
                let (g, at) = stated_case
                    .guard
                    .clone()
                    .ok_or("induct: a case without the comparison")?;
                let value =
                    term::bool_value(&at.rhs).ok_or("induct: the comparison has no value")?;
                subject = self.expr(&at.lhs);
                let mut scope = kept.clone();
                scope.push((g.clone(), at.clone()));
                scope.extend(stated.iter().cloned());
                let g_name = self.hyp_name(&g);
                let positive = positive_from(&guard.subject, guard.stop, &g_name)?;
                let calls = induct::self_calls(&arm.body, def.fn_id, &self.script.defs)?;
                // The claim at the Int recursive call `k` passes and at
                // `values` of the varied givens, under the name `name`.
                let mut haves = String::new();
                let mut taken: Hyps = Vec::new();
                let mut instance = |this: &mut Self,
                                    k: usize,
                                    name: &str,
                                    values: &[Term],
                                    carry: &[Proof]|
                 -> Result<(), String> {
                    let (call, _) = calls.get(k).ok_or("induct: no such recursive call")?;
                    let below = match induct::descent(&call[rec.at], p) {
                        Some(Descent::Less) => format!("(AverSteps.sub_one_lt {positive})"),
                        Some(Descent::Divide(d)) => {
                            format!("(AverSteps.ediv_lt {d} (by decide) {positive})")
                        }
                        None => return Err("induct: a recursive call does not descend".into()),
                    };
                    let smaller = &stated_case.at[k][0].1;
                    let mut at = vec![(v.to_string(), smaller.clone())];
                    at.extend(
                        general
                            .iter()
                            .map(|(_, g)| g.clone())
                            .zip(values.iter().cloned()),
                    );
                    let e = Eqn::new(term::subst(&eq.lhs, &at)?, term::subst(&eq.rhs, &at)?);
                    let mut app = format!("{all} ({}) {below}", this.expr(smaller));
                    for t in values {
                        app.push_str(&format!(" ({})", this.expr(t)));
                    }
                    for q in carry {
                        app.push_str(&format!(" {}", this.proof(q, &scope)?));
                    }
                    // In parentheses: the arguments may sit on a line that
                    // starts left of the `have`.
                    haves.push_str(&format!(
                        "have {} : {} := ({app}); ",
                        this.hyp_name(name),
                        this.eqn(&e)
                    ));
                    taken.push((name.to_string(), e));
                    Ok(())
                };
                for (k, (ih, _)) in stated_case.ihs.iter().enumerate() {
                    if ih == "_" {
                        continue;
                    }
                    let values: Vec<Term> = stated_case.at[k][1..]
                        .iter()
                        .map(|(_, t)| t.clone())
                        .collect();
                    let carry = case.carry.get(k).cloned().unwrap_or_default();
                    instance(self, k, ih, &values, &carry)?;
                }
                for (k, more) in &case.more {
                    instance(self, *k, &more.name, &more.at, &more.carry)?;
                }
                let mut with_ihs = scope.clone();
                with_ihs.extend(taken);
                let body = self.proof(&case.proof, &with_ihs)?;
                let mut names = vec![
                    lean(v),
                    format!("({g_name} : {})", self.eqn(&at)),
                    all.clone(),
                ];
                names.extend(gs.iter().cloned());
                names.extend(hs.iter().cloned());
                on[usize::from(!value)] = format!("(fun {} => ({haves}{body}))", names.join(" "));
            }
            Ok((subject, on[0].clone(), on[1].clone()))
        })();
        self.prop_hyps = saved;
        let (subject, on_true, on_false) = rendered?;
        let mut applied: Vec<String> = gs.clone();
        applied.extend(outer);
        Ok(format!(
            "(AverSteps.int_measure_induct (P := fun {v} => {motive}) (fun {v} => {subject}) {on_true} {on_false} {v} {})",
            applied.join(" "),
            v = lean(v),
        ))
    }

    /// Induction along a function whose recursive calls pass, at the
    /// matched list's place, `List.drop` of a part: a list never longer
    /// than the part, so shorter than the cell matched, but no part of it.
    /// `AverSteps.list_length_induct`, strong induction on the list's
    /// length with the claim for every value of the varied givens and under
    /// the carried hypotheses as its motive: the empty-list case, then the
    /// cell case with the claim at every shorter list. Each hypothesis of a
    /// recursive call is that claim at the call's list, shorter by
    /// `List.length_drop`.
    #[allow(clippy::too_many_arguments)]
    fn induct_by_length(
        &mut self,
        def: &crate::ir::proof_steps::Def,
        rec: &crate::ir::proof_steps::induct::Recursion,
        args: &[Term],
        v: &str,
        general: &[(usize, String)],
        arms: &[crate::ir::hir::ResolvedMatchArm],
        carried: &[String],
        cases: &[crate::ir::proof_steps::InductCase],
        eq: &Eqn,
        hyps: &Hyps,
    ) -> Result<String, String> {
        use crate::ir::proof_steps::induct;
        let lean = super::syntax::aver_name_to_lean;
        let varying: Vec<String> = std::iter::once(v.to_string())
            .chain(general.iter().map(|(_, g)| g.clone()))
            .collect();
        let mentions = |e: &Eqn| {
            let mut fv = Vec::new();
            term::free_vars(&e.lhs, &mut fv);
            term::free_vars(&e.rhs, &mut fv);
            fv.iter().any(|n| varying.contains(n))
        };
        let mut stated: Vec<(String, Eqn)> = Vec::new();
        for name in carried {
            if self.prop_hyps.contains(name) {
                return Err(format!("induct: {name} is a comparison, not carried"));
            }
            let (_, e) = hyps
                .iter()
                .rev()
                .find(|(h, _)| h == name)
                .ok_or_else(|| format!("induct: {name} is not in scope"))?;
            stated.push((name.clone(), e.clone()));
        }
        let kept: Hyps = hyps.iter().filter(|(_, e)| !mentions(e)).cloned().collect();
        let gs: Vec<String> = general.iter().map(|(_, g)| lean(g)).collect();
        let hs: Vec<String> = carried.iter().map(|n| self.hyp_name(n)).collect();
        let mut motive = String::new();
        if !gs.is_empty() {
            motive.push_str(&format!("∀ {}, ", gs.join(" ")));
        }
        for (_, e) in &stated {
            motive.push_str(&format!("{} → ", self.eqn(e)));
        }
        motive.push_str(&self.eqn(eq));
        let outer: Vec<String> = carried
            .iter()
            .map(|n| self.proof(&Proof::Hyp(n.clone()), hyps))
            .collect::<Result<_, _>>()?;
        let all = format!("steps_below_{}", lean(v));
        let mut minors: [Option<String>; 2] = [None, None];
        for (arm, case) in arms.iter().zip(cases) {
            let slot = match &arm.pattern {
                ResolvedPattern::EmptyList => 0,
                ResolvedPattern::Cons(..) => 1,
                _ => return Err("induct: an arm is not [] or [h, ..t]".into()),
            };
            let stated_case = induct::case(
                def,
                &self.script.defs,
                rec,
                args,
                v,
                general,
                !carried.is_empty(),
                arm,
                &case.binders,
                &case.ihs,
                &eq.lhs,
                &eq.rhs,
            )?;
            let here = [(v.to_string(), stated_case.value.clone())];
            let mut scope = kept.clone();
            for (name, e) in &stated {
                scope.push((
                    name.clone(),
                    Eqn::new(term::subst(&e.lhs, &here)?, term::subst(&e.rhs, &here)?),
                ));
            }
            // The claim at the list recursive call `k` passes and at
            // `values` of the varied givens, under the name `name`.
            let mut haves = String::new();
            let mut taken: Hyps = Vec::new();
            let mut instance = |this: &mut Self,
                                k: usize,
                                name: &str,
                                values: &[Term],
                                carry: &[Proof]|
             -> Result<(), String> {
                let shorter = &stated_case
                    .at
                    .get(k)
                    .and_then(|at| at.first())
                    .ok_or("induct: no such recursive call")?
                    .1;
                let mut at = vec![(v.to_string(), shorter.clone())];
                at.extend(
                    general
                        .iter()
                        .map(|(_, g)| g.clone())
                        .zip(values.iter().cloned()),
                );
                let e = Eqn::new(term::subst(&eq.lhs, &at)?, term::subst(&eq.rhs, &at)?);
                let mut app = format!(
                    "{all} ({}) (by simp only [List.length_drop, List.length_cons]; omega)",
                    this.expr(shorter)
                );
                for t in values {
                    app.push_str(&format!(" ({})", this.expr(t)));
                }
                for q in carry {
                    app.push_str(&format!(" {}", this.proof(q, &scope)?));
                }
                haves.push_str(&format!(
                    "have {} : {} := ({app}); ",
                    this.hyp_name(name),
                    this.eqn(&e)
                ));
                taken.push((name.to_string(), e));
                Ok(())
            };
            for (k, (ih, _)) in stated_case.ihs.iter().enumerate() {
                if ih == "_" {
                    continue;
                }
                let values: Vec<Term> = stated_case.at[k][1..]
                    .iter()
                    .map(|(_, t)| t.clone())
                    .collect();
                let carry = case.carry.get(k).cloned().unwrap_or_default();
                instance(self, k, ih, &values, &carry)?;
            }
            for (k, more) in &case.more {
                instance(self, *k, &more.name, &more.at, &more.carry)?;
            }
            let mut with_ihs = scope.clone();
            with_ihs.extend(taken);
            let body = self.proof(&case.proof, &with_ihs)?;
            let mut names: Vec<String> = case.binders.iter().map(|b| lean(b)).collect();
            if slot == 1 {
                names.push(all.clone());
            }
            names.extend(gs.iter().cloned());
            names.extend(hs.iter().cloned());
            minors[slot] = Some(if names.is_empty() {
                format!("({haves}{body})")
            } else {
                format!("(fun {} => ({haves}{body}))", names.join(" "))
            });
        }
        let [Some(nil), Some(cons)] = minors else {
            return Err("induct: the arms are not [] and [h, ..t]".into());
        };
        let mut applied: Vec<String> = gs.clone();
        applied.extend(outer);
        Ok(format!(
            "(AverSteps.list_length_induct (motive := fun {v} => {motive}) {nil} {cons} {v} {})",
            applied.join(" "),
            v = lean(v),
        ))
    }

    /// `AverSteps.list_measure_induct`, strong induction on a bound of the
    /// list's length, with the claim for every value of the generalised
    /// givens and under the carried hypotheses as its motive. Its one case
    /// takes the bound, the list, the hypothesis that the list is at most
    /// that long and the claim at every shorter list; the law `ih` the
    /// steps cite is that claim, stated over the list and the generalised
    /// givens with the conjunction the steps prove as its premise.
    #[allow(clippy::too_many_arguments)]
    fn induct_on_length(
        &mut self,
        structural: bool,
        var: &str,
        lhs: &Term,
        rhs: &Term,
        carried: &[String],
        general: &[String],
        bound: &str,
        bound_hyp: &str,
        ih: &str,
        body: &Proof,
        eq: &Eqn,
        hyps: &Hyps,
    ) -> Result<String, String> {
        let lean = super::syntax::aver_name_to_lean;
        let varying: Vec<&str> = std::iter::once(var)
            .chain(general.iter().map(String::as_str))
            .collect();
        let mentions = |e: &Eqn| {
            let mut fv = Vec::new();
            term::free_vars(&e.lhs, &mut fv);
            term::free_vars(&e.rhs, &mut fv);
            fv.iter().any(|n| varying.contains(&n.as_str()))
        };
        let mut held: Vec<(String, Eqn)> = Vec::new();
        for name in carried {
            let (_, e) = hyps
                .iter()
                .rev()
                .find(|(h, _)| h == name)
                .ok_or_else(|| format!("leninduct: {name} is not in scope"))?;
            held.push((name.clone(), e.clone()));
        }
        let types = &self.script.obligation.types;
        let facts: Vec<Term> = held.iter().map(|(_, e)| e.lhs.clone()).collect();
        let law = crate::ir::proof_steps::measure_ih(
            structural, ih, var, general, types, bound, &facts, lhs, rhs,
        );
        let n = term::var(bound);
        n.set_ty(crate::ast::Type::Int);
        let list = term::var(var);
        if let Some((_, ty)) = types.iter().find(|(g, _)| g == var) {
            list.set_ty(ty.clone());
        }
        let at_most = term::binop(
            BinOp::Lte,
            crate::ir::proof_steps::structural::measure(structural, list),
            n,
        );
        let mut scope: Hyps = hyps.iter().filter(|(_, e)| !mentions(e)).cloned().collect();
        scope.extend(held.iter().cloned());
        scope.push((
            bound_hyp.to_string(),
            Eqn::new(at_most, term::boolean(true)),
        ));
        let gs: Vec<String> = general.iter().map(|g| lean(g)).collect();
        let hs: Vec<String> = carried.iter().map(|n| self.hyp_name(n)).collect();
        let below = format!("steps_below_{}", lean(var));
        let binder = |g: &str| match types.iter().find(|(n, _)| n == g) {
            Some((_, ty)) => format!("({} : {})", lean(g), super::types::term_type_to_lean(ty)),
            None => lean(g),
        };
        let premise = law.premise.clone().ok_or("leninduct: no premise")?;
        let mut ih_type = String::from("∀");
        for g in std::iter::once(var).chain(general.iter().map(String::as_str)) {
            ih_type.push(' ');
            ih_type.push_str(&binder(g));
        }
        ih_type.push_str(&format!(
            ", {} → {}",
            self.eqn(&Eqn::new(premise, term::boolean(true))),
            self.eqn(eq)
        ));
        // The bound from the premise's first conjunct, then each carried
        // fact from the rest, in order.
        let (shorter, mut rest) = if held.is_empty() {
            ("steps_p".to_string(), String::new())
        } else {
            (
                "(AverSteps.and_elim_l _ _ steps_p)".to_string(),
                "(AverSteps.and_elim_r _ _ steps_p)".to_string(),
            )
        };
        let mut carry = Vec::new();
        for k in 0..held.len() {
            if k + 1 == held.len() {
                carry.push(rest.clone());
            } else {
                carry.push(format!("(AverSteps.and_elim_l _ _ {rest})"));
                rest = format!("(AverSteps.and_elim_r _ _ {rest})");
            }
        }
        let mut params = vec![lean(var)];
        params.extend(gs.iter().cloned());
        let mut applied = vec![below.clone(), lean(var), shorter];
        applied.extend(gs.iter().cloned());
        applied.extend(carry);
        let ih_value = format!("fun {} steps_p => {}", params.join(" "), applied.join(" "));
        let outer: Vec<String> = carried
            .iter()
            .map(|n| self.proof(&Proof::Hyp(n.clone()), hyps))
            .collect::<Result<_, _>>()?;
        let saved = self.prop_hyps.clone();
        self.prop_hyps
            .retain(|h| !carried.contains(h) && h != bound_hyp);
        self.local_laws.push(law);
        self.laws.insert(ih.to_string(), lean(ih));
        let rendered = self.proof(body, &scope);
        self.laws.remove(ih);
        self.local_laws.pop();
        self.prop_hyps = saved;
        let step = rendered?;
        let mut motive = String::new();
        if !gs.is_empty() {
            motive.push_str(&format!("∀ {}, ", gs.join(" ")));
        }
        for (_, e) in &held {
            motive.push_str(&format!("{} → ", self.eqn(e)));
        }
        motive.push_str(&self.eqn(eq));
        let inner: Vec<String> = gs.iter().chain(&hs).cloned().collect();
        let inner = if inner.is_empty() {
            String::new()
        } else {
            format!("fun {} => ", inner.join(" "))
        };
        Ok(format!(
            "(AverSteps.{} (motive := fun {v} => {motive}) (fun {} {v} {} {below} => {inner}have {} : {ih_type} := ({ih_value}); {step}) {v}{}{})",
            if structural {
                "size_measure_induct"
            } else {
                "list_measure_induct"
            },
            lean(bound),
            self.hyp_name(bound_hyp),
            lean(ih),
            gs.iter().map(|g| format!(" {g}")).collect::<String>(),
            outer.iter().map(|p| format!(" {p}")).collect::<String>(),
            v = lean(var),
        ))
    }

    /// The claims of a [`Proof::Measure`], proved together by
    /// `AverSteps.measure_induct` on the list of their entries: where the
    /// entries are `m`, each claim holds, if every claim holds at every
    /// list below `m` with no negative entry. The law proved is the claim
    /// that states it, at its own entries.
    fn induct_on_measure(&mut self, hyps: &Hyps) -> Result<String, String> {
        let lean = super::syntax::aver_name_to_lean;
        let script = self.script;
        let Proof::Measure { claims } = &script.proof else {
            return Err("a measure induction is the whole proof of a law".into());
        };
        let statements =
            crate::ir::proof_steps::measure::statements(script, &self.ctx.symbol_table)?;
        let width = claims.first().map_or(0, |c| c.entries.len());
        let binders = |types: &[(String, crate::ast::Type)]| -> String {
            types
                .iter()
                .map(|(n, ty)| format!(" ({} : {})", lean(n), super::types::term_type_to_lean(ty)))
                .collect()
        };
        // The premise of a claim: its own `when`, then one part per entry.
        let has_when = |c: &crate::ir::proof_steps::MeasureClaim| {
            c.law
                .premise
                .as_ref()
                .is_some_and(|p| *p != term::boolean(true))
        };
        let place = |k: usize, of: &str| {
            let mut out = of.to_string();
            for _ in 0..k {
                out.push_str(".2");
            }
            if k + 1 < claims.len() {
                out.push_str(".1");
            }
            out
        };
        // `own`, where the claim has a `when`, then every entry equal to
        // itself.
        let at_entries = |own: Option<String>| {
            let mut parts: Vec<String> = own.into_iter().collect();
            parts.extend((0..width).map(|_| "(AverSteps.beq_refl _)".to_string()));
            let last = parts.pop().unwrap_or_default();
            parts.iter().rev().fold(last, |rest, p| {
                format!("(Bool.and_eq_true_iff.mpr ⟨{p}, {rest}⟩)")
            })
        };
        let (own_types, names): (Vec<_>, Vec<_>) = statements
            .iter()
            .zip(claims)
            .map(|((stated, _), c)| stated.types.split_at(c.law.givens.len()))
            .unzip();
        let names = names.first().copied().unwrap_or_default();
        let bound: Vec<String> = names.iter().map(|(n, _)| lean(n)).collect();
        let mut stated_types = Vec::new();
        let mut proofs = Vec::new();
        for (k, ((stated, smaller), c)) in statements.iter().zip(claims).enumerate() {
            let premise = stated
                .premise
                .clone()
                .ok_or("a measure claim has no premise")?;
            let when = Eqn::new(premise, term::boolean(true));
            stated_types.push(format!(
                "(∀{} (_ : {}), {})",
                binders(own_types[k]),
                self.eqn(&when),
                self.eqn(&Eqn::new(stated.lhs.clone(), stated.rhs.clone()))
            ));
            let mut sub = script.clone();
            sub.obligation.givens = stated.givens.clone();
            sub.obligation.types = stated.types.clone();
            sub.obligation.premise = stated.premise.clone();
            sub.obligation.lhs = stated.lhs.clone();
            sub.obligation.rhs = stated.rhs.clone();
            sub.proof = c.proof.clone();
            let mut r = Renderer {
                script: &sub,
                local_finite: Vec::new(),
                ctx: self.ctx,
                laws: self.laws.clone(),
                raw_laws: self.raw_laws.clone(),
                unfolds: std::mem::take(&mut self.unfolds),
                support: std::mem::take(&mut self.support),
                generic: self.generic,
                prop_hyps: Vec::new(),
                state_next: true,
                local_laws: smaller.clone(),
            };
            let mut cited = String::new();
            for (j, (law, of)) in smaller.iter().zip(claims).enumerate() {
                r.laws.insert(law.key.clone(), lean(&law.key));
                let renamed: Vec<(String, Term)> = of
                    .law
                    .givens
                    .iter()
                    .cloned()
                    .zip(law.givens.iter().map(|n| term::var(n)))
                    .collect();
                let at = of
                    .entries
                    .iter()
                    .map(|e| term::subst(e, &renamed).map(|e| r.expr(&e)))
                    .collect::<Result<Vec<_>, _>>()?
                    .join(", ");
                let (own, low) = if has_when(of) {
                    (
                        Some("(AverSteps.and_elim_l _ _ steps_p)".to_string()),
                        "(AverSteps.and_elim_r _ _ steps_p)",
                    )
                } else {
                    (None, "steps_p")
                };
                let premise = law
                    .premise
                    .clone()
                    .ok_or("a measure claim has no premise")?;
                let given: String = law.givens.iter().map(|g| format!(" {}", lean(g))).collect();
                let below = format!("(steps_below [{at}] rfl {low}{} rfl)", " _".repeat(width));
                cited.push_str(&format!(
                    "have {} : ∀{} (_ : {}), {} := fun{given} steps_p => {}{given} {}; ",
                    lean(&law.key),
                    binders(&law.types),
                    r.eqn(&Eqn::new(premise, term::boolean(true))),
                    r.eqn(&Eqn::new(law.lhs.clone(), law.rhs.clone())),
                    place(j, &below),
                    at_entries(own)
                ));
            }
            let rendered = r.proof(&sub.proof, &vec![("when".to_string(), when)]);
            self.unfolds = r.unfolds;
            self.support = r.support;
            let given: String = c
                .law
                .givens
                .iter()
                .map(|g| format!(" {}", lean(g)))
                .collect();
            proofs.push(format!("(fun{given} h_when => {cited}{})", rendered?));
        }
        let ob = &script.obligation;
        let own = claims
            .iter()
            .position(|c| {
                c.law.givens == ob.givens
                    && c.law.premise == ob.premise
                    && c.law.lhs == ob.lhs
                    && c.law.rhs == ob.rhs
            })
            .ok_or("no claim is the law")?;
        let when = if has_when(&claims[own]) {
            Some(self.proof(&Proof::Hyp("when".into()), hyps)?)
        } else {
            None
        };
        let entries: Vec<String> = claims[own].entries.iter().map(|e| self.expr(e)).collect();
        let all = format!(
            "(AverSteps.measure_induct (P := fun steps_m => ∀ {0} : Int, steps_m = [{1}] → {2}) (fun _ steps_below {0} steps_at => by subst steps_at; exact {3}) [{4}]{5} rfl)",
            bound.join(" "),
            bound.join(", "),
            stated_types.join(" ∧ "),
            if proofs.len() == 1 {
                proofs.remove(0)
            } else {
                format!("⟨{}⟩", proofs.join(", "))
            },
            entries.join(", "),
            " _".repeat(width),
        );
        let given: String = ob.givens.iter().map(|g| format!(" {}", lean(g))).collect();
        Ok(format!("{}{given} {}", place(own, &all), at_entries(when)))
    }

    fn hyp_name(&self, name: &str) -> String {
        if name == "when" {
            "h_when".to_string()
        } else {
            name.to_string()
        }
    }

    fn concl(&self, p: &Proof, hyps: &Hyps) -> Result<Eqn, String> {
        // Joint and Measure are whole-script proofs, not an ordinary equation step. Its
        // separately elaborated publication must have precisely this type.
        if matches!(p, Proof::Joint { .. } | Proof::Measure { .. }) && p == &self.script.proof {
            return Ok(Eqn::new(
                self.script.obligation.lhs.clone(),
                self.script.obligation.rhs.clone(),
            ));
        }
        claim_with(p, self.script, hyps, &self.local_laws)
    }

    fn proof(&mut self, p: &Proof, hyps: &Hyps) -> Result<String, String> {
        self.proof_in(p, hyps, None)
    }

    /// `p` as a step term, its equation stated with the empty lists typed
    /// after `expected`: the same equation as the step around it states it.
    fn proof_in(
        &mut self,
        p: &Proof,
        hyps: &Hyps,
        expected: Option<&Eqn>,
    ) -> Result<String, String> {
        let eq = super::step_types::equation(&self.concl(p, hyps)?, expected);
        // A step whose term already says what it proves is not stated
        // again: a lemma or a hypothesis applied to its arguments, and the
        // chains, flips and congruences built from such terms. Stating each
        // one wrote the terms of the equation out at every level, which Lean
        // parsed and elaborated again each time. What proves by evaluation or
        // by a tactic, and the whole proof, keep their `show`.
        let stated = std::mem::replace(&mut self.state_next, false);
        let mut says_itself = !stated
            && match p {
                Proof::Symm(_)
                | Proof::Trans { .. }
                | Proof::Congr { .. }
                | Proof::Unfold { .. } => true,
                Proof::Rule { rule, .. } => lemma(*rule) != "rfl",
                Proof::Hyp(n) => !self.prop_hyps.contains(n),
                Proof::Law { law, .. } => self.script.law(law).is_none_or(|l| {
                    l.fact.is_some() || !(is_prop_comparison(&l.lhs) || is_prop_comparison(&l.rhs))
                }),
                _ => false,
            };
        let body = match p {
            Proof::Measure { .. } => self.induct_on_measure(hyps)?,
            Proof::Joint { .. } => {
                let ob = &self.script.obligation;
                let mut application = super::joint::publication_name(self.ctx, self.script);
                for n in &ob.givens {
                    application.push_str(&format!(" {}", aver_name_to_lean(n)));
                }
                if let Some(p) = &ob.premise {
                    application.push_str(if is_prop_comparison(p) {
                        " (decide_eq_true (Eq.mpr h_when rfl))"
                    } else {
                        " h_when"
                    });
                }
                format!(
                    "(by simpa only [beq_iff_eq, Bool.beq_eq_decide_eq, decide_eq_true_eq] using ({application}))"
                )
            }
            // A module-level binding is a Lean `def` with no parameters;
            // its value is its definitional unfolding.
            // `[x, y]` is notation for `x :: [y]`.
            // Lean writes a text of parts as one left-nested append, so its
            // first part in front of the others is associativity; `+` on
            // texts is `++` by definition.
            Proof::Cell { list } if matches!(list.node, ResolvedExpr::InterpolatedStr(_)) => {
                "by first | rfl | (show _ = (_ : String) ++ _; simp [String.append_assoc])"
                    .to_string()
            }
            Proof::Refl(_)
            | Proof::Proj { .. }
            | Proof::Cell { .. }
            | Proof::UnfoldConst { .. } => "rfl".to_string(),
            Proof::Subterm { hyps: names, .. } => {
                let mut local = String::new();
                for (i, n) in names.iter().enumerate() {
                    let (_, e) = hyps
                        .iter()
                        .rev()
                        .find(|(h, _)| h == n)
                        .ok_or_else(|| format!("subterm: {n} is not in scope"))?;
                    local.push_str(&format!(
                        "have steps_part_{i} : {} := {}; ",
                        self.eqn(e),
                        self.proof(&Proof::Hyp(n.clone()), hyps)?
                    ));
                    // The lemma only elaborates on an actual successful
                    // indexed-read equation. It is proved from Lean core's
                    // Array membership size bound, not an added axiom.
                    local.push_str(&format!(
                        "(try have steps_index_{i} := AverMeasure.indexed_size steps_part_{i}); \
                         (try have steps_index_rev_{i} := AverMeasure.indexed_size steps_part_{i}.symm); "
                    ));
                }
                format!("by {local}simp_all [AverMeasure.array_size_eq]; omega")
            }
            Proof::Symm(inner) => {
                let flipped = Eqn::new(eq.rhs.clone(), eq.lhs.clone());
                format!("Eq.symm {}", self.proof_in(inner, hyps, Some(&flipped))?)
            }
            Proof::Trans { terms, steps } => {
                let terms = super::step_types::chain(terms, Some(&eq));
                let mut parts = Vec::new();
                for (i, s) in steps.iter().enumerate() {
                    let around = match (terms.get(i), terms.get(i + 1)) {
                        (Some(a), Some(b)) => Some(Eqn::new(a.clone(), b.clone())),
                        _ => None,
                    };
                    parts.push(self.proof_in(s, hyps, around.as_ref())?);
                }
                let mut acc = parts.pop().expect("trans has steps");
                while let Some(prev) = parts.pop() {
                    acc = format!("(Eq.trans {prev} {acc})");
                }
                acc
            }
            Proof::Congr { ctx, inner } => {
                let around = match (
                    super::step_types::at_hole(ctx, &eq.lhs),
                    super::step_types::at_hole(ctx, &eq.rhs),
                ) {
                    (Some(a), Some(b)) => Some(Eqn::new(a, b)),
                    _ => None,
                };
                let inner_eq =
                    super::step_types::equation(&self.concl(inner, hyps)?, around.as_ref());
                let ctx = &super::step_types::context(ctx, &eq.lhs);
                let binder = match inner_eq
                    .lhs
                    .ty()
                    .filter(|ty| crate::types::checker::type_is_fully_concrete(ty))
                {
                    Some(ty) => format!("({HOLE} : {})", super::types::term_type_to_lean(ty)),
                    // Without its type the hole is read off the step
                    // inside, so that step and this one are stated.
                    None => {
                        says_itself = false;
                        self.state_next = true;
                        HOLE.to_string()
                    }
                };
                let body = self.expr(ctx);
                format!(
                    "congrArg (fun {binder} => {body}) {}",
                    self.proof_in(inner, hyps, Some(&inner_eq))?
                )
            }
            Proof::Unfold {
                fn_id,
                arm,
                args,
                binders,
                premise,
            } => {
                let (name, extra, unequal) = self.unfold_lemma(*fn_id, *arm, binders)?;
                let mut s = name;
                for (i, a) in args.iter().enumerate() {
                    s.push(' ');
                    s.push_str(&self.expr(&super::step_types::call_argument(a, i, &eq.lhs)));
                }
                for a in &extra {
                    s.push(' ');
                    s.push_str(&self.expr(a));
                }
                if let Some(p) = premise {
                    s.push(' ');
                    s.push_str(&self.proof(p, hyps)?);
                }
                // The hypotheses that rule out the earlier literal arms.
                for e in &unequal {
                    let lhs = term::canon(&e.lhs);
                    let (h, _) = hyps
                        .iter()
                        .rev()
                        .find(|(_, h)| {
                            term::canon(&h.lhs) == lhs && term::bool_value(&h.rhs) == Some(false)
                        })
                        .ok_or("unfold: no hypothesis rules out an earlier arm")?;
                    s.push(' ');
                    s.push_str(&self.hyp_name(h));
                }
                if super::joint::member_script(self.ctx, *fn_id).is_some() {
                    s.push_str(
                        " (by simp_all only [Bool.and_eq_true, decide_eq_true_eq] <;> omega)",
                    );
                }
                s
            }
            Proof::Arm {
                term: t,
                arm,
                binders,
                premise,
            } => {
                let ResolvedExpr::Match { subject, arms } = &t.node else {
                    return Err("arm: not a match".into());
                };
                let pat = &arms[*arm as usize - 1].pattern;
                let literal;
                let pat = match binders.as_slice() {
                    [v] if crate::ir::proof_steps::claim::is_catch_all(pat) => {
                        match term::bool_value(v) {
                            Some(b) => {
                                literal = ResolvedPattern::Literal(crate::ast::Literal::Bool(b));
                                &literal
                            }
                            None => pat,
                        }
                    }
                    _ => pat,
                };
                // The evidence is read off the subject: a comparison is a
                // Prop in the model, so its Bool premise goes through
                // `decide`.
                // `have`, not `(fun h_arm => …) premise`: applied to its
                // premise, the function's type is unified with the stated
                // equation before a `match` on either side is elaborated,
                // and Lean then takes the premise for that `match`.
                // The last arm takes what no literal before it is, by the
                // hypotheses that say so of each.
                let ruled_out: Vec<String> = match binders.as_slice() {
                    [v] if crate::ir::proof_steps::claim::is_catch_all(pat) => arms
                        [..*arm as usize - 1]
                        .iter()
                        .filter(|a| !crate::ir::proof_steps::claim::excludes(&a.pattern, v))
                        .filter_map(|a| {
                            let ResolvedPattern::Literal(l) = &a.pattern else {
                                return None;
                            };
                            let k = Spanned::bare(ResolvedExpr::Literal(l.clone()));
                            let lhs = term::canon(&crate::ir::proof_steps::unequal(v, &k).lhs);
                            hyps.iter()
                                .rev()
                                .find(|(_, h)| {
                                    term::canon(&h.lhs) == lhs
                                        && term::bool_value(&h.rhs) == Some(false)
                                })
                                .map(|(h, _)| self.hyp_name(h))
                        })
                        .collect(),
                    _ => Vec::new(),
                };
                if !ruled_out.is_empty() {
                    let refuted = ruled_out
                        .iter()
                        .map(|h| {
                            format!("(rename_i h_is; have h_no := {h}; rw [h_is] at h_no; exact absurd h_no (by decide))")
                        })
                        .collect::<Vec<_>>()
                        .join(" | ");
                    // `split` may substitute the literal throughout the
                    // context, leaving no equation to rename and rewrite.
                    // In that case the exclusion is already contradictory.
                    return Ok(format!(
                        "(by split <;> first | rfl | contradiction | {refuted})"
                    ));
                }
                let tactic = arm_tactic(pat, subject, "h_arm")?;
                format!(
                    "(have h_arm := {}; by {tactic})",
                    self.proof(premise, hyps)?
                )
            }
            // A `when` that is a bare comparison is stated `(a < b) = true`,
            // which Lean reads as an equation of Props; recover the Bool
            // equation the steps use.
            Proof::Hyp(name) if self.prop_hyps.contains(name) => format!(
                "decide_eq_true (of_eq_true ({}.trans (eq_self true)))",
                self.hyp_name(name)
            ),
            Proof::Hyp(name) => self.hyp_name(name),
            Proof::Rule { rule, .. } if lemma(*rule) == "rfl" => "rfl".to_string(),
            Proof::Rule {
                rule,
                subst,
                premises,
            } => {
                let mut s = lemma(*rule).to_string();
                let (_, schema) = rule.schema();
                for (name, v) in subst {
                    s.push(' ');
                    s.push_str(&self.expr(&super::step_types::argument(v, name, &schema, &eq)));
                }
                for p in premises {
                    s.push(' ');
                    s.push_str(&self.proof(p, hyps)?);
                }
                s
            }
            Proof::Law {
                law,
                subst,
                premise,
            } => {
                let mut s = self
                    .laws
                    .get(law)
                    .cloned()
                    .ok_or_else(|| format!("law {law} has no theorem to cite"))?;
                for (_, v) in subst {
                    s.push(' ');
                    s.push_str(&self.expr(v));
                }
                let cited = self.script.law(law);
                // The theorem of a law with givens of refined types takes
                // the proof of the law's own `when` alone.
                let premise = match cited {
                    Some(l) if !l.refined.is_empty() => own_when_proof(premise.as_deref(), l)?,
                    _ => premise.as_deref(),
                };
                if let Some(p) = premise {
                    let p = self.proof(p, hyps)?;
                    // A bare comparison as `when` is a Prop in the theorem.
                    let prop = !self.raw_laws.contains(law)
                        && cited.and_then(|l| l.when()).is_some_and(is_prop_comparison);
                    s.push(' ');
                    if prop {
                        s.push_str(&format!(
                            "(propext ⟨fun _ => rfl, fun _ => of_decide_eq_true {p}⟩)"
                        ));
                    } else {
                        s.push_str(&p);
                    }
                }
                match cited {
                    // A fact is stated as the equation of Bools the steps
                    // read.
                    Some(l) if l.fact.is_some() || self.raw_laws.contains(law) => s,
                    Some(l) => from_statement(&l.lhs, &l.rhs, format!("({s})")),
                    None => s,
                }
            }
            // `decide` reads only a closed statement; two different
            // constructors that hold a variable differ by reduction alone,
            // and so do two lists over an element type without a decidable
            // `=` (`[].reverse = []` in a fact over every type).
            Proof::Compute { lhs, .. } => {
                let mut free = Vec::new();
                term::free_vars(lhs, &mut free);
                if free.is_empty() {
                    "by first | decide | rfl".to_string()
                } else {
                    "rfl".to_string()
                }
            }
            Proof::Cases {
                on,
                hyp,
                if_true,
                if_false,
            } => {
                let with = |v: bool| {
                    let mut h = hyps.clone();
                    h.push((hyp.clone(), Eqn::new(on.clone(), term::boolean(v))));
                    h
                };
                let pf = self.proof(if_false, &with(false))?;
                let pt = self.proof(if_true, &with(true))?;
                format!(
                    "AverSteps.bool_cases {} (fun {hyp} => {pf}) (fun {hyp} => {pt})",
                    self.expr(on)
                )
            }
            // `T.casesOn` with the motive `on = x → claim`, applied to `on`
            // and `rfl`: one function per constructor, over its fields and
            // the hypothesis that `on` is it.
            // A split on the arms of a literal match: one `bool_cases` on
            // `on == k` per literal, whose true branch is that literal's
            // case under `hyp : on = k` (from `eq_of_beq`) and whose false
            // branch names the catch-all case's hypothesis `(on == k) =
            // false`; the catch-all case is innermost.
            Proof::Split { on, hyp, cases, .. }
                if matches!(
                    cases.last().map(|c| &c.ctor),
                    Some(crate::ir::proof_steps::SplitCtor::Other)
                ) =>
            {
                let lean = super::syntax::aver_name_to_lean;
                let hss = crate::ir::proof_steps::split_hyps(on, hyp, cases);
                let (other, lits) = cases.split_last().ok_or("split: no cases")?;
                if other.binders.len() != lits.len() {
                    return Err("split: one hypothesis per literal".into());
                }
                let mut scope = hyps.clone();
                scope.extend(hss[lits.len()].iter().cloned());
                let mut acc = self.proof(&other.proof, &scope)?;
                let h = self.hyp_name(hyp);
                for (i, case) in lits.iter().enumerate().rev() {
                    let k = case
                        .value()
                        .ok_or("split: a literal case has its literal")?;
                    let mut scope = hyps.clone();
                    scope.extend(hss[i].iter().cloned());
                    let body = self.proof(&case.proof, &scope)?;
                    let cond = term::binop(BinOp::Eq, on.clone(), k.clone());
                    acc = format!(
                        "(AverSteps.bool_cases {} (fun {} => {acc}) (fun {h}_beq => (fun {h} => {body}) (AverSteps.eq_of_beq {} {} {h}_beq)))",
                        self.expr(&cond),
                        lean(&other.binders[i]),
                        self.expr(on),
                        self.expr(&k),
                    );
                }
                acc
            }
            Proof::Split { on, hyp, cases, .. }
                if matches!(on.ty(), Some(crate::ast::Type::Tuple(_))) =>
            {
                let [case] = cases.as_slice() else {
                    return Err("tuple split: exactly one case".into());
                };
                if !matches!(case.ctor, crate::ir::proof_steps::SplitCtor::Tuple) {
                    return Err("tuple split: expected the tuple constructor".into());
                }
                let mut scope = hyps.clone();
                scope.extend(crate::ir::proof_steps::split_hyps(on, hyp, cases).remove(0));
                let body = self.finite_case(on, case, &scope)?;
                tuple_split::render(
                    &self.expr(on),
                    &self.eqn(&eq),
                    &case
                        .binders
                        .iter()
                        .map(|b| aver_name_to_lean(b))
                        .collect::<Vec<_>>(),
                    &self.hyp_name(hyp),
                    &body,
                )?
            }
            Proof::Split { on, hyp, cases, .. } => {
                let (recursor, order) = self.recursor(on)?;
                let cases_on = recursor
                    .strip_suffix(".rec")
                    .ok_or("split: no recursor")?
                    .to_string()
                    + ".casesOn";
                if order.len() != cases.len() {
                    return Err("split: one case per constructor".into());
                }
                let lean = super::syntax::aver_name_to_lean;
                let h = self.hyp_name(hyp);
                // Nested inductive types call this parameter `motive_1`.
                // User sums have no type parameters, so supply the motive
                // positionally rather than depending on Lean's binder name.
                let elimination = if matches!(on.ty(), Some(crate::ast::Type::Named { .. }))
                    && recursor != "Nat.rec"
                {
                    format!("@{cases_on} (fun")
                } else {
                    format!("{cases_on} (motive := fun")
                };
                let mut s = format!(
                    "({elimination} steps_split => {} = steps_split → {}) ({})",
                    self.expr(on),
                    self.eqn(&eq),
                    self.expr(on)
                );
                for (case, hs) in cases
                    .iter()
                    .zip(crate::ir::proof_steps::split_hyps(on, hyp, cases))
                {
                    let mut scope = hyps.clone();
                    scope.extend(hs);
                    let body = self.finite_case(on, case, &scope)?;
                    let mut names: Vec<String> = case.binders.iter().map(|b| lean(b)).collect();
                    names.push(h.clone());
                    s.push_str(&format!(" (fun {} => {body})", names.join(" ")));
                }
                s.push_str(" rfl)");
                s
            }
            // `f.induct`, the functional induction principle Lean derives
            // from `f`'s own recursion, with the claim as its motive and
            // one explicit function per case: the parameters that are not
            // matched, the arm's pattern variables, then one hypothesis per
            // recursive call.
            Proof::Induct {
                fn_id,
                args,
                carried,
                cases,
                ..
            } => {
                let def = self.script.def(*fn_id).ok_or("induct: no definition")?;
                let rec = crate::ir::proof_steps::induct::recursion(def, &self.script.defs)?
                    .ok_or("induct: the function does not recurse")?;
                let j = rec.at;
                let (v, general) = crate::ir::proof_steps::induct::varied(
                    args,
                    j,
                    &self.script.obligation.givens,
                )?;
                let arms = crate::ir::proof_steps::induct::recursion_arms(def, &self.script.defs)
                    .ok_or("induct: the body is not a match")?;
                let over = crate::ir::proof_steps::induct::over_inner(
                    def,
                    &self.script.defs,
                    &general,
                    !carried.is_empty(),
                );
                if over
                    && (rec.guard.is_some()
                        || crate::ir::proof_steps::induct::drops(def, &self.script.defs))
                {
                    // The whole-definition scan also sees the outer match.
                    // Its guard is already in scope in each induction case;
                    // refuse only hypotheses deferred by a real inner match.
                    for (arm, case) in arms.iter().zip(cases) {
                        let stated = crate::ir::proof_steps::induct::case(
                            def,
                            &self.script.defs,
                            &rec,
                            args,
                            &v,
                            &general,
                            !carried.is_empty(),
                            arm,
                            &case.binders,
                            &case.ihs,
                            &eq.lhs,
                            &eq.rhs,
                        )?;
                        if stated.over.iter().any(|deferred| *deferred) {
                            return Err(
                                "induct: a hypothesis over the varied givens is followed only along the parts of a value"
                                    .into(),
                            );
                        }
                    }
                }
                if rec.guard.is_some() {
                    self.induct_toward_zero(
                        def, &rec, args, &v, &general, arms, carried, cases, &eq, hyps,
                    )?
                } else if crate::ir::proof_steps::induct::drops(def, &self.script.defs) {
                    self.induct_by_length(
                        def, &rec, args, &v, &general, arms, carried, cases, &eq, hyps,
                    )?
                } else if crate::ir::proof_steps::induct::nested_split(def, &self.script.defs)
                    || over
                    || !carried.is_empty()
                    || cases.iter().any(|c| !c.more.is_empty())
                {
                    self.induct_by_cases_of_type(
                        def, &rec, args, &v, &general, arms, carried, cases, &eq, hyps,
                    )?
                } else {
                    let lean = super::syntax::aver_name_to_lean;
                    let place = |k: usize| -> String {
                        if k == j {
                            lean(&v)
                        } else {
                            general
                                .iter()
                                .find(|(g, _)| *g == k)
                                .map(|(_, n)| lean(n))
                                .unwrap_or_else(|| "_".to_string())
                        }
                    };
                    let f_name = emit_expr(
                        &Spanned::bare(ResolvedExpr::Call(
                            ResolvedCallee::Fn(*fn_id),
                            crate::ast::shared::vec(Vec::new()),
                        )),
                        self.ctx,
                    );
                    // Lean leaves out of `f.induct` every parameter each
                    // recursive call passes on unchanged.
                    let own = crate::ir::proof_steps::induct::self_calls(
                        &def.body,
                        *fn_id,
                        &self.script.defs,
                    )?;
                    let fixed: Vec<bool> = (0..args.len())
                        .map(|k| {
                            k != j
                                && own.iter().all(|(call, inner)| {
                                    matches!(&call[k].node, ResolvedExpr::Ident(n)
                                        if *n == def.params[k] && !inner.contains(n))
                                })
                        })
                        .collect();
                    let varies = |k: &usize| !fixed[*k];
                    let motive_binders: Vec<String> =
                        (0..args.len()).filter(varies).map(place).collect();
                    let mut s = format!(
                        "({f_name}.induct (motive := fun {} => {})",
                        motive_binders.join(" "),
                        self.eqn(&eq)
                    );
                    let mut scope_hyps: Vec<Hyps> = Vec::new();
                    for (arm, case) in arms.iter().zip(cases) {
                        let ihs = crate::ir::proof_steps::induct::case(
                            def,
                            &self.script.defs,
                            &rec,
                            args,
                            &v,
                            &general,
                            !carried.is_empty(),
                            arm,
                            &case.binders,
                            &case.ihs,
                            &eq.lhs,
                            &eq.rhs,
                        )?
                        .ihs;
                        let mut scope = hyps.clone();
                        scope.extend(ihs);
                        scope_hyps.push(scope);
                    }
                    for (case, scope) in cases.iter().zip(&scope_hyps) {
                        let mut binders: Vec<String> = (0..args.len())
                            .filter(|k| *k != j && varies(k))
                            .map(place)
                            .collect();
                        binders.extend(case.binders.iter().map(|b| lean(b)));
                        binders.extend(case.ihs.iter().cloned());
                        let body = self.proof(&case.proof, scope)?;
                        if binders.is_empty() {
                            s.push_str(&format!(" ({body})"));
                        } else {
                            s.push_str(&format!(" (fun {} => {body})", binders.join(" ")));
                        }
                    }
                    for (k, a) in args.iter().enumerate() {
                        if varies(&k) {
                            s.push(' ');
                            s.push_str(&self.expr(a));
                        }
                    }
                    s.push(')');
                    s
                }
            }
            // `List.rec` with the claim, for every value of the generalised
            // givens and under the carried hypotheses, as its motive: the
            // empty-list case, then the cell case over the head, the tail and
            // the claim at the tail, applied at each hypothesis's values and
            // to the proofs of the carried hypotheses there. The recursor is
            // applied to the carried hypotheses as they stand outside.
            Proof::InductList {
                on,
                var,
                carried,
                nil,
                head,
                tail,
                general,
                ihs,
                cons,
                lhs,
                rhs,
            } => {
                let lean = super::syntax::aver_name_to_lean;
                let alias = term::var(var);
                if let Some(ty) = on.ty() {
                    alias.set_ty(ty.clone());
                }
                let claim = Eqn::new(
                    term::replace(lhs, on, &alias)?,
                    term::replace(rhs, on, &alias)?,
                );
                let generalized_hyps: Hyps = hyps
                    .iter()
                    .map(|(name, e)| {
                        Ok((
                            name.clone(),
                            Eqn::new(
                                term::replace(&e.lhs, on, &alias)?,
                                term::replace(&e.rhs, on, &alias)?,
                            ),
                        ))
                    })
                    .collect::<Result<_, String>>()?;
                let gs: Vec<String> = general.iter().map(|g| lean(g)).collect();
                let varying: Vec<&String> = std::iter::once(var).chain(general).collect();
                let mentions = |e: &Eqn| {
                    let mut fv = Vec::new();
                    term::free_vars(&e.lhs, &mut fv);
                    term::free_vars(&e.rhs, &mut fv);
                    fv.iter().any(|n| varying.contains(&n))
                };
                let mut held: Vec<(String, Eqn)> = Vec::new();
                for name in carried {
                    let (_, e) = generalized_hyps
                        .iter()
                        .rev()
                        .find(|(h, _)| h == name)
                        .ok_or_else(|| format!("listinduct: {name} is not in scope"))?;
                    held.push((name.clone(), e.clone()));
                }
                let kept: Hyps = generalized_hyps
                    .iter()
                    .filter(|(_, e)| !mentions(e))
                    .cloned()
                    .collect();
                let at_case = |x: &Term| -> Result<Hyps, String> {
                    let m = [(var.clone(), x.clone())];
                    let mut scope = kept.clone();
                    for (n, e) in &held {
                        scope.push((
                            n.clone(),
                            Eqn::new(term::subst(&e.lhs, &m)?, term::subst(&e.rhs, &m)?),
                        ));
                    }
                    Ok(scope)
                };
                let mut stated = Vec::new();
                for ih in ihs {
                    let mut at = vec![(var.clone(), term::var(tail))];
                    at.extend(general.iter().cloned().zip(ih.at.iter().cloned()));
                    let e = Eqn::new(term::subst(&claim.lhs, &at)?, term::subst(&claim.rhs, &at)?);
                    stated.push((ih.name.clone(), e));
                }
                let outer: Vec<String> = carried
                    .iter()
                    .map(|n| self.proof(&Proof::Hyp(n.clone()), hyps))
                    .collect::<Result<_, _>>()?;
                let hs: Vec<String> = carried.iter().map(|n| self.hyp_name(n)).collect();
                let all = format!("steps_all_{}", lean(tail));
                let cell =
                    term::builtin("List.prepend", vec![term::var(head), term::var(tail)], None);
                let saved = self.prop_hyps.clone();
                self.prop_hyps.retain(|h| {
                    !carried.contains(h)
                        && h != head
                        && h != tail
                        && !ihs.iter().any(|ih| &ih.name == h)
                });
                let rendered = (|| -> Result<(String, String, String), String> {
                    let base = self.proof(nil, &at_case(&term::nil())?)?;
                    let in_cell = at_case(&cell)?;
                    let mut haves = String::new();
                    for (ih, (name, e)) in ihs.iter().zip(&stated) {
                        let mut app = all.clone();
                        for t in &ih.at {
                            app.push_str(&format!(" ({})", self.expr(t)));
                        }
                        for p in &ih.carry {
                            app.push_str(&format!(" {}", self.proof(p, &in_cell)?));
                        }
                        haves.push_str(&format!(
                            "have {} : {} := ({app}); ",
                            self.hyp_name(name),
                            self.eqn(e)
                        ));
                    }
                    let mut scope = in_cell;
                    scope.extend(stated.iter().cloned());
                    let step = self.proof(cons, &scope)?;
                    Ok((base, haves, step))
                })();
                self.prop_hyps = saved;
                let (base, haves, step) = rendered?;
                let mut motive = String::new();
                if !gs.is_empty() {
                    motive.push_str(&format!("∀ {}, ", gs.join(" ")));
                }
                for (_, e) in &held {
                    motive.push_str(&format!("{} → ", self.eqn(e)));
                }
                motive.push_str(&self.eqn(&claim));
                let bound: Vec<String> = gs.iter().chain(&hs).cloned().collect();
                let bound = if bound.is_empty() {
                    String::new()
                } else {
                    format!("fun {} => ", bound.join(" "))
                };
                format!(
                    "(List.rec (motive := fun {v} => {motive}) ({bound}{base}) (fun {} {} {all} => {bound}{haves}{step}) {}{}{})",
                    lean(head),
                    lean(tail),
                    self.expr(on),
                    gs.iter().map(|g| format!(" {g}")).collect::<String>(),
                    outer.iter().map(|p| format!(" {p}")).collect::<String>(),
                    v = lean(var),
                )
            }
            Proof::InductLength {
                structural,
                var,
                lhs,
                rhs,
                carried,
                general,
                bound,
                bound_hyp,
                ih,
                body,
            } => self.induct_on_length(
                *structural,
                var,
                lhs,
                rhs,
                carried,
                general,
                bound,
                bound_hyp,
                ih,
                body,
                &eq,
                hyps,
            )?,
            // Each decided comparison becomes a Prop fact and Lean's core
            // decision procedure for linear integer arithmetic closes the
            // goal from them alone; the kernel written in Aver checks the
            // weights instead.
            Proof::Linear {
                goal,
                value,
                hyps: names,
                ..
            } => {
                let mut facts = String::new();
                for (i, n) in names.iter().enumerate() {
                    let (_, e) = hyps
                        .iter()
                        .rev()
                        .find(|(h, _)| h == n)
                        .ok_or("linear: no such hypothesis")?;
                    let proof = self.proof(&Proof::Hyp(n.clone()), hyps)?;
                    let fact = match term::bool_value(&e.rhs) {
                        Some(true) => format!("of_decide_eq_true {proof}"),
                        _ => format!("of_decide_eq_false {proof}"),
                    };
                    facts.push_str(&format!("have steps_fact{i} := {fact}; "));
                }
                // The comparison as the Prop `omega` proves. The kernel
                // written in Aver reads each product of givens as one atom
                // after normalising; `omega` does not multiply out, so a
                // product of givens goes to `grind`, which normalises the
                // ring first.
                let prop = one_line(&emit_expr(&self.binding_reads(goal), self.ctx));
                let close = "first | omega | grind";
                if *value {
                    format!("decide_eq_true (show {prop} from by {facts}{close})")
                } else {
                    format!("decide_eq_false (show ¬ ({prop}) from by {facts}{close})")
                }
            }
            // A linear identity (no product of two atoms) goes to `omega`,
            // which reads every other subterm as an atom and closes it with
            // `propext` and `Quot.sound` alone. Otherwise both sides read as
            // `Lean.Grind.CommRing.Expr` over one list of atoms; the
            // normaliser Lean's core proves sound (`CommRing.norm_int`) maps
            // both to one polynomial, which the kernel checks by evaluation.
            // That soundness lemma also depends on `Classical.choice`, so it
            // is kept for the products `omega` cannot multiply out.
            Proof::Ring { lhs, rhs } if ring_degree(lhs) <= 1 && ring_degree(rhs) <= 1 => {
                "by omega".to_string()
            }
            Proof::Ring { lhs, rhs } => {
                let mut atoms: Vec<Term> = Vec::new();
                let el = reify(lhs, &mut atoms);
                let er = reify(rhs, &mut atoms);
                let rendered: Vec<String> = atoms.iter().map(|a| self.expr(a)).collect();
                let ctx = rarray(&rendered);
                format!(
                    "((Lean.Grind.CommRing.norm_int {ctx} {el} (Lean.Grind.CommRing.Expr.toPoly_k {er}) rfl).trans (Lean.Grind.CommRing.norm_int {ctx} {er} (Lean.Grind.CommRing.Expr.toPoly_k {er}) rfl).symm)"
                )
            }
            // A cut: a term-mode `have` of the Bool equation, in scope for
            // the rest.
            Proof::Have {
                name,
                fact,
                proof: inner,
                body,
            } => {
                let stated = Eqn::new(fact.clone(), term::boolean(true));
                let pf = self.proof(inner, hyps)?;
                let mut scoped = hyps.clone();
                scoped.push((name.clone(), stated.clone()));
                let pb = self.proof(body, &scoped)?;
                // A fact that is a hypothesis already in scope is that
                // hypothesis: writing its type again would elaborate a
                // `match` in it afresh, generalised over the hypotheses
                // that mention its subject, which no longer fits.
                if let Proof::Hyp(h) = inner.as_ref()
                    && !self.prop_hyps.contains(h)
                {
                    return Ok(format!(
                        "(show {} from (have {} := {}; {pb}))",
                        self.eqn(&eq),
                        self.hyp_name(name),
                        self.hyp_name(h)
                    ));
                }
                format!(
                    "(have {} : {} := {pf}; {pb})",
                    self.hyp_name(name),
                    self.eqn(&stated)
                )
            }
            // `true = false` (or the other way round) is refuted by `decide`.
            Proof::Absurd { contradiction, .. } => {
                format!("absurd {} (by decide)", self.proof(contradiction, hyps)?)
            }
            // A term-mode `match` on the given, one arm per value, with
            // every hypothesis that mentions the given matched alongside
            // so it is read at that value. A missing or wrong case is an
            // elaboration error of the step term, which then falls back to
            // the portfolio.
            Proof::Enum { var, cases, .. } => {
                let (_, ty) = self
                    .script
                    .obligation
                    .finite
                    .iter()
                    .chain(self.local_finite.iter().rev())
                    .find(|(n, _)| n == var)
                    .cloned()
                    .ok_or_else(|| format!("enum: {var} is not of finite type"))?;
                let dependent = self.dependent_hyps(var, hyps);
                let mut discriminants = vec![super::syntax::aver_name_to_lean(var)];
                discriminants.extend(dependent.iter().cloned());
                let mut s = format!("(match {} with", discriminants.join(", "));
                let patterns = self.match_patterns(&ty);
                for ((value, pattern), case) in ty.values().iter().zip(patterns).zip(cases) {
                    let scoped = hyps_at(hyps, &[(var.clone(), value.clone())])?;
                    let mut heads = vec![pattern];
                    heads.extend(dependent.iter().cloned());
                    s.push_str(&format!(
                        " | {} => {}",
                        heads.join(", "),
                        self.proof(case, &scoped)?
                    ));
                }
                s.push(')');
                s
            }
            // The same term-mode `match`, on the list variable: `[]` and
            // `head :: tail`, with every hypothesis that mentions it matched
            // alongside.
            Proof::ListCases {
                var,
                nil,
                head,
                tail,
                cons,
                ..
            } => {
                let lean = super::syntax::aver_name_to_lean;
                let dependent = self.dependent_hyps(var, hyps);
                let cell =
                    term::builtin("List.prepend", vec![term::var(head), term::var(tail)], None);
                let on_nil = self.proof(nil, &hyps_at(hyps, &[(var.clone(), term::nil())])?)?;
                let on_cons = self.proof(cons, &hyps_at(hyps, &[(var.clone(), cell)])?)?;
                let rest: String = dependent.iter().map(|d| format!(", {d}")).collect();
                // Each alternative on a line of its own, at one column: Lean
                // takes an alternative left of the first one as not this
                // `match`'s, and a case that writes a `match` of its own
                // ends on a later line, further left.
                format!(
                    "(match {}{rest} with\n    | []{rest} => {on_nil}\n    | {} :: {}{rest} => {on_cons})",
                    lean(var),
                    lean(head),
                    lean(tail)
                )
            }
        };
        if says_itself {
            return Ok(format!("({body})"));
        }
        Ok(format!("(show {} from {body})", self.eqn(&eq)))
    }

    /// The Lean names of the hypotheses in scope that mention `var`, each
    /// once: what a `match` on `var` matches alongside it.
    fn dependent_hyps(&self, var: &str, hyps: &Hyps) -> Vec<String> {
        hyps.iter()
            .filter(|(_, e)| {
                let mut fv = Vec::new();
                term::free_vars(&e.lhs, &mut fv);
                term::free_vars(&e.rhs, &mut fv);
                fv.iter().any(|v| v == var)
            })
            .map(|(n, _)| self.hyp_name(n))
            .fold(Vec::new(), |mut acc, n| {
                if !acc.contains(&n) {
                    acc.push(n);
                }
                acc
            })
    }

    /// One Lean pattern per value of a finite type, in the order
    /// [`crate::ir::proof_steps::Finite::values`] lists the values.
    fn match_patterns(&self, ty: &crate::ir::proof_steps::Finite) -> Vec<String> {
        use crate::ir::proof_steps::Finite;
        let product = |parts: Vec<Vec<String>>| -> Vec<Vec<String>> {
            parts.into_iter().fold(vec![Vec::new()], |acc, part| {
                acc.iter()
                    .flat_map(|prefix| {
                        part.iter().map(move |p| {
                            let mut next = prefix.clone();
                            next.push(p.clone());
                            next
                        })
                    })
                    .collect()
            })
        };
        match ty {
            Finite::Bool => vec!["false".into(), "true".into()],
            Finite::Sum(_) => ty.values().iter().map(|v| emit_expr(v, self.ctx)).collect(),
            Finite::Record { fields, .. } => {
                product(fields.iter().map(|(_, f)| self.match_patterns(f)).collect())
                    .into_iter()
                    .map(|ps| format!("⟨{}⟩", ps.join(", ")))
                    .collect()
            }
            Finite::Tuple(parts) => product(parts.iter().map(|f| self.match_patterns(f)).collect())
                .into_iter()
                .map(|ps| format!("({})", ps.join(", ")))
                .collect(),
        }
    }

    /// A local `have __aver_unfold_<n> : ∀ (x…) (y…) [h], f x… = arm`,
    /// proved once inside the step branch: if Lean cannot prove it, only
    /// that branch fails and the law falls back to its portfolio.
    ///
    /// A catch-all arm holds only for values the earlier arms exclude, so
    /// its lemma is stated for the one value the step chose (its free
    /// variables quantified), and an earlier literal arm `k` the value does
    /// not exclude by its shape is ruled out by a premise `(value == k) =
    /// false`; the returned terms are what the step passes after the
    /// arguments, and the equations those premises state at the value.
    fn unfold_lemma(
        &mut self,
        fn_id: FnId,
        arm: u32,
        chosen: &[Term],
    ) -> Result<(String, Vec<Term>, Vec<Eqn>), String> {
        let catch_all = self
            .script
            .def(fn_id)
            .and_then(|d| match &d.body.node {
                ResolvedExpr::Match { arms, .. } if arm > 0 => arms
                    .get(arm as usize - 1)
                    .map(|a| crate::ir::proof_steps::claim::is_catch_all(&a.pattern)),
                _ => None,
            })
            .unwrap_or(false);
        let (value_key, extra) = match (catch_all, chosen) {
            (true, [v]) => {
                let mut fv = Vec::new();
                term::free_vars(v, &mut fv);
                (
                    self.expr(v),
                    fv.iter().map(|n| term::var(n)).collect::<Vec<_>>(),
                )
            }
            (true, _) => return Err("unfold: a catch-all arm takes its value".into()),
            (false, _) => (String::new(), chosen.to_vec()),
        };
        // The earlier literal arms the chosen value does not exclude.
        let ruled: Vec<Term> = match (
            catch_all,
            chosen,
            self.script.def(fn_id).map(|d| &d.body.node),
        ) {
            (true, [v], Some(ResolvedExpr::Match { arms, .. })) => arms[..arm as usize - 1]
                .iter()
                .filter(|a| !crate::ir::proof_steps::claim::excludes(&a.pattern, v))
                .map(|a| match &a.pattern {
                    ResolvedPattern::Literal(l) => {
                        let k = Spanned::bare(ResolvedExpr::Literal(l.clone()));
                        if let Some(ty) = v.ty() {
                            k.set_ty(ty.clone());
                        }
                        Ok(k)
                    }
                    _ => Err("unfold: an earlier arm can also match".to_string()),
                })
                .collect::<Result<_, _>>()?,
            _ => Vec::new(),
        };
        let unequal: Vec<Eqn> = match chosen {
            [v] => ruled
                .iter()
                .map(|k| crate::ir::proof_steps::unequal(v, k))
                .collect(),
            _ => Vec::new(),
        };
        if let Some(name) = self.unfolds.get(&(fn_id, arm, value_key.clone())) {
            return Ok((name.clone(), extra, unequal));
        }
        // The lemma's `match`es are stated without generalising: a `match`
        // on a pattern variable of the arm (`y0`) would otherwise take the
        // premise `h`, which mentions it, along, and no longer be the
        // definition's.
        let ctx = self.ctx;
        let _fixed = FixedMatches::new(&ctx.lean_match_fixed);
        let def = self
            .script
            .def(fn_id)
            .ok_or_else(|| "unfold: no definition".to_string())?;
        let fd = fn_def(self.ctx, fn_id)
            .ok_or_else(|| format!("unfold: {} has no source definition", def.name))?;
        let xs: Vec<Term> = (0..def.params.len())
            .map(|i| term::var(&format!("x{i}")))
            .collect();
        let call = Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(fn_id),
            crate::ast::shared::vec(xs.clone()),
        ));
        let outer = def.outer(&xs)?;
        let mut binders = String::new();
        let mut names: Vec<String> = Vec::new();
        for (i, (_, ty)) in fd.params.iter().enumerate() {
            binders.push_str(&format!(
                " (x{i} : {})",
                super::types::fn_annotation_to_lean(ty, fn_id)
            ));
            names.push(format!("x{i}"));
        }
        let f_name = emit_expr(
            &Spanned::bare(ResolvedExpr::Call(
                ResolvedCallee::Fn(fn_id),
                crate::ast::shared::vec(Vec::new()),
            )),
            self.ctx,
        );
        let name = format!("__aver_unfold_{}", self.unfolds.len());
        // A definition opened because every call shortens a list chooses
        // inside its body: the two sides split apart, and a case where the
        // two choices disagree is closed by its comparisons.
        let shortened = crate::ir::proof_steps::induct::recursion(def, &self.script.defs).is_err()
            && crate::ir::proof_steps::induct::shortens(def, &self.script.defs);
        let same = if shortened {
            SAME_MATCHES_COMPARED
        } else {
            SAME_MATCHES
        };
        let statement;
        let tactic;
        if arm == 0 {
            let body = term::subst(&def.body, &outer)?;
            statement = format!("{} = {}", self.expr(&call), self.expr(&body));
            // Such a definition matches on the list it shortens with the
            // equation the termination proof reads (`match h : xs with`),
            // which the statement's `match` does not name: once the list
            // is `[]` or a cell, both reduce to the same arm. Splitting
            // the two sides' `match`es apart instead takes a case per pair
            // of arms, which runs out of heartbeats on a parser's body.
            tactic = match shortened
                .then(|| crate::ir::proof_steps::induct::shortened_place(def, &self.script.defs))
                .flatten()
            {
                Some(j) => format!("first | rfl | (cases x{j} <;> rfl) | {same}"),
                None => format!("first | rfl | {same}"),
            };
        } else {
            let ResolvedExpr::Match { subject, arms } = &def.body.node else {
                return Err("unfold: not a match".into());
            };
            let pat = &arms[arm as usize - 1].pattern;
            let n = if catch_all {
                extra.len()
            } else {
                term::pattern_parts(pat).len()
            };
            let ys: Vec<Term> = (0..n).map(|i| term::var(&format!("y{i}"))).collect();
            for i in 0..n {
                binders.push_str(&format!(" (y{i} : _)"));
                names.push(format!("y{i}"));
            }
            // A catch-all arm's value, with its free variables renamed to
            // the lemma's own binders.
            let value = match (catch_all, chosen) {
                (true, [v]) => {
                    let rename: Vec<(String, Term)> = extra
                        .iter()
                        .zip(&ys)
                        .map(|(x, y)| match &x.node {
                            ResolvedExpr::Ident(n) => (n.clone(), y.clone()),
                            _ => unreachable!("free variables are names"),
                        })
                        .collect();
                    Some(term::subst(v, &rename)?)
                }
                _ => None,
            };
            let selected = match &value {
                Some(v) => vec![v.clone()],
                None => ys.clone(),
            };
            let (premise, body) = arm_equation(subject, arms, arm, &outer, &selected)?;
            binders.push_str(&format!(" (h : {})", self.eqn(&premise)));
            names.push("h".to_string());
            if let Some(v) = &value {
                for (i, k) in ruled.iter().enumerate() {
                    let e = crate::ir::proof_steps::unequal(v, k);
                    binders.push_str(&format!(" (h_ne{i} : {})", self.eqn(&e)));
                    names.push(format!("h_ne{i}"));
                }
            }
            statement = format!("{} = {}", self.expr(&call), self.expr(&body));
            let subject = term::subst(subject, &outer)?;
            // A nested match can carry the outer match's named equation in
            // the definition, while the step's body has no such binder.
            // At a constructor of its subject both matches reduce to the
            // same arm. Split that subject before comparing all matches:
            // `simp_all` can otherwise loop on the dependent equations.
            let same = match &body.node {
                ResolvedExpr::Match { subject, .. } if matches!(&subject.node, ResolvedExpr::Ident(n) if names.contains(n)) =>
                {
                    format!("(first | (cases {} <;> rfl) | {same})", self.expr(subject))
                }
                _ => same.to_string(),
            };
            // A catch-all chosen for a Bool is the branch of that literal.
            let as_literal;
            let pat = match value.as_ref().and_then(term::bool_value) {
                Some(b) => {
                    as_literal = ResolvedPattern::Literal(crate::ast::Literal::Bool(b));
                    &as_literal
                }
                None => pat,
            };
            // A Bool arm that is itself a match on a parameter (a recursion
            // behind a guard, `match hasParam(l)` then `true -> match l`):
            // the definition names that match's equation for its
            // termination (`match h_N : l`), the statement does not, so
            // `ite_eq_left` does not fit. The `if` is split; the other branch
            // contradicts the premise, and the two matches agree arm by arm:
            // by `rfl` where they are written alike, else at the constructor
            // the definition's arm names, and under its last `_`, which the
            // statement writes as the one constructor left, by the
            // statement's own arms.
            let guarded = ruled.is_empty()
                && crate::ir::proof_steps::induct::guarded_recursion(def, &self.script.defs)
                && matches!(pat, ResolvedPattern::Literal(crate::ast::Literal::Bool(_)))
                && matches!(arms[arm as usize - 1].body.node, ResolvedExpr::Match { .. });
            // A match the statement writes out is elaborated apart from the
            // definition's, so the two need not be equal by `rfl` alone.
            tactic = match arm_tactic(pat, &subject, "h")?.as_str() {
                _ if guarded => {
                    "split <;> first | (split <;> rfl) | (split <;> first | rfl | (subst_vars; rfl) | (split <;> first | rfl | contradiction | simp_all)) | contradiction | simp_all".to_string()
                }
                // Each earlier literal arm is refuted by its premise:
                // `contradiction` reads `(253 == 253) = false` as false by
                // evaluation, while `simp_all` rewrites it with lemmas that
                // depend on `Classical.choice`, so it only comes after.
                _ if !ruled.is_empty() => {
                    "rw [h]; split <;> first | contradiction | simp_all".to_string()
                }
                "(try subst h); rfl" => {
                    format!("(try subst h); first | rfl | {same}")
                }
                "rw [h]; try rfl" => format!("rw [h]; all_goals first | rfl | {same}"),
                other => other.to_string(),
            };
        }
        let joint_equation = super::joint::equation_name(ctx, fn_id);
        let unfold = if let Some(equation) = joint_equation {
            let script = super::joint::member_script(ctx, fn_id).expect("joint member");
            let spec = script
                .shrinks
                .iter()
                .find(|h| h.fn_id == fn_id)
                .expect("contract");
            let substitutions: Vec<_> = spec
                .params
                .iter()
                .cloned()
                .zip(xs.iter().cloned())
                .collect();
            let guard = match &spec.guard {
                Some(g) => format!("{} = true", self.expr(&term::subst(g, &substitutions)?)),
                None => "True".into(),
            };
            binders.push_str(&format!(" (h_joint : {guard})"));
            names.push("h_joint".into());
            let args = (0..xs.len())
                .map(|i| format!("x{i}"))
                .collect::<Vec<_>>()
                .join(" ");
            format!("rw [{equation} {args} h_joint]")
        } else {
            format!("unfold {f_name}")
        };
        let intro = if names.is_empty() {
            String::new()
        } else {
            format!("intro {}; ", names.join(" "))
        };
        let quantified = if binders.is_empty() {
            statement
        } else {
            format!("∀{binders}, {statement}")
        };
        // The local bindings of the body are `have`s in Lean, which the
        // premise of an arm about a subject that reads one cannot rewrite
        // under: they are substituted first.
        let tactic = if arm == 0 || def.lets.is_empty() {
            tactic
        } else {
            format!("(try dsimp only); {tactic}")
        };
        // Only the left side is opened: the right side of an arm of a
        // recursive function calls the function again. `conv` may close the
        // goal itself, hence `all_goals`.
        self.support.push(format!(
            "have {name} : {quantified} := (by {intro}(conv => lhs; {unfold}); all_goals ({tactic}))"
        ));
        self.unfolds.insert((fn_id, arm, value_key), name.clone());
        Ok((name, extra, unequal))
    }
}

/// The tactic that selects a known arm of the unfolded body, given
/// `h : subject = pattern`.
/// Every `match` emitted while this lives is stated with `(generalizing :=
/// false)`; the setting before it comes back when it is dropped.
struct FixedMatches<'c> {
    cell: &'c std::cell::Cell<bool>,
    previous: bool,
}

impl<'c> FixedMatches<'c> {
    fn new(cell: &'c std::cell::Cell<bool>) -> Self {
        let previous = cell.replace(true);
        FixedMatches { cell, previous }
    }
}

impl Drop for FixedMatches<'_> {
    fn drop(&mut self) {
        self.cell.set(self.previous);
    }
}

fn arm_tactic(pat: &ResolvedPattern, subject: &Term, h: &str) -> Result<String, String> {
    Ok(match pat {
        ResolvedPattern::Literal(crate::ast::Literal::Bool(v)) => {
            let positive = *v;
            let evidence = if is_prop_comparison(subject) {
                if positive {
                    format!("(of_decide_eq_true {h})")
                } else {
                    format!("(of_decide_eq_false {h})")
                }
            } else if positive {
                h.to_string()
            } else {
                // A connective as subject (`Bool.and(a, b == false)`)
                // normalises differently in `h` and in the goal.
                format!("(by first | (simp [{h}]; done) | simp_all)")
            };
            if positive {
                format!("exact ite_eq_left {evidence}")
            } else {
                format!("exact ite_eq_right {evidence}")
            }
        }
        // A variable subject is replaced outright; otherwise rewrite it.
        // Either way the selected arm is then a definitional reduction.
        // A pattern that only names the subject leaves `h : x = x`, which
        // `subst` does not take.
        _ if matches!(subject.node, ResolvedExpr::Ident(_)) => format!("(try subst {h}); rfl"),
        _ => format!("rw [{h}]; try rfl"),
    })
}

fn fn_def(ctx: &CodegenContext, id: FnId) -> Option<&crate::ast::FnDef> {
    let key = &ctx.symbol_table.fn_entry(id).key;
    match key.scope_str() {
        Some(prefix) => ctx
            .modules
            .iter()
            .find(|m| m.prefix == prefix)?
            .fn_defs
            .iter()
            .find(|f| f.name == key.name),
        None => ctx.items.iter().find_map(|item| match item {
            crate::ast::TopLevel::FnDef(f) if f.name == key.name => Some(f),
            _ => None,
        }),
    }
}

fn same_file_blocks(ctx: &CodegenContext) -> Vec<&crate::ast::VerifyBlock> {
    match ctx.active_module_scope().as_deref() {
        Some(prefix) => ctx
            .modules
            .iter()
            .find(|m| m.prefix == prefix)
            .map(|m| m.verify_blocks.iter().collect())
            .unwrap_or_default(),
        None => ctx
            .items
            .iter()
            .filter_map(|item| match item {
                crate::ast::TopLevel::Verify(vb) => Some(&**vb),
                _ => None,
            })
            .collect(),
    }
}

/// The Lean theorem a law key names, as `dependencies` in the reason
/// emitter finds it.
/// Each builtin fact `body` cites, as one theorem over every element type,
/// stated from the fact's own terms and proved by its steps.
pub(crate) fn render_cited_facts(body: &str, ctx: &CodegenContext) -> Result<String, String> {
    let all = crate::ir::proof_steps::facts::all();
    // The cited facts and every fact their proofs cite.
    let mut needed: Vec<String> = all
        .iter()
        .filter(|f| body.contains(&fact_theorem(f)))
        .map(|f| f.key.to_string())
        .collect();
    for fact in all.iter().rev() {
        if needed.iter().any(|k| k == fact.key) {
            for l in &fact.script.laws {
                if !needed.contains(&l.key) {
                    needed.push(l.key.clone());
                }
            }
        }
    }
    let mut out = Vec::new();
    // The facts whose proofs read `==` as equality, themselves or through a
    // fact they cite: those need it lawful.
    let mut lawful: Vec<&str> = Vec::new();
    for fact in &all {
        if !needed.iter().any(|k| k == fact.key) {
            continue;
        }
        let script = &fact.script;
        let laws = script
            .laws
            .iter()
            .filter_map(|l| {
                let cited = crate::ir::proof_steps::facts::named(&l.key)?;
                Some((l.key.clone(), fact_theorem(&cited)))
            })
            .collect();
        // A fact about the characters of a text has no element type to be
        // stated for.
        let over_texts = fact
            .sorts
            .iter()
            .any(|(_, s)| *s == crate::ir::proof_steps::facts::Sort::TextList);
        let mut r = Renderer {
            script,
            ctx,
            laws,
            raw_laws: Default::default(),
            unfolds: BTreeMap::new(),
            support: Vec::new(),
            generic: !over_texts,
            prop_hyps: Vec::new(),
            state_next: true,
            local_laws: Vec::new(),
            local_finite: Vec::new(),
        };
        let ob = &script.obligation;
        let statement = r.eqn(&Eqn::new(ob.lhs.clone(), ob.rhs.clone()));
        let mut hyps = Hyps::new();
        let mut when = String::new();
        if let Some(p) = &ob.premise {
            // Stated as a law states its `when`: a bare comparison as a
            // Prop, anything else as a Bool.
            let stated = if is_prop_comparison(p) {
                format!("({})", emit_expr(&over_alpha(p), ctx))
            } else {
                r.expr(p)
            };
            when = format!(" (h_when : {stated} = true)");
            hyps.push(("when".into(), Eqn::new(p.clone(), term::boolean(true))));
            if is_prop_comparison(p) {
                r.prop_hyps.push("when".into());
            }
        }
        let term = r.proof(&script.proof, &hyps)?;
        if !r.support.is_empty() {
            return Err(format!("fact {}: a fact opens no definition", fact.key));
        }
        use crate::ir::proof_steps::facts::Sort;
        // Every element, key and value type: a key with the equality and
        // order the map model reads, never a fallback instance.
        let over_maps = fact
            .sorts
            .iter()
            .any(|(_, s)| matches!(s, Sort::Map | Sort::Key | Sort::Value));
        // A list `List.contains` reads compares with the element type's
        // `==`, which is all its rules need in Lean; a proof that reads a
        // true `==` as equality needs it lawful.
        let compared = fact
            .sorts
            .iter()
            .any(|(_, s)| matches!(s, Sort::EqList | Sort::EqElem));
        let reads_equality = ["AverSteps.eq_of_beq", "AverSteps.beq_symm"]
            .iter()
            .any(|lemma| term.contains(lemma))
            || script.laws.iter().any(|l| lawful.contains(&l.key.as_str()));
        if reads_equality {
            lawful.push(fact.key);
        }
        let types = if over_texts {
            String::new()
        } else if over_maps {
            "{α β : Type} [DecidableEq α] [AverKeyOrder α] [BEq α] [LawfulBEq α]".to_string()
        } else if compared && reads_equality {
            "{α : Type} [BEq α] [LawfulBEq α]".to_string()
        } else if compared {
            "{α : Type} [BEq α]".to_string()
        } else {
            "{α : Type}".to_string()
        };
        let binders: Vec<String> = fact
            .sorts
            .iter()
            .map(|(g, s)| {
                let ty = match s {
                    Sort::List | Sort::EqList => "List α",
                    Sort::Map => "List (α × β)",
                    Sort::Key | Sort::Elem | Sort::EqElem => "α",
                    Sort::Value => "β",
                    Sort::Vector => "Array α",
                    Sort::Int => "Int",
                    Sort::TextList => "List String",
                };
                format!("({} : {ty})", super::syntax::aver_name_to_lean(g))
            })
            .collect();
        out.push(format!(
            "set_option autoImplicit false in\ntheorem {} {types} {}{when} :\n    {statement} :=\n  {term}",
            fact_theorem(fact),
            binders.join(" ")
        ));
    }
    Ok(out.join("\n\n"))
}

/// The Lean theorem a builtin fact is stated as, in `AverCommon`.
pub(crate) fn fact_theorem(fact: &crate::ir::proof_steps::facts::Fact) -> String {
    format!("AverFacts.{}", fact.lean)
}

fn law_theorem(key: &str, ctx: &CodegenContext) -> Option<String> {
    if let Some(fact) = crate::ir::proof_steps::facts::named(key) {
        return Some(fact_theorem(&fact));
    }
    let own = ctx.active_module_scope();
    let local_key = |prefix: Option<&str>, fn_name: &str, law: &str| match prefix {
        Some(p) => format!("{p}.{fn_name}.{law}"),
        None => format!("{fn_name}.{law}"),
    };
    for b in same_file_blocks(ctx) {
        let VerifyKind::Law(l) = &b.kind else {
            continue;
        };
        if key == local_key(own.as_deref(), &b.fn_name, &l.name) {
            return super::toplevel::law_as_lemma_statement(b, l, ctx).map(|(name, _)| name);
        }
    }
    for module in &ctx.modules {
        for block in &module.verify_laws {
            let VerifyKind::Law(l) = &block.kind else {
                continue;
            };
            if key == local_key(Some(&module.prefix), &block.fn_name, &l.name) {
                return ctx.with_module_scope(Some(&module.prefix), || {
                    super::toplevel::law_as_lemma_statement(block, l, ctx)
                        .map(|(name, _)| format!("{}.{}", aver_name_to_lean(&module.prefix), name))
                });
            }
        }
    }
    None
}

/// `t` as a `Lean.Grind.CommRing.Expr`, the way [`crate::ir::proof_steps::ring`]
/// reads it: ring operations on Int, every other subterm an atom.
/// The hypotheses in scope with a variable replaced: what a case of a split
/// on that variable is checked under.
fn hyps_at(hyps: &Hyps, at: &[(String, Term)]) -> Result<Hyps, String> {
    hyps.iter()
        .map(|(n, e)| {
            Ok((
                n.clone(),
                Eqn::new(term::subst(&e.lhs, at)?, term::subst(&e.rhs, at)?),
            ))
        })
        .collect()
}

/// The degree of `t` read the way `reify` reads it: a literal is 0, an
/// atom 1, and a product adds the degrees of its factors.
fn ring_degree(t: &Term) -> u32 {
    use crate::ast::Type;
    if term::int_value(t).is_some() {
        return 0;
    }
    let int_op = !matches!(t.ty(), Some(Type::Str | Type::Float));
    match &t.node {
        ResolvedExpr::BinOp(BinOp::Add | BinOp::Sub, a, b) if int_op => {
            ring_degree(a).max(ring_degree(b))
        }
        ResolvedExpr::BinOp(BinOp::Mul, a, b) if int_op => {
            ring_degree(a).saturating_add(ring_degree(b))
        }
        ResolvedExpr::Neg(a) if int_op => ring_degree(a),
        _ => 1,
    }
}

fn reify(t: &Term, atoms: &mut Vec<Term>) -> String {
    use crate::ast::Type;
    let e = "Lean.Grind.CommRing.Expr";
    if let Some(v) = term::int_value(t) {
        return format!("({e}.num ({v}))");
    }
    let int_op = !matches!(t.ty(), Some(Type::Str | Type::Float));
    match &t.node {
        ResolvedExpr::BinOp(BinOp::Add, a, b) if int_op => {
            format!("({e}.add {} {})", reify(a, atoms), reify(b, atoms))
        }
        ResolvedExpr::BinOp(BinOp::Sub, a, b) if int_op => {
            format!("({e}.sub {} {})", reify(a, atoms), reify(b, atoms))
        }
        ResolvedExpr::BinOp(BinOp::Mul, a, b) if int_op => {
            format!("({e}.mul {} {})", reify(a, atoms), reify(b, atoms))
        }
        ResolvedExpr::Neg(a) if int_op => format!("({e}.neg {})", reify(a, atoms)),
        _ => {
            let c = term::canon(t);
            let i = match atoms.iter().position(|x| *x == c) {
                Some(i) => i,
                None => {
                    atoms.push(c);
                    atoms.len() - 1
                }
            };
            format!("({e}.var {i})")
        }
    }
}

/// A `Lean.RArray` of the rendered atoms, index `i` at position `i`.
fn rarray(items: &[String]) -> String {
    fn build(items: &[String], from: usize) -> String {
        match items.len() {
            0 => "(Lean.RArray.leaf (0 : Int))".to_string(),
            1 => format!("(Lean.RArray.leaf {})", items[0]),
            n => {
                let mid = n / 2;
                format!(
                    "(Lean.RArray.branch {} {} {})",
                    from + mid,
                    build(&items[..mid], from),
                    build(&items[mid..], from + mid)
                )
            }
        }
    }
    build(items, 0)
}

/// Whether `t` builds or reads the inside of a refined record, which Lean
/// models as a `Subtype` the step terms cannot spell.
fn touches_refinement(t: &Term, ctx: &CodegenContext) -> bool {
    let refined = ctx.proof_ir.refined_types.values();
    let here = match &t.node {
        ResolvedExpr::RecordCreate { type_name, .. }
        | ResolvedExpr::RecordUpdate { type_name, .. } => {
            crate::codegen::common::find_refined_type(ctx, type_name).is_some()
        }
        // A field named as some refined type's carrier, unless the record
        // read is known to be of a type that is not refined.
        ResolvedExpr::Attr(obj, field) => {
            refined.clone().any(|d| d.carrier_field == *field)
                && !obj.ty().is_some_and(|ty| {
                    crate::types::checker::type_is_fully_concrete(ty)
                        && crate::codegen::common::find_refined_type_for_named(ctx, ty).is_none()
                })
        }
        _ => false,
    };
    if here {
        return true;
    }
    if let ResolvedExpr::Match { arms, .. } = &t.node
        && arms.iter().any(|a| touches_refinement(&a.body, ctx))
    {
        return true;
    }
    term::children(t)
        .into_iter()
        .any(|c| touches_refinement(c, ctx))
}

/// The proof of cited law `l`'s own `when` inside `premise`, the proof of
/// everything a script has the law assume: first a line for each given of
/// a refined type, which the law's Lean theorem states by the given's type
/// instead. The producers put the conjunction together one level at a
/// time (`Bool.and(a, b)` is `Bool.and(true, b)`, which is `b`, which is
/// `true`), so the rest is the last step of each level.
fn own_when_proof<'p>(
    premise: Option<&'p Proof>,
    l: &crate::ir::proof_steps::LawRef,
) -> Result<Option<&'p Proof>, String> {
    let other = || format!("what {} assumes is not proved line by line", l.key);
    let mut at = premise.ok_or_else(other)?;
    for k in 0..l.refined.len() {
        if k + 1 == l.refined.len() && l.when().is_none() {
            return Ok(None);
        }
        match at {
            Proof::Trans { terms, steps }
                if terms.len() == 4
                    && steps.len() == 3
                    && matches!(
                        steps[1],
                        Proof::Rule {
                            rule: WallRule::AndTrueL,
                            ..
                        }
                    ) =>
            {
                at = &steps[2]
            }
            _ => return Err(other()),
        }
    }
    Ok(Some(at))
}

/// `script` as its law's Lean theorem states the claim: under the law's
/// own `when` alone. A script also assumes what the refined type of each
/// given holds of it, and its proof cuts the `when` out of that premise
/// first; the theorem states those givens by types that carry the proof.
/// A proof that reads such a line is not rendered (the law keeps its
/// tactics), nor is one a plan wrote, which reads the premise as a whole.
fn under_own_when(script: &Script) -> Result<Script, String> {
    let ob = &script.obligation;
    if script.plan.is_some() {
        return Err("a plan proved the law under what its givens' refined types hold".into());
    }
    let when = ob.when().cloned();
    let mut proof = &script.proof;
    if let Proof::Have {
        name, fact, body, ..
    } = proof
    {
        if name.starts_with("refined") {
            return Err("the proof reads what the refined type of a given holds".into());
        }
        if name == "when" && Some(fact) == when.as_ref() {
            proof = body;
        }
    }
    let mut part = script.clone();
    part.obligation.premise = when;
    part.obligation.refined = Vec::new();
    part.proof = proof.clone();
    Ok(part)
}

/// Render `script` as a term for its law's theorem, after `intro` of the
/// givens (and `h_when`).
pub(crate) fn render(script: &Script, ctx: &CodegenContext) -> Result<Rendered, String> {
    render_with(script, &[], ctx)
}

/// One cut of a law's script: a reason `because<k>` (with `k` from 1),
/// or another cut in scope from where it stands on (a `when` line, an
/// opened hypothesis).
enum Cut<'a> {
    Reason(usize, &'a Term, &'a Proof),
    Other(&'a String, &'a Term, &'a Proof),
}

/// The cuts of a law's script in scope order, and the proof of the claim
/// under all of them.
fn reason_chain(p: &Proof) -> (Vec<Cut<'_>>, &Proof) {
    let mut cuts = Vec::new();
    let mut reasons = 0;
    let mut at = p;
    while let Proof::Have {
        name,
        fact,
        proof,
        body,
    } = at
    {
        if *name == format!("because{}", reasons + 1) {
            reasons += 1;
            cuts.push(Cut::Reason(reasons, fact, proof.as_ref()));
        } else {
            cuts.push(Cut::Other(name, fact, proof.as_ref()));
        }
        at = body;
    }
    (cuts, at)
}

/// Render the part of a law's script that proves one obligation of its
/// `because` chain, the way the Lean export states it: `index < n` is
/// `because<index+1>` and `index == n` the implication, after `intro` of
/// the givens, `h_reason0 … h_reason<index-1>` and `h_when`. The earlier
/// reasons are those hypotheses, not their proofs; the other cuts before
/// the obligation keep their proofs.
pub(crate) fn render_reason(
    script: &Script,
    index: usize,
    ctx: &CodegenContext,
) -> Result<Rendered, String> {
    let (cuts, claim_proof) = reason_chain(&script.proof);
    let reasons: Vec<&Term> = cuts
        .iter()
        .filter_map(|c| match c {
            Cut::Reason(_, fact, _) => Some(*fact),
            Cut::Other(..) => None,
        })
        .collect();
    if index > reasons.len() {
        return Err(format!(
            "the script proves {} reasons, not {}",
            reasons.len(),
            index
        ));
    }
    // The cuts before the obligation, and what it proves under them.
    let mut before = Vec::new();
    let mut proof = claim_proof.clone();
    for c in &cuts {
        match c {
            Cut::Reason(k, _, p) if *k == index + 1 => {
                proof = (*p).clone();
                break;
            }
            c => before.push(c),
        }
    }
    for c in before.into_iter().rev() {
        proof = match c {
            Cut::Reason(k, fact, _) => Proof::Have {
                name: format!("because{k}"),
                fact: (*fact).clone(),
                proof: Box::new(Proof::Hyp(format!("h_reason{}", k - 1))),
                body: Box::new(proof),
            },
            Cut::Other(name, fact, p) => Proof::Have {
                name: (*name).clone(),
                fact: (*fact).clone(),
                proof: Box::new((*p).clone()),
                body: Box::new(proof),
            },
        };
    }
    let mut part = script.clone();
    if index < reasons.len() {
        part.obligation.lhs = reasons[index].clone();
        part.obligation.rhs = term::boolean(true);
    }
    part.proof = proof;
    let earlier: Vec<(String, Term)> = (0..index)
        .map(|k| (format!("h_reason{k}"), reasons[k].clone()))
        .collect();
    render_with(&part, &earlier, ctx)
}

/// Render the script of one obligation of a `because` chain
/// ([`crate::ir::ObligationSteps`]) for its Lean theorem, after `intro` of
/// the givens, `h_reason0 … h_reason<index-1>` and `h_when`. The script
/// states what it assumes as one premise and takes it apart first; Lean
/// introduces the parts instead, so those cuts are left out.
pub(crate) fn render_obligation(
    script: &Script,
    index: usize,
    ctx: &CodegenContext,
) -> Result<Rendered, String> {
    let mut at = &script.proof;
    let mut guard = None;
    let mut earlier: Vec<(String, Term)> = Vec::new();
    let mut stripped = false;
    while let Proof::Have {
        name, fact, body, ..
    } = at
    {
        if name == "when" {
            guard = Some(fact.clone());
        } else if name.starts_with("h_reason") {
            earlier.push((name.clone(), fact.clone()));
        } else if name.starts_with("refined") {
            // What the refined type of a given holds of it, which the
            // theorem states by the given's type.
            return Err("the proof reads what the refined type of a given holds".into());
        } else {
            break;
        }
        stripped = true;
        at = body;
    }
    if !stripped {
        guard = script.obligation.when().cloned();
    }
    if earlier.len() != index {
        return Err(format!(
            "the obligation assumes {} reasons, not {index}",
            earlier.len()
        ));
    }
    let mut part = script.clone();
    part.obligation.premise = guard;
    part.obligation.refined = Vec::new();
    part.proof = at.clone();
    render_with(&part, &earlier, ctx)
}

/// [`render`], with `introduced` hypotheses (name, Bool term that is
/// `true`) in scope besides `h_when`.
fn render_with(
    script: &Script,
    introduced: &[(String, Term)],
    ctx: &CodegenContext,
) -> Result<Rendered, String> {
    let own;
    let script = if script.obligation.refined.is_empty() {
        script
    } else {
        own = under_own_when(script)?;
        &own
    };
    // Every term of the proof comes from these, by unfolding, rewriting
    // and computing; the Lean model of a refined record is a `Subtype`,
    // which the step terms do not spell, so such a law keeps its tactics.
    // A definition the proof never opens adds no term: a call of it stays
    // a call.
    let ob = &script.obligation;
    let mut sources: Vec<&Term> = vec![&ob.lhs, &ob.rhs];
    sources.extend(ob.premise.iter());
    let opened = script.proof.opened();
    for d in script.defs.iter().filter(|d| opened.contains(&d.fn_id)) {
        sources.push(&d.body);
        sources.extend(d.lets.iter().map(|(_, v)| v));
    }
    sources.extend(script.consts.iter().map(|c| &c.value));
    for l in &script.laws {
        sources.extend([&l.lhs, &l.rhs]);
        sources.extend(l.when());
    }
    if sources.into_iter().any(|t| touches_refinement(t, ctx)) {
        return Err("the proof reads the inside of a refined record".into());
    }
    let mut laws = BTreeMap::new();
    for l in &script.laws {
        if let Some(name) = law_theorem(&l.key, ctx) {
            laws.insert(l.key.clone(), name);
        }
    }
    let mut r = Renderer {
        script,
        ctx,
        laws,
        raw_laws: Default::default(),
        unfolds: BTreeMap::new(),
        support: Vec::new(),
        generic: false,
        prop_hyps: Vec::new(),
        state_next: true,
        local_laws: Vec::new(),
        local_finite: Vec::new(),
    };
    let mut hyps = Hyps::new();
    if let Some(p) = &script.obligation.premise {
        hyps.push(("when".into(), Eqn::new(p.clone(), term::boolean(true))));
        if is_prop_comparison(p) {
            r.prop_hyps.push("when".into());
        }
    }
    for (name, t) in introduced {
        hyps.push((name.clone(), Eqn::new(t.clone(), term::boolean(true))));
        if is_prop_comparison(t) {
            r.prop_hyps.push(name.clone());
        }
    }
    // Every `match` of the proof is stated without generalising. The term
    // stands among hypotheses about the law's names (`h_when`, a reason, a
    // case's premise, an induction hypothesis), and Lean takes each
    // hypothesis that mentions a matched name into the motive of a plain
    // `match`: the term would state another match than the law and the
    // opened definitions do.
    let _fixed = FixedMatches::new(&ctx.lean_match_fixed);
    let term = r.proof(&script.proof, &hyps);
    let term = to_statement(&script.obligation, term?);
    Ok(Rendered {
        support: r.support,
        term,
    })
}

/// A cited law's theorem states a comparison as a Prop; the steps read it
/// as an equation of Bools, every comparison through `decide`. The citation
/// is written once and named, since both directions read it.
fn from_statement(lhs: &Term, rhs: &Term, h: String) -> String {
    let both = match (is_prop_comparison(lhs), is_prop_comparison(rhs)) {
        (false, false) => return h,
        // `decide A = R` from `A = (R = true)`.
        (true, false) => {
            "fun d => Eq.mp h (of_decide_eq_true d), fun r => decide_eq_true (Eq.mpr h r)"
        }
        // `L = decide B` from `(L = true) = B`.
        (false, true) => {
            "fun l => decide_eq_true (Eq.mp h l), fun d => Eq.mpr h (of_decide_eq_true d)"
        }
        // `decide A = decide B` from `A = B`.
        (true, true) => {
            "fun d => decide_eq_true (Eq.mp h (of_decide_eq_true d)), fun d => decide_eq_true (Eq.mpr h (of_decide_eq_true d))"
        }
    };
    format!("(have h := {h}; Bool.eq_iff_iff.mpr ⟨{both}⟩)")
}

/// The step term proves the claim as an equation of Bools, every Int
/// comparison read through `decide`. Lean states a comparison as a Prop, so
/// a claim with a comparison on one side, or on both, is an equation of
/// Props: carry the proof across, written once and named `__aver_steps`, a
/// name no given of the law can have.
fn to_statement(ob: &crate::ir::proof_steps::Obligation, t: String) -> String {
    let both = match (is_prop_comparison(&ob.lhs), is_prop_comparison(&ob.rhs)) {
        (false, false) => return t,
        // `A = (R = true)` from `decide A = R`.
        (true, false) => {
            "fun s => __aver_steps.symm.trans (decide_eq_true s), fun s => of_decide_eq_true (__aver_steps.trans s)"
        }
        // `(L = true) = B` from `L = decide B`.
        (false, true) => {
            "fun s => of_decide_eq_true (__aver_steps.symm.trans s), fun s => __aver_steps.trans (decide_eq_true s)"
        }
        // `A = B` from `decide A = decide B`.
        (true, true) => {
            "fun s => of_decide_eq_true (__aver_steps.symm.trans (decide_eq_true s)), fun s => of_decide_eq_true (__aver_steps.trans (decide_eq_true s))"
        }
    };
    format!("(have __aver_steps := {t}; propext ⟨{both}⟩)")
}

/// Closes `body = body'` where both write the same matches, elaborated
/// apart: split every match and compare the branches. A branch its own
/// premises rule out goes to `contradiction` first, which does not reach
/// for `Classical.choice` as `simp_all` does.
const SAME_MATCHES: &str = "(dsimp only; (repeat' split) <;> first | contradiction | simp_all)";

/// [`SAME_MATCHES`] where a case may also close by its comparisons.
const SAME_MATCHES_COMPARED: &str =
    "(dsimp only; (repeat' split) <;> first | contradiction | (simp_all <;> omega) | simp_all)";

/// The marker a rejected step proof leaves in the build log.
pub(crate) const STEPS_REJECTED_MARKER: &str = "AVER_STEPS_REJECTED:";

/// Wrap a portfolio so the step term is tried first:
/// `first | (intro …; exact <term>) | (trace <rejected>; <portfolio>)`.
pub(crate) fn lead_portfolio(
    rendered: &Rendered,
    intro: &[String],
    label: &str,
    portfolio: crate::codegen::lean::tactic_ir::Tactic,
) -> crate::codegen::lean::tactic_ir::Tactic {
    use crate::codegen::lean::tactic_ir::Tactic;
    let intro_line = if intro.is_empty() {
        String::new()
    } else {
        format!("intro {}; ", intro.join(" "))
    };
    // Leaves may carry a baked-in indent; new leaves take the same one so
    // the rendered block stays aligned.
    let pad = " ".repeat(portfolio.leaf_min_indent().unwrap_or(0));
    Tactic::First(vec![
        Tactic::Leaf(format!("{pad}{intro_line}{}", rendered.tactic())),
        Tactic::Seq(vec![
            Tactic::Leaf(format!("{pad}trace \"{STEPS_REJECTED_MARKER}{label}\"")),
            portfolio,
        ]),
    ])
}

/// One `proof_steps/<law>.steps` file per law with a step proof: the
/// serialised script the Aver replayer checks. A law no producer wrote
/// steps for gets `proof_steps/<law>.refused` instead, with where the
/// producer stopped on its first line and one `hint: …` line per builtin
/// fact that would rewrite a part of it. A law steps closed with advice
/// gets `proof_steps/<law>.advice`, one `hint: …` line each.
pub(crate) fn step_files(ctx: &CodegenContext) -> Vec<(String, String)> {
    let mut out = Vec::new();
    for t in &ctx.proof_ir.law_theorems {
        // Each obligation of a `because` chain that closed, on its own.
        for ob in &t.obligation_steps {
            if let Some(script) = &ob.script
                && let Ok(text) = crate::ir::proof_steps::sexpr::script(script, &ctx.symbol_table)
            {
                out.push((format!("proof_steps/{}.steps", ob.key), text));
            }
        }
        if let Some(script) = t.steps.as_ref() {
            if let Ok(text) = crate::ir::proof_steps::sexpr::script(script, &ctx.symbol_table) {
                out.push((format!("proof_steps/{}.steps", script.obligation.key), text));
            }
            if !t.steps_hints.is_empty() {
                let text: String = t
                    .steps_hints
                    .iter()
                    .map(|hint| format!("hint: {hint}\n"))
                    .collect();
                out.push((
                    format!("proof_steps/{}.advice", script.obligation.key),
                    text,
                ));
            }
            continue;
        }
        let Some(why) = t.steps_refusal.as_ref() else {
            continue;
        };
        let key = crate::ir::proof_steps::sexpr::Names::fn_name(&ctx.symbol_table, t.fn_id);
        let mut text = format!("{why}\n");
        for hint in &t.steps_hints {
            text.push_str(&format!("hint: {hint}\n"));
        }
        out.push((format!("proof_steps/{key}.{}.refused", t.law_name), text));
    }
    out
}

/// A proof that the Int a definition counts toward zero is positive in the
/// arm that recurses, from `g`, the hypothesis that the comparison it
/// matches on (`p <= c`, `p < c`, `p > c` or `p >= c` for a literal `c`)
/// has its value there.
fn positive_from(subject: &Term, stop: bool, g: &str) -> Result<String, String> {
    use crate::ast::BinOp;
    let ResolvedExpr::BinOp(op, _, c) = &subject.node else {
        return Err("induct: the comparison is not one with a literal".into());
    };
    let c = term::int_value(c).ok_or("induct: the comparison is not one with a literal")?;
    let zero = c == 0.into();
    Ok(match (op, stop) {
        (BinOp::Lte, true) if zero => format!("(AverSteps.pos_of_le_false {g})"),
        (BinOp::Gt, false) if zero => format!("(AverSteps.pos_of_gt_true {g})"),
        (BinOp::Lte, true) => {
            format!("(AverSteps.pos_of_le_lit_false ({c} : Int) (by decide) {g})")
        }
        (BinOp::Lt, true) => format!("(AverSteps.pos_of_lt_lit_false ({c} : Int) (by decide) {g})"),
        (BinOp::Gt, false) => format!("(AverSteps.pos_of_gt_lit_true ({c} : Int) (by decide) {g})"),
        (BinOp::Gte, false) => {
            format!("(AverSteps.pos_of_ge_lit_true ({c} : Int) (by decide) {g})")
        }
        _ => return Err("induct: not a count toward zero".into()),
    })
}

/// Private, proof-carrying lemmas available before a recursive definition.
/// They use the step equations verbatim, so neither a source theorem emitted
/// later nor a tactic selected by the termination prover is an assumption.
pub(crate) fn termination_support(
    script: &Script,
    ctx: &CodegenContext,
) -> Result<(String, String), String> {
    if matches!(script.proof, Proof::Joint { .. }) {
        return super::joint_export::export(script, ctx)
            .map(|code| (code, super::joint::publication_name(ctx, script)));
    }
    let mut scripts = crate::proof_kernel::citation_scripts(script, &ctx.proof_ir.law_theorems);
    scripts.push(script);
    let prefix = format!(
        "__aver_termination_{}",
        script.obligation.ends.expect("termination").0
    );
    let names: BTreeMap<String, String> = scripts
        .iter()
        .enumerate()
        .map(|(i, s)| (s.obligation.key.clone(), format!("{prefix}_{i}")))
        .collect();
    let raw_laws: std::collections::HashSet<_> = names.keys().cloned().collect();
    let mut out = Vec::new();
    for s in scripts {
        let ob = &s.obligation;
        if !ob.refined.is_empty() {
            return Err("termination support reads a refined given".into());
        }
        let mut laws = names.clone();
        for law in &s.laws {
            if law.fact.is_some()
                && let Some(name) = law_theorem(&law.key, ctx)
            {
                laws.insert(law.key.clone(), name);
            }
        }
        let mut r = Renderer {
            script: s,
            ctx,
            laws,
            raw_laws: raw_laws.clone(),
            unfolds: BTreeMap::new(),
            support: Vec::new(),
            generic: false,
            prop_hyps: Vec::new(),
            state_next: true,
            local_laws: Vec::new(),
            local_finite: Vec::new(),
        };
        let binders = ob
            .types
            .iter()
            .map(|(n, ty)| format!("({} : {})", aver_name_to_lean(n), type_to_lean(ty)))
            .collect::<Vec<_>>()
            .join(" ");
        let statement = r.eqn(&Eqn::new(ob.lhs.clone(), ob.rhs.clone()));
        let mut hyps = Vec::new();
        let guard = if let Some(p) = &ob.premise {
            hyps.push(("when".into(), Eqn::new(p.clone(), term::boolean(true))));
            format!(" (h_when : {} = true)", r.expr(p))
        } else {
            String::new()
        };
        let _fixed = FixedMatches::new(&ctx.lean_match_fixed);
        let term = r.proof(&s.proof, &hyps)?;
        let body = Rendered {
            support: r.support,
            term,
        }
        .tactic();
        out.push(format!(
            "private theorem {} {binders}{guard} : {statement} := by\n  {body}",
            names[&ob.key]
        ));
    }
    Ok((out.join("\n\n"), names[&script.obligation.key].clone()))
}

/// The real derived termination condition, rendered like an ordinary law.
pub(super) fn joint_statement(script: &Script, ctx: &CodegenContext) -> String {
    let ob = &script.obligation;
    let lhs = emit_expr(&ob.lhs, ctx);
    let rhs = emit_expr(&ob.rhs, ctx);
    let equation = format!("({lhs}) = ({rhs})");
    match &ob.premise {
        Some(p) => format!("({}) = true → {equation}", emit_expr(p, ctx)),
        None => equation,
    }
}
