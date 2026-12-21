import AverCommon

set_option linter.unusedVariables false

set_option maxRecDepth 1000000

set_option autoImplicit false

namespace InductionOnListWhen

set_option smartUnfolding false in
/-- Every element is positive. -/
def allPos (xs : List Int) : Bool :=
  match h_26 : xs with
  | [] => true
  | h :: t => ((h > 0) && allPos t)
termination_by structural xs

set_option smartUnfolding false in
/-- Length. -/
def len (xs : List Int) : Int :=
  match h_35 : xs with
  | [] => (0 : Int)
  | h :: t => (1 + len t)
termination_by structural xs

set_option smartUnfolding false in
/-- Sum, recursing on the list. -/
def sum (xs : List Int) : Int :=
  match h_17 : xs with
  | [] => (0 : Int)
  | h :: t => (h + sum t)
termination_by structural xs

set_option smartUnfolding false in
/-- The sum under another name, so the claims call `sum` only on a joined list. -/
def total (xs : List Int) : Int :=
  match h_8 : xs with
  | [] => (0 : Int)
  | h :: t => (h + total t)
termination_by structural xs









#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- verify law sum.ofOneMoreWhenPositive (6 cases)
-- given xs: List<Int> = [([] : List Int), [(1 : Int)], [(1 : Int), 2]]
-- given y: Int = [0, 5]
-- when allPos xs
-- aver:law-class sum_law_ofOneMoreWhenPositive universal sum.ofOneMoreWhenPositive
private theorem __aver_reason_and_sum_law_ofOneMoreWhenPositive {a b : Bool} (ha : a = true) (hb : a = true → b = true) : (a && b) = true :=
  by simp_all
#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- aver:law-obligation __aver_reason_sum_law_ofOneMoreWhenPositive_implication universal sum.ofOneMoreWhenPositive.implication
theorem __aver_reason_sum_law_ofOneMoreWhenPositive_implication : ∀ (xs : List Int) (y : Int), allPos xs = true -> sum (xs ++ [y]) = (total xs + y) := by
  intro xs y h_when
  first
  | (have __aver_unfold_0 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (sum x0) = ((y0 + sum y1)) := (by intro x0 y0 y1 h; (conv => lhs; unfold sum); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_1 : ∀ (x0 : List Int) (h : (x0) = ([])), (sum x0) = ((0 : Int)) := (by intro x0 h; (conv => lhs; unfold sum); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_2 : ∀ (x0 : List Int) (h : (x0) = ([])), (total x0) = ((0 : Int)) := (by intro x0 h; (conv => lhs; unfold total); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_3 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (allPos x0) = (((y0 > 0) && allPos y1) : Bool) := (by intro x0 y0 y1 h; (conv => lhs; unfold allPos); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_4 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (total x0) = ((y0 + total y1)) := (by intro x0 y0 y1 h; (conv => lhs; unfold total); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); exact (show (sum (xs ++ [y])) = ((total xs + y)) from (List.rec (motive := fun xs => (allPos xs : Bool) = (true : Bool) → (sum (xs ++ [y])) = ((total xs + y))) (fun h_when => ((Eq.trans (__aver_unfold_0 ((([] : List Int) ++ [y])) (y) (([] : List Int)) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => ((([] : List Int) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_nil ((y :: ([] : List Int))))))) (Eq.trans (congrArg (fun (__steps_hole : Int) => ((y + __steps_hole))) (__aver_unfold_1 (([] : List Int)) (show (([] : List Int)) = (([] : List Int)) from rfl))) (Eq.trans (show ((y + 0)) = ((0 + y)) from by omega) (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) (__aver_unfold_2 (([] : List Int)) (show (([] : List Int)) = (([] : List Int)) from rfl))))))))) (fun xsHead xsTail steps_all_xsTail => fun h_when => have ih1 : (sum (xsTail ++ [y])) = ((total xsTail + y)) := (steps_all_xsTail (show (allPos xsTail : Bool) = (true : Bool) from (have h_steps1 : ((xsHead > 0) : Bool) = (true : Bool) := (AverSteps.and_elim_l ((xsHead > 0) : Bool) (allPos xsTail : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl))) (h_when)))); (show (allPos xsTail : Bool) = (true : Bool) from (have h_steps2 : (allPos xsTail : Bool) = (true : Bool) := (AverSteps.and_elim_r ((xsHead > 0) : Bool) (allPos xsTail : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl))) (h_when)))); (h_steps2)))))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps3 : ((xsHead > 0) : Bool) = (true : Bool) := (AverSteps.and_elim_l ((xsHead > 0) : Bool) (allPos xsTail : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl))) (h_when)))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps4 : (allPos xsTail : Bool) = (true : Bool) := (AverSteps.and_elim_r ((xsHead > 0) : Bool) (allPos xsTail : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl))) (h_when)))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (List.casesOn (motive := fun steps_split => (xsTail) = steps_split → (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y))) ((xsTail)) (fun h_steps5 => (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps6 : (allPos (xsHead :: ([] : List Int)) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : List Int) => (allPos (xsHead :: __steps_hole) : Bool)) (h_steps5))) (h_when))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps7 : (allPos ([] : List Int) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : List Int) => (allPos __steps_hole : Bool)) (h_steps5))) (h_steps4))); ((Eq.trans (__aver_unfold_0 (((xsHead :: xsTail) ++ [y])) (xsHead) ((xsTail ++ (y :: ([] : List Int)))) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => (((xsHead :: xsTail) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_cons (xsHead) (xsTail) ((y :: ([] : List Int))))))) (Eq.trans (congrArg (fun (__steps_hole : Int) => ((xsHead + __steps_hole))) ((Eq.trans (__aver_unfold_0 ((xsTail ++ (y :: ([] : List Int)))) (y) (([] : List Int)) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => ((__steps_hole ++ (y :: ([] : List Int))))) (h_steps5)) (AverSteps.list_concat_nil ((y :: ([] : List Int))))))) (congrArg (fun (__steps_hole : Int) => ((y + __steps_hole))) (__aver_unfold_1 (([] : List Int)) (show (([] : List Int)) = (([] : List Int)) from rfl)))))) (Eq.trans (show ((xsHead + (y + 0))) = (((xsHead + 0) + y)) from by omega) (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) ((Eq.trans (__aver_unfold_4 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl)) (congrArg (fun (__steps_hole : Int) => ((xsHead + __steps_hole))) (__aver_unfold_2 (xsTail) (h_steps5)))))))))))))))) (fun h_c0 t_c0 h_steps5 => (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps8 : (allPos (xsHead :: (h_c0 :: t_c0)) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : List Int) => (allPos (xsHead :: __steps_hole) : Bool)) (h_steps5))) (h_when))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps9 : (allPos (h_c0 :: t_c0) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : List Int) => (allPos __steps_hole : Bool)) (h_steps5))) (h_steps4))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps10 : ((h_c0 > 0) : Bool) = (true : Bool) := (AverSteps.and_elim_l ((h_c0 > 0) : Bool) (allPos t_c0 : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((h_c0 :: t_c0)) (h_c0) (t_c0) (show ((h_c0 :: t_c0)) = ((h_c0 :: t_c0)) from rfl))) (h_steps9)))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_steps11 : (allPos t_c0 : Bool) = (true : Bool) := (AverSteps.and_elim_r ((h_c0 > 0) : Bool) (allPos t_c0 : Bool) ((Eq.trans (Eq.symm (__aver_unfold_3 ((h_c0 :: t_c0)) (h_c0) (t_c0) (show ((h_c0 :: t_c0)) = ((h_c0 :: t_c0)) from rfl))) (h_steps9)))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_read1 : (((h_c0 + sum (t_c0 ++ (y :: ([] : List Int)))) == ((h_c0 + total t_c0) + y)) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm ((Eq.trans (congrArg (fun (__steps_hole : Int) => ((__steps_hole == (total xsTail + y)) : Bool)) (__aver_unfold_0 ((xsTail ++ [y])) (h_c0) ((t_c0 ++ (y :: ([] : List Int)))) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => ((__steps_hole ++ [y]))) (h_steps5)) (Eq.trans (congrArg (fun (__steps_hole : List Int) => (((h_c0 :: t_c0) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_cons (h_c0) (t_c0) ((y :: ([] : List Int))))))))) (congrArg (fun (__steps_hole : Int) => (((h_c0 + sum (t_c0 ++ (y :: ([] : List Int)))) == __steps_hole) : Bool)) (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) (__aver_unfold_4 (xsTail) (h_c0) (t_c0) (h_steps5))))))) ((Eq.trans (congrArg (fun (__steps_hole : Int) => ((__steps_hole == (total xsTail + y)) : Bool)) (ih1)) (AverSteps.beq_refl ((total xsTail + y))))))); ((Eq.trans (__aver_unfold_0 (((xsHead :: xsTail) ++ [y])) (xsHead) ((xsTail ++ (y :: ([] : List Int)))) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => (((xsHead :: xsTail) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_cons (xsHead) (xsTail) ((y :: ([] : List Int))))))) (Eq.trans (congrArg (fun (__steps_hole : Int) => ((xsHead + __steps_hole))) ((Eq.trans (__aver_unfold_0 ((xsTail ++ (y :: ([] : List Int)))) (h_c0) ((t_c0 ++ (y :: ([] : List Int)))) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => ((__steps_hole ++ (y :: ([] : List Int))))) (h_steps5)) (AverSteps.list_concat_cons (h_c0) (t_c0) ((y :: ([] : List Int))))))) (AverSteps.eq_of_beq ((h_c0 + sum (t_c0 ++ (y :: ([] : List Int))))) (((h_c0 + total t_c0) + y)) (h_read1))))) (Eq.trans (show ((xsHead + ((h_c0 + total t_c0) + y))) = (((xsHead + (h_c0 + total t_c0)) + y)) from by omega) (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) ((Eq.trans (__aver_unfold_4 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl)) (congrArg (fun (__steps_hole : Int) => ((xsHead + __steps_hole))) (__aver_unfold_4 (xsTail) (h_c0) (t_c0) (h_steps5)))))))))))))))))))))) rfl))))))) (xs) (h_when))))
  |
    trace "AVER_STEPS_REJECTED:sum.ofOneMoreWhenPositive"
    all_goals
      first
      | rfl
      | (simp_all +zetaDelta []; done)
      | ((try simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, ] at *) <;> simp_all +zetaDelta [Int.mul_assoc, Int.add_assoc, ] <;> omega)
      | ((try simp only [List.contains_eq_mem]); grind [InductionOnListWhen.allPos, InductionOnListWhen.sum, InductionOnListWhen.total, List.take_cons, List.drop_cons, Int.toNat_of_nonpos, List.reverse_eq_nil_iff])
      | (trace "AVER_REASON_OPEN:sum.ofOneMoreWhenPositive.implication"; trace_state; sorry)
#guard_msgs (drop error, pass warning, pass info, pass trace) in
theorem sum_law_ofOneMoreWhenPositive : ∀ (xs : List Int) (y : Int), allPos xs = true -> sum (xs ++ [y]) = (total xs + y) := by
  intro xs y h_when
  exact __aver_reason_sum_law_ofOneMoreWhenPositive_implication xs y h_when

#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- verify law sum.ofOneMoreWhenShort (6 cases)
-- given xs: List<Int> = [([] : List Int), [(1 : Int)], [(1 : Int), 2]]
-- given y: Int = [0, 5]
-- when (len xs < 100)
-- aver:law-class sum_law_ofOneMoreWhenShort universal sum.ofOneMoreWhenShort
private theorem __aver_reason_and_sum_law_ofOneMoreWhenShort {a b : Bool} (ha : a = true) (hb : a = true → b = true) : (a && b) = true :=
  by simp_all
#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- aver:law-obligation __aver_reason_sum_law_ofOneMoreWhenShort_implication universal sum.ofOneMoreWhenShort.implication
theorem __aver_reason_sum_law_ofOneMoreWhenShort_implication : ∀ (xs : List Int) (y : Int), (len xs < 100) = true -> sum (xs ++ [y]) = (total xs + y) := by
  intro xs y h_when
  first
  | (have __aver_unfold_0 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (sum x0) = ((y0 + sum y1)) := (by intro x0 y0 y1 h; (conv => lhs; unfold sum); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_1 : ∀ (x0 : List Int) (h : (x0) = ([])), (sum x0) = ((0 : Int)) := (by intro x0 h; (conv => lhs; unfold sum); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_2 : ∀ (x0 : List Int) (h : (x0) = ([])), (total x0) = ((0 : Int)) := (by intro x0 h; (conv => lhs; unfold total); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_3 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (len x0) = ((1 + len y1)) := (by intro x0 y0 y1 h; (conv => lhs; unfold len); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); have __aver_unfold_4 : ∀ (x0 : List Int) (y0 : _) (y1 : _) (h : (x0) = ((y0 :: y1))), (total x0) = ((y0 + total y1)) := (by intro x0 y0 y1 h; (conv => lhs; unfold total); all_goals ((try subst h); first | rfl | (dsimp only; (repeat' split) <;> first | contradiction | simp_all))); exact (show (sum (xs ++ [y])) = ((total xs + y)) from (List.rec (motive := fun xs => ((len xs < 100) : Bool) = (true : Bool) → (sum (xs ++ [y])) = ((total xs + y))) (fun h_when => ((Eq.trans (__aver_unfold_0 ((([] : List Int) ++ [y])) (y) (([] : List Int)) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => ((([] : List Int) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_nil ((y :: ([] : List Int))))))) (Eq.trans (congrArg (fun (__steps_hole : Int) => ((y + __steps_hole))) (__aver_unfold_1 (([] : List Int)) (show (([] : List Int)) = (([] : List Int)) from rfl))) (Eq.trans (show ((y + 0)) = ((0 + y)) from by omega) (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) (__aver_unfold_2 (([] : List Int)) (show (([] : List Int)) = (([] : List Int)) from rfl))))))))) (fun xsHead xsTail steps_all_xsTail => fun h_when => have ih1 : (sum (xsTail ++ [y])) = ((total xsTail + y)) := (steps_all_xsTail (show ((len xsTail < 100) : Bool) = (true : Bool) from AverSteps.bool_cases ((len xsTail < 100) : Bool) (fun h_steps1 => (show ((len xsTail < 100) : Bool) = (true : Bool) from (have h_read1 : (((1 + len xsTail) < 100) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole < 100) : Bool)) (__aver_unfold_3 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl)))) (h_when))); (show ((len xsTail < 100) : Bool) = (true : Bool) from absurd ((Eq.trans (Eq.symm (show (((1 + len xsTail) < 100) : Bool) = (false : Bool) from decide_eq_false (show ¬ (((1 + len xsTail) < 100)) from by have steps_fact0 := of_decide_eq_false (h_steps1); first | omega | grind))) (h_read1))) (by decide))))) (fun h_steps1 => (h_steps1)))); (show (sum ((xsHead :: xsTail) ++ [y])) = ((total (xsHead :: xsTail) + y)) from (have h_read3 : ((sum (xsTail ++ (y :: ([] : List Int))) == (total xsTail + y)) : Bool) = (true : Bool) := ((Eq.trans (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole == (total xsTail + y)) : Bool)) (congrArg (fun (__steps_hole : List Int) => (sum __steps_hole)) (congrArg (fun (__steps_hole : List Int) => ((xsTail ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl))))) ((Eq.trans (congrArg (fun (__steps_hole : Int) => ((__steps_hole == (total xsTail + y)) : Bool)) (ih1)) (AverSteps.beq_refl ((total xsTail + y))))))); ((Eq.trans (__aver_unfold_0 (((xsHead :: xsTail) ++ [y])) (xsHead) ((xsTail ++ (y :: ([] : List Int)))) ((Eq.trans (congrArg (fun (__steps_hole : List Int) => (((xsHead :: xsTail) ++ __steps_hole))) (show ([y]) = ((y :: ([] : List Int))) from rfl)) (AverSteps.list_concat_cons (xsHead) (xsTail) ((y :: ([] : List Int))))))) (Eq.trans (congrArg (fun (__steps_hole : Int) => ((xsHead + __steps_hole))) (AverSteps.eq_of_beq (sum (xsTail ++ (y :: ([] : List Int)))) ((total xsTail + y)) (h_read3))) (Eq.trans (show ((xsHead + (total xsTail + y))) = (((xsHead + total xsTail) + y)) from by omega) (Eq.symm (congrArg (fun (__steps_hole : Int) => ((__steps_hole + y))) (__aver_unfold_4 ((xsHead :: xsTail)) (xsHead) (xsTail) (show ((xsHead :: xsTail)) = ((xsHead :: xsTail)) from rfl))))))))))) (xs) (show ((len xs < 100) : Bool) = (true : Bool) from decide_eq_true (of_eq_true (h_when.trans (eq_self true)))))))
  |
    trace "AVER_STEPS_REJECTED:sum.ofOneMoreWhenShort"
    all_goals
      first
      | rfl
      | (simp_all +zetaDelta []; done)
      | ((try simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, ] at *) <;> simp_all +zetaDelta [Int.mul_assoc, Int.add_assoc, ] <;> omega)
      | ((try simp only [List.contains_eq_mem]); grind [InductionOnListWhen.len, InductionOnListWhen.sum, InductionOnListWhen.total, List.take_cons, List.drop_cons, Int.toNat_of_nonpos, List.reverse_eq_nil_iff])
      | (trace "AVER_REASON_OPEN:sum.ofOneMoreWhenShort.implication"; trace_state; sorry)
#guard_msgs (drop error, pass warning, pass info, pass trace) in
theorem sum_law_ofOneMoreWhenShort : ∀ (xs : List Int) (y : Int), (len xs < 100) = true -> sum (xs ++ [y]) = (total xs + y) := by
  intro xs y h_when
  exact __aver_reason_sum_law_ofOneMoreWhenShort_implication xs y h_when

#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- verify law sum.offByOneWhenPositive (4 cases)
-- given xs: List<Int> = [([] : List Int), [(1 : Int)]]
-- given y: Int = [0, 5]
-- when allPos xs
-- aver:law-class sum_law_offByOneWhenPositive universal sum.offByOneWhenPositive
private theorem __aver_reason_and_sum_law_offByOneWhenPositive {a b : Bool} (ha : a = true) (hb : a = true → b = true) : (a && b) = true :=
  by simp_all
#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- aver:law-obligation __aver_reason_sum_law_offByOneWhenPositive_implication universal sum.offByOneWhenPositive.implication
theorem __aver_reason_sum_law_offByOneWhenPositive_implication : ∀ (xs : List Int) (y : Int), allPos xs = true -> sum (xs ++ [y]) = ((total xs + y) + 1) := by
  intro xs y h_when
  all_goals
    first
    | rfl
    | (simp_all +zetaDelta []; done)
    | ((try simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, ] at *) <;> simp_all +zetaDelta [Int.mul_assoc, Int.add_assoc, ] <;> omega)
    | ((try simp only [List.contains_eq_mem]); grind [InductionOnListWhen.allPos, InductionOnListWhen.sum, InductionOnListWhen.total, List.take_cons, List.drop_cons, Int.toNat_of_nonpos, List.reverse_eq_nil_iff])
    | (trace "AVER_REASON_OPEN:sum.offByOneWhenPositive.implication"; trace_state; sorry)
#guard_msgs (drop error, pass warning, pass info, pass trace) in
theorem sum_law_offByOneWhenPositive : ∀ (xs : List Int) (y : Int), allPos xs = true -> sum (xs ++ [y]) = ((total xs + y) + 1) := by
  intro xs y h_when
  exact __aver_reason_sum_law_offByOneWhenPositive_implication xs y h_when

#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- verify law sum.exceedsWhenPositive (4 cases)
-- given xs: List<Int> = [([] : List Int), [(1 : Int)]]
-- given y: Int = [0, 5]
-- when allPos xs
-- aver:law-class sum_law_exceedsWhenPositive universal sum.exceedsWhenPositive
private theorem __aver_reason_and_sum_law_exceedsWhenPositive {a b : Bool} (ha : a = true) (hb : a = true → b = true) : (a && b) = true :=
  by simp_all
#guard_msgs (drop error, pass warning, pass info, pass trace) in
-- aver:law-obligation __aver_reason_sum_law_exceedsWhenPositive_implication universal sum.exceedsWhenPositive.implication
theorem __aver_reason_sum_law_exceedsWhenPositive_implication : ∀ (xs : List Int) (y : Int), allPos xs = true -> (sum (xs ++ [y]) > total xs) = true := by
  intro xs y h_when
  all_goals
    first
    | rfl
    | (simp_all +zetaDelta []; done)
    | ((try simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, ] at *) <;> simp_all +zetaDelta [Int.mul_assoc, Int.add_assoc, ] <;> omega)
    | ((try simp only [List.contains_eq_mem]); grind [InductionOnListWhen.allPos, InductionOnListWhen.sum, InductionOnListWhen.total, List.take_cons, List.drop_cons, Int.toNat_of_nonpos, List.reverse_eq_nil_iff])
    | (trace "AVER_REASON_OPEN:sum.exceedsWhenPositive.implication"; trace_state; sorry)
#guard_msgs (drop error, pass warning, pass info, pass trace) in
theorem sum_law_exceedsWhenPositive : ∀ (xs : List Int) (y : Int), allPos xs = true -> (sum (xs ++ [y]) > total xs) = true := by
  intro xs y h_when
  exact __aver_reason_sum_law_exceedsWhenPositive_implication xs y h_when

end InductionOnListWhen