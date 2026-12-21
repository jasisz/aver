import Lean

namespace JointDown

abbrev State := {n : Int // 0 ≤ n}
abbrev Answer (s : State) := {r : Int // 0 ≤ r ∧ r ≤ s.val}

theorem wf : WellFounded (fun a b : State => a.val.toNat < b.val.toNat) :=
  (measure (fun s : State => s.val.toNat)).wf

def step (s : State)
    (rec : (t : State) → t.val.toNat < s.val.toNat → Answer t) : Answer s :=
  if hz : s.val ≤ 0 then
    ⟨0, by omega, by have := s.property; omega⟩
  else
    let a := rec ⟨s.val - 1, by omega⟩ (by change (s.val - 1).toNat < s.val.toNat; have := s.property; omega)
    let b := rec ⟨a.val, a.property.1⟩ (by
      change a.val.toNat < s.val.toNat
      have ha : a.val ≤ s.val - 1 := a.property.2
      have := s.property
      omega)
    ⟨b.val, b.property.1, by
      have hb : b.val ≤ a.val := b.property.2
      have ha : a.val ≤ s.val - 1 := a.property.2
      omega⟩

def checked (s : State) : Answer s := WellFounded.fix wf step s

theorem checked_eq (s : State) :
    checked s = step s (fun t _ => checked t) :=
  WellFounded.fix_eq wf step s

def down (n : Int) : Int :=
  if h : 0 ≤ n then (checked ⟨n, h⟩).val else 0

theorem small (n : Int) (h : 0 ≤ n) : 0 ≤ down n ∧ down n ≤ n := by
  simpa only [down, dite_eq_left h] using (checked ⟨n, h⟩).property

theorem down_at (n : Int) (h : 0 ≤ n) : down n = (checked ⟨n, h⟩).val := by
  simp only [down, h, dite_true]

theorem equation (n : Int) (h : 0 ≤ n) :
    down n = if n ≤ 0 then 0 else down (down (n - 1)) := by
  rw [down_at n h, checked_eq]
  by_cases hz : n ≤ 0
  · simp [step, hz]
  · have hn : 0 ≤ n - 1 := by omega
    have ha := (checked ⟨n - 1, hn⟩).property
    simp only [step, hz, dite_false, ite_false]
    rw [down_at (n - 1) hn, down_at _ ha.1]


def smallClaim (n : Int) : Bool :=
  decide (0 ≤ down n) && decide (down n ≤ n)

def endsClaim (n : Int) : Bool :=
  decide (0 ≤ n) &&
    (if n ≤ 0 then true else
      (decide (0 ≤ n - 1) && decide (0 ≤ n - 1) && decide (n - 1 < n)) &&
      decide (0 ≤ down (n - 1)) && decide (0 ≤ down (n - 1)) &&
      decide (down (n - 1) < n))

theorem small_original (n : Int) (h : 0 ≤ n) : smallClaim n = true := by
  have hs := small n h
  simp [smallClaim, hs.1, hs.2]

theorem ends_original (n : Int) (h : 0 ≤ n) : endsClaim n = true := by
  by_cases hz : n ≤ 0
  · simp [endsClaim, h, hz]
  · have hn : 0 ≤ n - 1 := by omega
    have ha := small (n - 1) hn
    have decrease : down (n - 1) < n := by omega
    simp [endsClaim, h, hz, hn, show n - 1 < n by omega, ha.1, decrease]
    omega

#print axioms equation
#print axioms small_original
#print axioms ends_original

end JointDown
