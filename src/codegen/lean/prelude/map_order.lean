/-- Only key types whose runtime order is represented exactly receive this
    evidence. In particular, the append-order fallback has no instance. -/
class AverLawfulKeyOrder (α : Type u) [AverKeyOrder α] : Prop where
  flip (a b : α) : a ≠ b → AverKeyOrder.lt a b = !AverKeyOrder.lt b a
  trans (a b c : α) : AverKeyOrder.lt a b = true →
    AverKeyOrder.lt b c = true → AverKeyOrder.lt a c = true

instance : AverLawfulKeyOrder Int where
  flip a b h := by
    change decide (a < b) = !decide (b < a)
    by_cases hab : a < b
    · have hba : ¬ b < a := by omega
      simp [hab, hba]
    · have hba : b < a := by omega
      simp [hab, hba]
  trans a b c h₁ h₂ := by
    change decide (a < c) = true
    change decide (a < b) = true at h₁
    change decide (b < c) = true at h₂
    simp only [decide_eq_true_eq] at *
    omega

instance : AverLawfulKeyOrder String where
  flip a b h := by
    change decide (a < b) = !decide (b < a)
    rcases Std.lt_trichotomy a b with hab | heq | hba
    · have hn : ¬ b < a := fun hba => Std.lt_irrefl (Std.lt_trans hab hba)
      simp [hab, hn]
    · exact False.elim (h heq)
    · have hn : ¬ a < b := fun hab => Std.lt_irrefl (Std.lt_trans hab hba)
      simp [hba, hn]
  trans a b c h₁ h₂ := by
    change decide (a < c) = true
    change decide (a < b) = true at h₁
    change decide (b < c) = true at h₂
    simp only [decide_eq_true_eq] at *
    exact Std.lt_trans h₁ h₂

instance : AverLawfulKeyOrder Bool where
  flip a b h := by cases a <;> cases b <;> simp_all [AverKeyOrder.lt]
  trans a b c h₁ h₂ := by cases a <;> cases b <;> cases c <;> simp_all [AverKeyOrder.lt]

/-- A pair is ordered like the runtime's tuple key: first components, then
    second ones when the first are equal. Lawful whenever both components are. -/
instance [DecidableEq α] [AverKeyOrder α] [AverLawfulKeyOrder α]
    [AverKeyOrder β] [AverLawfulKeyOrder β] : AverLawfulKeyOrder (α × β) where
  flip a b h := by
    rcases a with ⟨a₁, a₂⟩
    rcases b with ⟨b₁, b₂⟩
    change (if a₁ = b₁ then AverKeyOrder.lt a₂ b₂ else AverKeyOrder.lt a₁ b₁) =
      !(if b₁ = a₁ then AverKeyOrder.lt b₂ a₂ else AverKeyOrder.lt b₁ a₁)
    by_cases h₁ : a₁ = b₁
    · subst h₁
      have h₂ : a₂ ≠ b₂ := fun e => h (by rw [e])
      simp [AverLawfulKeyOrder.flip a₂ b₂ h₂]
    · have h₁' : b₁ ≠ a₁ := Ne.symm h₁
      simp [h₁, h₁', AverLawfulKeyOrder.flip a₁ b₁ h₁]
  trans a b c h₁ h₂ := by
    rcases a with ⟨a₁, a₂⟩
    rcases b with ⟨b₁, b₂⟩
    rcases c with ⟨c₁, c₂⟩
    change (if a₁ = b₁ then AverKeyOrder.lt a₂ b₂ else AverKeyOrder.lt a₁ b₁) = true at h₁
    change (if b₁ = c₁ then AverKeyOrder.lt b₂ c₂ else AverKeyOrder.lt b₁ c₁) = true at h₂
    change (if a₁ = c₁ then AverKeyOrder.lt a₂ c₂ else AverKeyOrder.lt a₁ c₁) = true
    by_cases hab : a₁ = b₁ <;> by_cases hbc : b₁ = c₁
    · subst hab; subst hbc
      simp only [↓reduceIte] at h₁ h₂ ⊢
      exact AverLawfulKeyOrder.trans a₂ b₂ c₂ h₁ h₂
    · subst hab
      simp only [↓reduceIte, hbc] at h₁ h₂ ⊢
      exact h₂
    · subst hbc
      simp only [↓reduceIte, hab] at h₁ h₂ ⊢
      exact h₁
    · simp only [hab, hbc, ↓reduceIte] at h₁ h₂
      have hac : a₁ ≠ c₁ := by
        intro e
        subst e
        have hf := AverLawfulKeyOrder.flip a₁ b₁ hab
        rw [h₁, h₂] at hf
        simp at hf
      simp only [hac, ↓reduceIte]
      exact AverLawfulKeyOrder.trans a₁ b₁ c₁ h₁ h₂

namespace AverMap

private theorem replace_comm [DecidableEq α] (m : List (α × β)) (a b : α) (v w : β)
    (h : a ≠ b) : replace (replace m a v) b w = replace (replace m b w) a v := by
  induction m with
  | nil => rfl
  | cons p tl ih =>
    rcases p with ⟨k, x⟩
    by_cases ha : a = k <;> by_cases hb : b = k <;>
      simp_all [replace_cons]

private theorem replace_insert_ne [DecidableEq α] [AverKeyOrder α]
    (m : List (α × β)) (a b : α) (v w : β) (h : a ≠ b) :
    replace (insert a v m) b w = insert a v (replace m b w) := by
  induction m with
  | nil => simp [insert, replace_cons, replace_nil, Ne.symm h]
  | cons p tl ih =>
    rcases p with ⟨k, x⟩
    by_cases hb : b = k
    · subst k
      cases hh : AverKeyOrder.lt a b <;>
        simp [insert, replace_cons, Ne.symm h, hh, ih]
    · cases hh : AverKeyOrder.lt a k <;>
        simp [insert, replace_cons, hb, Ne.symm h, hh, ih]

private theorem insert_comm [DecidableEq α] [AverKeyOrder α] [AverLawfulKeyOrder α]
    (m : List (α × β)) (a b : α) (v w : β) (h : a ≠ b) :
    insert b w (insert a v m) = insert a v (insert b w m) := by
  have hf := AverLawfulKeyOrder.flip a b h
  induction m with
  | nil => cases hab : AverKeyOrder.lt a b <;>
      simp_all [insert]
  | cons p tl ih =>
    rcases p with ⟨k, x⟩
    have ht₁ := AverLawfulKeyOrder.trans a b k
    have ht₂ := AverLawfulKeyOrder.trans b a k
    cases hab : AverKeyOrder.lt a b <;>
      cases hak : AverKeyOrder.lt a k <;>
      cases hbk : AverKeyOrder.lt b k <;>
      simp_all [insert]

/-- Distinct-key updates commute for the faithfully ordered key types.
    The statement even covers non-canonical lists quantified by the model. -/
theorem set_set_comm [DecidableEq α] [AverKeyOrder α] [AverLawfulKeyOrder α]
    (m : List (α × β)) (a b : α) (v w : β) (h : a ≠ b) :
    set (set m a v) b w = set (set m b w) a v := by
  have ha := has_set_other m b a w h
  have hb := has_set_other m a b v (Ne.symm h)
  change (if has (set m a v) b then replace (set m a v) b w else insert b w (set m a v)) =
    (if has (set m b w) a then replace (set m b w) a v else insert a v (set m b w))
  rw [ha, hb]
  cases hma : has m a <;> cases hmb : has m b <;>
    simp only [set, hma, hmb, Bool.false_eq_true, ↓reduceIte]
  · exact insert_comm m a b v w h
  · exact replace_insert_ne m a b v w h
  · exact (replace_insert_ne m b a w v (Ne.symm h)).symm
  · exact replace_comm m a b v w h

end AverMap
