import CertPrelude
import Init.Data.BitVec.Lemmas

/- Offline feasibility probe; no mathlib and no additional axioms.
   This is the physical lookup algorithm, NOT yet a byte-template theorem.
   Array identities, reroot, Big Int decoding, and instruction simulation
   are deliberately outside this probe. See DESIGN.md. -/
namespace AverCert.MapPhysical

set_option maxHeartbeats 800000

/-- Three arrays of exactly cap cells. Fin-indexing makes bounds explicit.
    None in keys is the empty-slot marker; other arrays may contain fillers. -/
structure Table (V : Type) where
  cap : Nat
  positive : 0 < cap
  keys : Fin cap → Option Int
  values : Fin cap → V
  hashes : Fin cap → BitVec 32

def slotAt (T : Table V) (h : BitVec 32) : Nat → Fin T.cap
  | 0 => ⟨h.toNat % T.cap, Nat.mod_lt _ T.positive⟩
  | d + 1 => ⟨(h.toNat + (d + 1)) % T.cap, Nat.mod_lt _ T.positive⟩

@[simp] theorem slotAt_val (T : Table V) (h : BitVec 32) (d : Nat) :
    (slotAt T h d).val = (h.toNat + d) % T.cap := by
  cases d <;> rfl

def lookup (q : Int) : List (Int × V) → Option V
  | [] => none
  | (k, v) :: es => if k = q then some v else lookup q es

/-- A set of facts about stored entries, independent of the lookup program.
    The logical sequence is strictly sorted by Int key, hence describes the
    same iteration order as Aver. Physical buckets need not be sorted. -/
structure Represents (H : Int → BitVec 32) (T : Table V) (es : List (Int × V)) : Prop where
  sorted : es.Pairwise (fun a b => a.1 < b.1)
  uniqueValues : ∀ k v w, (k, v) ∈ es → (k, w) ∈ es → v = w
  stored : ∀ i k, T.keys i = some k → (k, T.values i) ∈ es
  present : ∀ k v, (k, v) ∈ es → ∃ i, T.keys i = some k ∧ T.values i = v
  cached : ∀ i k, T.keys i = some k → T.hashes i = H k
  /-- Every entry is reachable from its home without crossing an empty cell.
      The distance is less than cap; hash collisions are allowed. -/
  noHole : ∀ i k, T.keys i = some k →
    ∃ d, d < T.cap ∧ slotAt T (H k) d = i ∧
      ∀ j, j < d → ∃ k', T.keys (slotAt T (H k) j) = some k'

/-- Same decision order as emit_map_get: null, cached hash, key equality,
    then next slot. cap iterations implement the full-cycle miss guard. -/
def probe (H : Int → BitVec 32) (T : Table V) (q : Int) : Nat → Nat → Option V
  | 0, _ => none
  | fuel + 1, d =>
    let i := slotAt T (H q) d
    match T.keys i with
    | none => none
    | some k =>
      if T.hashes i = H q ∧ k = q then some (T.values i)
      else probe H T q fuel (d + 1)

theorem lookup_sound (q : Int) (es : List (Int × V)) (v : V)
    (h : lookup q es = some v) : (q, v) ∈ es := by
  induction es with
  | nil => simp [lookup] at h
  | cons p es ih =>
    rcases p with ⟨k, w⟩
    by_cases hk : k = q
    · simp [lookup, hk] at h
      simp [hk, h]
    · simp [lookup, hk] at h
      exact List.mem_cons_of_mem _ (ih h)

theorem lookup_complete (q : Int) (v : V) (es : List (Int × V))
    (unique : ∀ k v w, (k, v) ∈ es → (k, w) ∈ es → v = w)
    (mem : (q, v) ∈ es) : lookup q es = some v := by
  induction es with
  | nil => simp at mem
  | cons p es ih =>
    rcases p with ⟨k, w⟩
    by_cases hk : k = q
    · subst k
      have hw : w = v := unique q w v (by simp) mem
      simp [lookup, hw]
    · have htail : (q, v) ∈ es := by simpa [List.mem_cons, Prod.mk.injEq, Ne.symm hk] using mem
      have hu : ∀ k v w, (k, v) ∈ es → (k, w) ∈ es → v = w := by
        intro k v w hv hw
        exact unique k v w (by simp [hv]) (by simp [hw])
      simpa [lookup, hk] using ih hu htail

theorem probe_sound (H : Int → BitVec 32) (T : Table V) (q : Int)
    (es : List (Int × V)) (R : Represents H T es) (fuel d : Nat) (v : V)
    (h : probe H T q fuel d = some v) : lookup q es = some v := by
  induction fuel generalizing d with
  | zero => simp [probe] at h
  | succ fuel ih =>
    simp only [probe] at h
    cases hk : T.keys (slotAt T (H q) d) with
    | none => simp [hk] at h
    | some k =>
      simp only [hk] at h
      split at h
      · rename_i hit
        have hv : T.values (slotAt T (H q) d) = v := Option.some.inj h
        have hm := R.stored _ k hk
        rw [hit.2, hv] at hm
        exact lookup_complete q v es R.uniqueValues hm
      · exact ih (d + 1) h

theorem probe_reaches (H : Int → BitVec 32) (T : Table V) (q : Int)
    (es : List (Int × V)) (R : Represents H T es) (fuel start target : Nat) (v : V)
    (hstart : start ≤ target) (hfuel : target < start + fuel)
    (hkey : T.keys (slotAt T (H q) target) = some q)
    (hval : T.values (slotAt T (H q) target) = v)
    (holes : ∀ j, start ≤ j → j < target → ∃ k, T.keys (slotAt T (H q) j) = some k) :
    probe H T q fuel start = some v := by
  induction fuel generalizing start with
  | zero => omega
  | succ fuel ih =>
    by_cases heq : start = target
    · subst start
      simp [probe, hkey, R.cached _ _ hkey, hval]
    · have hlt : start < target := by omega
      obtain ⟨k, hk⟩ := holes start (by omega) hlt
      simp only [probe, hk]
      split
      · rename_i hit
        have hm := R.stored _ _ hk
        rw [hit.2] at hm
        have ht := R.stored _ _ hkey
        rw [hval] at ht
        exact congrArg some (R.uniqueValues q _ v hm ht)
      · apply ih (start + 1) (by omega) (by omega)
        intro j hj htarget
        exact holes j (by omega) htarget

/-- Universal result: any represented table, any Int key, any hash function,
    any value type. No probabilistic collision assumption and no load-factor
    assumption. Occupancy < cap is needed by insertion, not guarded lookup. -/
theorem map_get_correct (H : Int → BitVec 32) (T : Table V) (q : Int)
    (es : List (Int × V)) (R : Represents H T es) :
    probe H T q T.cap 0 = lookup q es := by
  cases hl : lookup q es with
  | none =>
    cases hp : probe H T q T.cap 0 with
    | none => rfl
    | some v =>
      have hs := probe_sound H T q es R T.cap 0 v hp
      rw [hl] at hs
      cases hs
  | some v =>
    obtain ⟨i, hk, hv⟩ := R.present q v (lookup_sound q es v hl)
    obtain ⟨d, hd, hat, holes⟩ := R.noHole i q hk
    apply probe_reaches H T q es R T.cap 0 d v (by omega) (by omega)
    · simpa [hat] using hk
    · simpa [hat] using hv
    · intro j _ hj
      exact holes j hj

/-- `i32.wrap_i64`, stated here independently of the helper interpreter. -/
def wrap32 (x : Int) : Int :=
  (x + 2147483648) % 4294967296 - 2147483648

theorem wrap32_range (x : Int) :
    -2147483648 ≤ wrap32 x ∧ wrap32 x < 2147483648 := by
  unfold wrap32
  have h0 := Int.emod_nonneg (x + 2147483648) (b := 4294967296) (by omega)
  have h1 := Int.emod_lt (x + 2147483648) (b := 4294967296) (by omega)
  simp at h1
  omega

/-- Exact Small arm of __aint_hash, with genuine modular machine words. -/
def smallHash (w : BitVec 64) : BitVec 32 :=
  let a := (w ^^^ (w >>> 30)) * 0xbf58476d1ce4e5b9#64
  let b := (a ^^^ (a >>> 27)) * 0x94d049bb133111eb#64
  BitVec.ofInt 32 (wrap32 (b ^^^ (b >>> 31)).toInt)

def intSmallHash (n : Int) : BitVec 32 := smallHash (BitVec.ofInt 64 n)

/-- Small carriers have exact signed i64 payloads, with no truncation. -/
def SmallRepr (n : Int) (w : BitVec 64) : Prop := w.toInt = n

theorem small_eq_exact (a b : Int) (wa wb : BitVec 64)
    (ha : SmallRepr a wa) (hb : SmallRepr b wb) :
    wa = wb ↔ a = b := by
  change wa.toInt = a at ha
  change wb.toInt = b at hb
  rw [← BitVec.toInt_inj, ha, hb]

theorem small_hash_congruent (a b : Int) (wa wb : BitVec 64)
    (ha : SmallRepr a wa) (hb : SmallRepr b wb) (hab : a = b) :
    smallHash wa = smallHash wb := by
  exact congrArg smallHash ((small_eq_exact a b wa wb ha hb).mpr hab)

theorem small_hash_exact (n : Int) (w : BitVec 64) (h : SmallRepr n w) :
    smallHash w = intSmallHash n := by
  rw [← h]
  simp [intSmallHash]

/-- Payload projection of a current table of boxed Small Int keys. The
    enclosing key-box/carrier tags remain a production bridge obligation. -/
structure RawSmallTable (V : Type) where
  cap : Nat
  positive : 0 < cap
  keys : Fin cap → Option (BitVec 64)
  values : Fin cap → V
  hashes : Fin cap → BitVec 32

def decodeSmall (T : RawSmallTable V) : Table V where
  cap := T.cap
  positive := T.positive
  keys := fun i => (T.keys i).map BitVec.toInt
  values := T.values
  hashes := T.hashes

def rawSmallProbe (T : RawSmallTable V) (q : BitVec 64) : Nat → Nat → Option V
  | 0, _ => none
  | fuel + 1, d =>
    let i := slotAt (decodeSmall T) (smallHash q) d
    match T.keys i with
    | none => none
    | some k =>
      if T.hashes i = smallHash q ∧ k = q then some (T.values i)
      else rawSmallProbe T q fuel (d + 1)

theorem raw_small_simulates (T : RawSmallTable V) (q : BitVec 64) (fuel d : Nat) :
    rawSmallProbe T q fuel d = probe intSmallHash (decodeSmall T) q.toInt fuel d := by
  induction fuel generalizing d with
  | zero => rfl
  | succ fuel ih =>
    simp only [rawSmallProbe, probe, intSmallHash, BitVec.ofInt_toInt]
    cases hk : T.keys (slotAt (decodeSmall T) (smallHash q) d) with
    | none =>
      simp only [decodeSmall] at hk ⊢
      simp [hk]
    | some k =>
      simp only [decodeSmall] at hk ih ⊢
      simp [hk, BitVec.toInt_inj, ih]

theorem raw_small_get_correct (T : RawSmallTable V) (q : BitVec 64)
    (es : List (Int × V)) (R : Represents intSmallHash (decodeSmall T) es) :
    rawSmallProbe T q T.cap 0 = lookup q.toInt es := by
  rw [raw_small_simulates]
  exact map_get_correct intSmallHash (decodeSmall T) q.toInt es R

/-- A concrete hash instantiation of the full physical-table proof.
    For runtime interpretation, represented keys/queries must be Small;
    the generic theorem does not claim the Big arm uses this hash. -/
theorem small_map_get_correct (T : Table V) (q : Int) (es : List (Int × V))
    (R : Represents intSmallHash T es) :
    probe intSmallHash T q T.cap 0 = lookup q es :=
  map_get_correct intSmallHash T q es R

/-- The bucket mask equals modulo for every power-of-two capacity.
    Nat.and is the unsigned bit interpretation, not the current wall's
    Boolean interpretation of i32.and. -/
theorem mask_is_mod (x bits : Nat) :
    (x &&& (2 ^ bits - 1)) = x % 2 ^ bits :=
  Nat.and_two_pow_sub_one_eq_mod x bits

/-- Exact 32-bit mask, including unsigned normalization of its input word. -/
theorem word_mask_is_mod (x bits : Nat) (hb : bits ≤ 32) :
    ((BitVec.ofNat 32 x) &&& BitVec.ofNat 32 (2 ^ bits - 1)).toNat = x % 2 ^ bits := by
  have hp : 2 ^ bits ≤ 2 ^ 32 := Nat.pow_le_pow_right (by decide) hb
  have hz : 0 < 2 ^ bits := Nat.two_pow_pos bits
  rw [BitVec.toNat_and, BitVec.toNat_ofNat, BitVec.toNat_ofNat,
    Nat.mod_eq_of_lt (by omega : 2 ^ bits - 1 < 2 ^ 32),
    Nat.and_two_pow_sub_one_eq_mod]
  exact Nat.mod_mod_of_dvd _ (Nat.pow_dvd_pow 2 hb)

theorem next_index (c home d : Nat) :
    (((home + d) % c) + 1) % c = (home + (d + 1)) % c := by
  rw [Nat.add_mod, Nat.mod_mod]
  simpa only [Nat.add_assoc] using (Nat.add_mod (home + d) 1 c).symm

theorem mod_once (c x : Nat) (hx : x < c + c) :
    x % c = if x < c then x else x - c := by
  split
  · exact Nat.mod_eq_of_lt (by assumption)
  · rw [Nat.mod_eq_sub_mod (by omega)]
    exact Nat.mod_eq_of_lt (by omega)

/-- A full cycle visits each bucket once and wraps exactly at cap. -/
theorem cycle_injective (c home a b : Nat) (_hc : 0 < c)
    (hh : home < c) (ha : a < c) (hb : b < c)
    (h : (home + a) % c = (home + b) % c) : a = b := by
  rw [mod_once c (home + a) (by omega), mod_once c (home + b) (by omega)] at h
  split at h <;> split at h <;> omega

theorem wrap_iff (c home d : Nat) (_hc : 0 < c) (hh : home < c)
    (hd : d < c) : (home + (d + 1)) % c = home ↔ d + 1 = c := by
  rw [mod_once c (home + (d + 1)) (by omega)]
  split <;> omega

/-- Explicit full-cycle guard, as in the actual loop. -/
def guardedProbe (H : Int → BitVec 32) (T : Table V) (q : Int) : Nat → Nat → Option V
  | 0, _ => none
  | fuel + 1, d =>
    let i := slotAt T (H q) d
    match T.keys i with
    | none => none
    | some k =>
      if T.hashes i = H q ∧ k = q then some (T.values i)
      else if slotAt T (H q) (d + 1) = slotAt T (H q) 0 then none
      else guardedProbe H T q fuel (d + 1)

theorem guarded_eq_probe (H : Int → BitVec 32) (T : Table V) (q : Int)
    (fuel d : Nat) (hspan : d + fuel = T.cap) :
    guardedProbe H T q fuel d = probe H T q fuel d := by
  induction fuel generalizing d with
  | zero => rfl
  | succ fuel ih =>
    have hd : d < T.cap := by omega
    have hwrap : slotAt T (H q) (d + 1) = slotAt T (H q) 0 ↔ d + 1 = T.cap := by
      rw [Fin.ext_iff]
      simp only [slotAt, Nat.add_zero]
      simpa [Nat.add_mod] using
        (wrap_iff T.cap ((H q).toNat % T.cap) d T.positive
          (Nat.mod_lt _ T.positive) hd)
    simp only [guardedProbe, probe]
    cases hk : T.keys (slotAt T (H q) d) with
    | none => rfl
    | some k =>
      simp only
      split
      · rfl
      · split
        · rename_i hw
          have hf : fuel = 0 := by have := hwrap.mp hw; omega
          subst fuel
          rfl
        · exact ih (d + 1) (by omega)

theorem guarded_map_get_correct (H : Int → BitVec 32) (T : Table V) (q : Int)
    (es : List (Int × V)) (R : Represents H T es) :
    guardedProbe H T q T.cap 0 = lookup q es := by
  rw [guarded_eq_probe H T q T.cap 0 (by omega)]
  exact map_get_correct H T q es R

/-- A nonempty real-capacity table establishes satisfiability of the invariant. -/
def singleTable : Table Nat where
  cap := 4
  positive := by decide
  keys := fun i => if i.val = 0 then some 0 else none
  values := fun _ => 17
  hashes := fun _ => intSmallHash 0

theorem single_represented : Represents intSmallHash singleTable [(0, 17)] := by
  constructor
  · simp
  · intro k v w hv hw
    simp only [List.mem_singleton, Prod.mk.injEq] at hv hw
    omega
  · intro i k hk
    simp only [singleTable] at hk ⊢
    split at hk
    · have h : k = 0 := (Option.some.inj hk).symm
      simp [h]
    · cases hk
  · intro k v hv
    simp only [List.mem_singleton, Prod.mk.injEq] at hv
    rcases hv with ⟨rfl, rfl⟩
    exact ⟨⟨0, by decide⟩, rfl, rfl⟩
  · intro i k hk
    simp only [singleTable] at hk ⊢
    split at hk
    · have h : k = 0 := (Option.some.inj hk).symm
      rw [h]
    · cases hk
  · intro i k hk
    simp only [singleTable] at hk
    split at hk
    · rename_i hi
      have h : k = 0 := (Option.some.inj hk).symm
      refine ⟨0, by decide, ?_, ?_⟩
      · apply Fin.ext
        rw [hi, h]
        rfl
      · intro j hj
        omega
    · cases hk

example : guardedProbe intSmallHash singleTable 0 4 0 = some 17 := by decide
example : guardedProbe intSmallHash singleTable 99 4 0 = none := by decide

/-- Deliberately adversarial collision chain spanning bucket 3 -> 0 -> 1. -/
def collideHash (_ : Int) : BitVec 32 := 3
def collisionTable : Table Nat where
  cap := 4
  positive := by decide
  keys := fun i => match i.val with | 3 => some 1 | 0 => some 2 | 1 => some 3 | _ => none
  values := fun i => match i.val with | 3 => 11 | 0 => 22 | 1 => 33 | _ => 0
  hashes := fun _ => 3

example : guardedProbe collideHash collisionTable 3 4 0 = some 33 := by decide
example : guardedProbe collideHash collisionTable 9 4 0 = none := by decide

/-- A full table exercises the wrap-miss guard, independently of load factor. -/
def fullTable : Table Nat where
  cap := 4
  positive := by decide
  keys := fun i => some (Int.ofNat i.val)
  values := fun i => i.val
  hashes := fun _ => 3

example : guardedProbe collideHash fullTable 9 4 0 = none := by decide

/-- Concrete regressions showing why cached hashes and no-hole are necessary. -/
def brokenHashTable : Table Nat := { singleTable with hashes := fun _ => 1 }
example : guardedProbe intSmallHash brokenHashTable 0 4 0 = none := by decide
def brokenHoleTable : Table Nat :=
  { collisionTable with keys := fun i => if i.val = 0 then some 2 else none }
example : guardedProbe collideHash brokenHoleTable 2 4 0 = none := by decide

/-- The old Boolean AND differs from the bucket mask on real operands. -/
example : (2 &&& 3 : Nat) = 2 := by decide
example : (if (2 : Nat) ≠ 0 ∧ (3 : Nat) ≠ 0 then 1 else 0) = 1 := by decide

end AverCert.MapPhysical
