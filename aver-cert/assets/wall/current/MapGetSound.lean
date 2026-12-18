import MapGetBody
import SchemaCore
import GrammarSound

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers
open AverCert.Schema (CarrierSpec)

set_option maxHeartbeats 800000
set_option maxRecDepth 1000000

theorem Code.run_ret_exact (host : HostTbl) (c : Code) (fuel : Nat)
    (args : List WVal) (w : WVal) (hlen : args.length = c.params)
    (h : hRun host fuel c.body (args ++ c.helper.locals.map LTy.dflt) [] =
      some (.ret w)) :
    c.run host fuel args = some w := by
  unfold Code.run hCall
  change (if args.length = c.params then
    match hRun host fuel c.body
      (args ++ (c.groups.flatMap fun x => List.replicate x.1 x.2).map LTy.dflt) [] with
    | some (.ok _ [v]) => some v
    | some (.ret v) => some v
    | _ => none
    else none) = some w
  rw [if_pos hlen]
  change hRun host fuel c.body
    (args ++ (c.groups.flatMap fun x => List.replicate x.1 x.2).map LTy.dflt) [] =
      some (.ret w) at h
  rw [h]

theorem getSem_current_small (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (es : List (Int × WVal)) (q : Int) (bits : Nat)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (hq : -(2 ^ 63 : Int) ≤ q ∧ q < 2 ^ 63)
    (hstored : ∀ i k, T.keys i = some k →
      -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    getSem M L v [mapWord L T, carrierSmall L.carrier q] =
      some (probeWord M L v (AverCert.MapPhysical.lookup q es)) := by
  unfold getSem
  apply Code.run_ret_exact
  · rfl
  · exact getBody_current_small M L v hv T es q bits hcap hbits hq hstored R hroles

/-- The byte-declared layout used by the exact lookup templates. -/
def layoutOf (d : AverCert.Schema.MapBodyDecl) : Layout where
  mapTy := d.mapTy
  diffTy := d.diffTy
  keysTy := d.keysTy
  valuesTy := d.valuesTy
  hashesTy := d.hashesTy
  keyBox := d.keyBox
  optionTy := d.optionTy
  carrier := d.carrier
  magnitude := d.magnitude
  get := d.get
  reroot := d.reroot
  keyHash := d.keyHash
  intHash := d.intHash
  keyEq := d.keyEq
  intEq := d.intEq

/-- Pointwise relation between a logical `Map<Int,V>` association list and
    the Small-Int/value words stored in the physical table. -/
inductive SmallPairs {C : Nat} (S : CarrierSpec C) (M : MCtx) (v : Ty) :
    List (SVal × SVal) → List (Int × WVal) → Prop where
  | nil : SmallPairs S M v [] []
  | cons (k : Int) (sv : SVal) (w : WVal) (src : List (SVal × SVal))
      (physical : List (Int × WVal))
      (hk : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63)
      (ht : HasTy M sv v) (hr : SRepr S M sv w)
      (tail : SmallPairs S M v src physical) :
      SmallPairs S M v ((.i k, sv) :: src) ((k, w) :: physical)

theorem smallPairs_lookup {C : Nat} {S : CarrierSpec C} {M : MCtx} {v : Ty}
    {src : List (SVal × SVal)} {physical : List (Int × WVal)}
    (R : SmallPairs S M v src physical) (q : Int) :
    match AverCert.MapPhysical.lookup q physical with
    | none => mapLookup src (.i q) = none
    | some w => ∃ sv, mapLookup src (.i q) = some sv ∧
        HasTy M sv v ∧ SRepr S M sv w := by
  induction R with
  | nil => simp [AverCert.MapPhysical.lookup, mapLookup]
  | cons k sv w src physical hk ht hr tail ih =>
      by_cases h : k = q
      · subst k
        simp [AverCert.MapPhysical.lookup, mapLookup, svEq, ht, hr]
      · simp [AverCert.MapPhysical.lookup, mapLookup, svEq, h, ih]

theorem probeWord_repr {C : Nat} (S : CarrierSpec C) (M : MCtx) (L : Layout)
    (v : Ty) (src : List (SVal × SVal)) (physical : List (Int × WVal))
    (q : Int) (hoption : L.optionTy = M.optStruct v)
    (R : SmallPairs S M v src physical) :
    ∃ sv, builtinEval .mapGet [.map .int v src, .i q] = some sv ∧
      HasTy M sv (.option v) ∧
      SRepr S M sv (probeWord M L v (AverCert.MapPhysical.lookup q physical)) := by
  have hlookup := smallPairs_lookup R q
  cases hp : AverCert.MapPhysical.lookup q physical with
  | none =>
      have hs : mapLookup src (.i q) = none := by simpa [hp] using hlookup
      refine ⟨.none v, ?_, ?_, ?_⟩
      · simp [builtinEval, hs]
      · simp [HasTy]
      · simp [probeWord, missWord, SRepr, hoption]
  | some w =>
      obtain ⟨sv, hs, ht, hr⟩ := by simpa [hp] using hlookup
      refine ⟨.some v sv, ?_, ?_, ?_⟩
      · simp [builtinEval, hs]
      · simp [HasTy, ht]
      · refine ⟨w, ?_, hr⟩
        simp [probeWord, someWord, hoption]

/-- Explicit Milestone-A domain. The `mapWord` equality states `diff = null`;
    the remaining fields state Small query/stored keys, a power-of-two capacity
    below `2^31`, and the open-addressing representation invariant. -/
def BodyDomain {C : Nat} (S : CarrierSpec C) (M : MCtx)
    (tt : AverCert.Schema.TypeTable) : Prop :=
  ∀ v d, (v, d) ∈ tt.mapBodies →
    ∀ src wm q wk, SRepr S M (.map .int v src) wm → SRepr S M (.i q) wk →
      ∃ T : AverCert.MapPhysical.Table WVal, ∃ physical : List (Int × WVal), ∃ bits : Nat,
        v.hasDefault = true ∧ d.optionTy = M.optStruct v ∧ d.keyEq ≠ d.keyHash ∧
        wm = mapWord (layoutOf d) T ∧ wk = carrierSmall (layoutOf d).carrier q ∧
        T.cap = 2 ^ bits ∧ bits < 31 ∧
        (-(2 ^ 63 : Int) ≤ q ∧ q < 2 ^ 63) ∧
        (∀ i k, T.keys i = some k → -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63) ∧
        AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T physical ∧
        SmallPairs S M v src physical

theorem hasTy_map_int_inv {M : MCtx} {m : SVal} {v : Ty}
    (h : HasTy M m (.map .int v)) : ∃ src, m = .map .int v src := by
  cases m <;> simp [HasTy] at h
  rename_i k value src
  obtain ⟨rfl, rfl, _⟩ := h
  exact ⟨src, rfl⟩

theorem hasTy_int_inv {M : MCtx} {key : SVal} (h : HasTy M key .int) :
    ∃ q, key = .i q := by
  cases key <;> simp [HasTy] at h ⊢

/-- On the explicit body domain, the exact emitted-template interpreter is a
    `MapSpec`; no separate mathematical lookup is installed in the host. -/
theorem getSem_spec {C : Nat} (S : CarrierSpec C) (M : MCtx)
    (tt : AverCert.Schema.TypeTable) (v : Ty) (d : AverCert.Schema.MapBodyDecl)
    (hmem : (v, d) ∈ tt.mapBodies)
    (domain : BodyDomain S M tt) :
    AverCert.Grammar.MapSpec S M .int v (getSem M (layoutOf d) v) := by
  intro m key wm wk r hm hk hrm hrk hrun
  obtain ⟨src, rfl⟩ := hasTy_map_int_inv hm
  obtain ⟨q, rfl⟩ := hasTy_int_inv hk
  obtain ⟨T, physical, bits, hv, hoption, hroles, rfl, rfl, hcap, hbits, hq,
      hstored, hrep, hpairs⟩ := domain v d hmem src wm q wk hrm hrk
  have hsem := getSem_current_small M (layoutOf d) v hv T physical q bits
    hcap hbits hq hstored hrep hroles
  rw [hsem] at hrun
  injection hrun with hrun
  subst r
  exact probeWord_repr S M (layoutOf d) v src physical q hoption hpairs

end AverCert.MapHelpers
