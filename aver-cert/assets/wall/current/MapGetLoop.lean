import MapHelpers

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

set_option maxHeartbeats 800000
set_option maxRecDepth 1000

theorem inI32_iff_range_test (x : Int) :
    inI32 x = true ↔ -(2 ^ 31 : Int) ≤ x ∧ x < 2 ^ 31 := by
  cases x <;> simp [inI32] <;> omega

@[simp] theorem hRun_i32Sub_test (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (h : inI32 (x - y) = true) :
    hRun host (k + 1) (.i32Sub :: rest) l (.i32v y :: .i32v x :: st) =
      hRun host k rest l (.i32v (x - y) :: st) := by
  simp [hRun, h]

@[simp] theorem hRun_i32Add_test (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (h : inI32 (x + y) = true) :
    hRun host (k + 1) (.i32Add :: rest) l (.i32v y :: .i32v x :: st) =
      hRun host k rest l (.i32v (x + y) :: st) := by
  simp [hRun, h]

@[simp] theorem hRun_i32c_test (host : HostTbl) (k : Nat) (n : Int)
    (rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (i32c n :: rest) l st =
      hRun host k rest l (.i32v n :: st) := by
  simp [i32c, op, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_i32Eqz_test (host : HostTbl) (k : Nat)
    (rest : List HI) (l st : List WVal) (x : Int) :
    hRun host (k + 1) (op .i32Eqz :: rest) l (.i32v x :: st) =
      hRun host k rest l (b32 (x = 0) :: st) := by
  simp [op, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_i32Eqz_true_test (host : HostTbl) (k : Nat)
    (rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (op .i32Eqz :: rest) l (b32 true :: st) =
      hRun host k rest l (.i32v 0 :: st) := by
  simp [op, b32, hRun_b, step1, eraseI, wRunF]

theorem hRun_ifThen_btrue_test (host : HostTbl) (k : Nat)
    (body rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (.ifThen body :: rest) l (b32 true :: st) =
      match hRun host k body l st with
      | some (.ok l' st'') => hRun host k rest l' st''
      | some (.br 0 l' _) => hRun host k rest l' st
      | some (.br (d + 1) l' st'') => some (.br d l' st'')
      | some (.ret v) => some (.ret v)
      | none => none := by
  simp only [hRun, b32]
  rfl

theorem hRun_ifThen_bfalse_test (host : HostTbl) (k : Nat)
    (body rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (.ifThen body :: rest) l (b32 false :: st) =
      hRun host k rest l st := by
  simp [hRun, b32]

theorem hRun_ifThen_one_test (host : HostTbl) (k : Nat)
    (body rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (.ifThen body :: rest) l (.i32v 1 :: st) =
      match hRun host k body l st with
      | some (.ok l' st'') => hRun host k rest l' st''
      | some (.br 0 l' _) => hRun host k rest l' st
      | some (.br (d + 1) l' st'') => some (.br d l' st'')
      | some (.ret v) => some (.ret v)
      | none => none := by
  simp only [hRun]
  rfl

theorem hRun_ifThen_zero_test (host : HostTbl) (k : Nat)
    (body rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (.ifThen body :: rest) l (.i32v 0 :: st) =
      hRun host k rest l st := by
  simp only [hRun]
  rfl

@[simp] theorem hRun_isNull_struct_test (host : HostTbl) (k ty : Nat)
    (fs : List WVal) (rest : List HI) (l st : List WVal) :
    hRun host (k + 1) (isNull :: rest) l (.structv ty fs :: st) =
      hRun host k rest l (b32 false :: st) := by
  simp [isNull, op, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_i32Eq_test (host : HostTbl) (k : Nat)
    (rest : List HI) (l st : List WVal) (a b : Int) :
    hRun host (k + 1) (op .i32Eq :: rest) l (.i32v b :: .i32v a :: st) =
      hRun host k rest l (b32 (a = b) :: st) := by
  simp [op, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_call2_test (host : HostTbl) (k f : Nat) (rest : List HI)
    (l st : List WVal) (a b r : WVal) (g : List WVal → Option WVal)
    (hf : host f = some (2, g)) (hg : g [a, b] = some r) :
    hRun host (k + 1) (.b (.op (.call f)) :: rest) l (b :: a :: st) =
      hRun host k rest l (r :: st) := by
  simp [hRun_b, step1, eraseI, wRunF, popArgs_two', hf, hg]

@[simp] theorem hRun_structNew2_test (host : HostTbl) (k ty : Nat)
    (rest : List HI) (l st : List WVal) (a b : WVal) :
    hRun host (k + 1) (.b (.op (.structNew ty 2)) :: rest) l (b :: a :: st) =
      hRun host k rest l (.structv ty [a, b] :: st) := by
  simp [hRun_b, step1, eraseI, wRunF, popArgs_two']

@[simp] theorem hRun_i32Mask_test (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (hx : inI32 x = true) (hy : inI32 y = true) :
    hRun host (k + 1) (.i32Mask :: rest) l (.i32v y :: .i32v x :: st) =
      hRun host k rest l
        (.i32v ((BitVec.ofInt 32 x) &&& (BitVec.ofInt 32 y)).toInt :: st) := by
  simp [hRun, hx, hy]

@[simp] theorem hRun_call1_test (host : HostTbl) (k f : Nat) (rest : List HI)
    (l st : List WVal) (x r : WVal) (g : List WVal → Option WVal)
    (hf : host f = some (1, g)) (hg : g [x] = some r) :
    hRun host (k + 1) (.b (.op (.call f)) :: rest) l (x :: st) =
      hRun host k rest l (r :: st) := by
  simp [hRun_b, step1, eraseI, wRunF, popArgs, hf, hg]

@[simp] theorem hRun_ag_test (host : HostTbl) (k ty : Nat) (rest : List HI)
    (l st : List WVal) (es : List WVal) (i : Int) (v : WVal)
    (hi : 0 ≤ i) (hget : es[i.toNat]? = some v) :
    hRun host (k + 1) (ag ty :: rest) l (.i32v i :: .arr ty es :: st) =
      hRun host k rest l (v :: st) := by
  simp [ag, op, hRun_b, step1, eraseI, wRunF, hi, hget]

def defaultWord (M : MCtx) : Ty → WVal
  | .int => .null
  | .bool => .i32v 0
  | .record tid => if M.isWord tid then .i64v 0 else .null
  | .float => .f64v 0
  | _ => .null

def missWord (M : MCtx) (L : Layout) (v : Ty) : WVal :=
  .structv L.optionTy [.i32v 0, defaultWord M v]

def someWord (L : Layout) (w : WVal) : WVal :=
  .structv L.optionTy [.i32v 1, w]

def loopLocals (L : Layout) (T : AverCert.MapPhysical.Table WVal)
    (q : Int) (home idx : Nat) : List WVal :=
  [mapWord L T, carrierSmall L.carrier q, .i32v T.cap, .i32v (T.cap - 1),
   .i32v idx, .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i)),
   .arr L.valuesTy (List.ofFn T.values), .null, .i32v home,
   .arr L.hashesTy (List.ofFn fun i => .i32v (T.hashes i).toInt),
   .i32v (AverCert.MapPhysical.intSmallHash q).toInt]

/-- Two runs agree when their code and locals do. Closing that with `rfl` on the
whole runs makes a kernel unfold the interpreter instead of comparing parts. -/
theorem hRun_same_parts (host : HostTbl) (k : Nat) {code code' : List HI}
    {l l' : List WVal} (hcode : code = code') (hl : l = l') :
    hRun host k code l [] = hRun host k code' l' [] := by
  rw [hcode, hl]

theorem enter_test (M : MCtx) (L : Layout) (v : Ty)
    (T : AverCert.MapPhysical.Table WVal) (q : Int)
    (bits : Nat) (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (hq : -(2 ^ 63 : Int) ≤ q ∧ q < 2 ^ 63) :
    let args := [mapWord L T, carrierSmall L.carrier q]
    let locals := args ++ (getCode M L v).helper.locals.map LTy.dflt
    let home := (AverCert.MapPhysical.intSmallHash q).toNat % T.cap
    hRun (dependencies L) (getFuel args) (getCode M L v).body locals [] =
      hRun (dependencies L) ((26 + (T.cap - 1) + 72) + 1)
        [.block [.loop (getLoop M L v)], .unreachable]
        ((loopLocals L T q home home).set 7 .null) [] := by
  dsimp only
  have hpos : 0 < T.cap := T.positive
  have hcap31 : T.cap < 2147483648 := by rw [hcap]; exact Nat.pow_lt_pow_right (by decide) hbits
  obtain ⟨cap0, hcap0⟩ : ∃ n, T.cap = n + 1 := by
    exact Nat.exists_eq_succ_of_ne_zero (Nat.ne_of_gt hpos)
  have hmask : inI32 (T.cap - 1) = true := by
    rw [hcap0]
    simp [inI32]
    omega
  have hcapword : inI32 T.cap = true := by
    rw [hcap0]
    simp [inI32]
    omega
  have hhash := hashWrapper_small L q hq
  have hdepHash : dependencies L L.keyHash =
      some (1, (hashWrapper L).run
        (oneHost L.intHash 1 ((intHashCode L).run noHost 128)) 8) := by
    simp [dependencies]
  let H := AverCert.MapPhysical.intSmallHash q
  let home := H.toNat % T.cap
  have hhome : home < T.cap := Nat.mod_lt _ hpos
  have hmaskNat :
      ((BitVec.ofInt 32 H.toInt) &&& (BitVec.ofInt 32 (T.cap - 1))).toNat = home := by
    rw [BitVec.ofInt_toInt]
    rw [show (BitVec.ofInt 32 (T.cap - 1)) = BitVec.ofNat 32 (T.cap - 1) by
      rw [hcap0]
      simp]
    simpa [home, hcap] using
      (AverCert.MapPhysical.word_mask_is_mod H.toNat bits (by omega))
  have hmaskInt :
      ((BitVec.ofInt 32 H.toInt) &&& (BitVec.ofInt 32 (T.cap - 1))).toInt = (home : Int) := by
    let z := (BitVec.ofInt 32 H.toInt) &&& (BitVec.ofInt 32 (T.cap - 1))
    have hz : z.toNat = home := hmaskNat
    rw [BitVec.toInt_eq_toNat_of_lt (x := z) (by rw [hz]; omega), hz]
  have hHashWord : inI32 H.toInt = true := by
    rw [inI32_iff_range_test]
    simpa using And.intro (BitVec.le_toInt H) (BitVec.toInt_lt (x := H))
  dsimp only [getFuel, mapWord, getCode, Code.run]
  have hposI : (0 : Int) < T.cap := by omega
  rw [if_pos hposI]
  simp only [Int.toNat_natCast, Code.helper, List.flatMap_cons, List.flatMap_nil,
    List.replicate_one, List.map_append, List.map_cons, List.map_nil, LTy.dflt]
  rw [show T.cap + 128 = (T.cap + 127) + 1 by omega, hRun_lg' (v := mapWord L T) (h := by rfl)]
  simp only [mapWord]
  rw [show T.cap + 127 = (T.cap + 126) + 1 by omega, hRun_sg' (v := .null) (h := by rfl)]
  rw [show T.cap + 126 = (T.cap + 125) + 1 by omega, hRun_isNull_null']
  rw [show T.cap + 125 = (T.cap + 124) + 1 by omega, hRun_i32Eqz_true_test]
  rw [show T.cap + 124 = (T.cap + 123) + 1 by omega, hRun_ifThen]
  simp only [b32, ↓reduceIte]
  rw [show T.cap + 123 = (T.cap + 122) + 1 by omega, hRun_lg' (v := mapWord L T) (h := by rfl)]
  simp only [mapWord]
  rw [show T.cap + 122 = (T.cap + 121) + 1 by omega,
    hRun_sg' (v := .i32v T.cap) (h := by rfl)]
  rw [show T.cap + 121 = (T.cap + 120) + 1 by omega, hRun_ls']
  rw [show T.cap + 120 = (T.cap + 119) + 1 by omega, hRun_lg' (v := .i32v T.cap) (h := by rfl)]
  rw [show T.cap + 119 = (T.cap + 118) + 1 by omega, hRun_i32c_test]
  rw [show T.cap + 118 = (T.cap + 117) + 1 by omega,
    hRun_i32Sub_test (h := hmask)]
  rw [show T.cap + 117 = (T.cap + 116) + 1 by omega, hRun_ls']
  rw [show T.cap + 116 = (T.cap + 115) + 1 by omega, hRun_lg' (v := mapWord L T) (h := by rfl)]
  simp only [mapWord]
  rw [show T.cap + 115 = (T.cap + 114) + 1 by omega,
    hRun_sg' (v := .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i))) (h := by rfl)]
  rw [show T.cap + 114 = (T.cap + 113) + 1 by omega, hRun_ls']
  rw [show T.cap + 113 = (T.cap + 112) + 1 by omega, hRun_lg' (v := mapWord L T) (h := by rfl)]
  simp only [mapWord]
  rw [show T.cap + 112 = (T.cap + 111) + 1 by omega,
    hRun_sg' (v := .arr L.valuesTy (List.ofFn T.values)) (h := by rfl)]
  rw [show T.cap + 111 = (T.cap + 110) + 1 by omega, hRun_ls']
  rw [show T.cap + 110 = (T.cap + 109) + 1 by omega, hRun_lg' (v := mapWord L T) (h := by rfl)]
  simp only [mapWord]
  rw [show T.cap + 109 = (T.cap + 108) + 1 by omega,
    hRun_sg' (v := .arr L.hashesTy (List.ofFn fun i => .i32v (T.hashes i).toInt)) (h := by rfl)]
  rw [show T.cap + 108 = (T.cap + 107) + 1 by omega, hRun_ls']
  rw [show T.cap + 107 = (T.cap + 106) + 1 by omega,
    hRun_lg' (v := carrierSmall L.carrier q) (h := by rfl)]
  simp only [call, op]
  rw [show T.cap + 106 = (T.cap + 105) + 1 by omega,
    hRun_call1_test (g := (hashWrapper L).run
      (oneHost L.intHash 1 ((intHashCode L).run noHost 128)) 8)
      (r := .i32v H.toInt) (hf := hdepHash) (hg := by simpa [H] using hhash)]
  rw [show T.cap + 105 = (T.cap + 104) + 1 by omega, hRun_ls']
  rw [show T.cap + 104 = (T.cap + 103) + 1 by omega,
    hRun_lg' (v := .i32v H.toInt) (h := by rfl)]
  rw [show T.cap + 103 = (T.cap + 102) + 1 by omega,
    hRun_lg' (v := .i32v (T.cap - 1)) (h := by rfl)]
  rw [show T.cap + 102 = (T.cap + 101) + 1 by omega,
    hRun_i32Mask_test (hx := hHashWord) (hy := hmask)]
  rw [hmaskInt]
  rw [show T.cap + 101 = (T.cap + 100) + 1 by omega, hRun_ls']
  rw [show T.cap + 100 = (T.cap + 99) + 1 by omega,
    hRun_lg' (v := .i32v home) (h := by rfl)]
  rw [show T.cap + 99 = (T.cap + 98) + 1 by omega, hRun_ls']
  have hfuel : T.cap + 98 = (26 + (T.cap - 1) + 72) + 1 := by omega
  rw [hfuel]
  refine hRun_same_parts _ _ rfl ?_
  simp only [loopLocals, mapWord, List.set]
  rfl

theorem miss_run_early (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) :
    hRun host (k + 10) (miss M L v ++ rest) l st = some (.ret (missWord M L v)) := by
  cases v <;> simp [Ty.hasDefault, miss, defaultWord, missWord, dfltB, op, i32c,
    hRun_b, step1, eraseI, wRunF, hRun_ret, popArgs_two'] at hv ⊢
  split <;> simp_all [hRun_b, step1, eraseI, wRunF, hRun_ret, popArgs_two']

theorem hitInner_test (M : MCtx) (L : Layout) (v : Ty)
    (T : AverCert.MapPhysical.Table WVal) (q : Int) (home idx : Nat)
    (hi : idx < T.cap) (scratch : WVal) (k : Nat) :
    hRun (dependencies L) (k + 10)
      [i32c 1, lg 6, lg 4, ag L.valuesTy, op (.structNew L.optionTy 2), .ret]
      ((loopLocals L T q home idx).set 7 scratch) [] =
        some (.ret (someWord L (T.values ⟨idx, hi⟩))) := by
  have hvalue : (List.ofFn T.values)[idx]? = some (T.values ⟨idx, hi⟩) := by
    simp [hi]
  unfold loopLocals someWord
  simp only [List.set]
  rw [show k + 10 = (k + 9) + 1 by omega, hRun_i32c_test]
  rw [show k + 9 = (k + 8) + 1 by omega,
    hRun_lg' (v := .arr L.valuesTy (List.ofFn T.values)) (h := by rfl)]
  rw [show k + 8 = (k + 7) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 7 = (k + 6) + 1 by omega,
    hRun_ag_test (v := T.values ⟨idx, hi⟩) (hi := by omega)
      (hget := by simpa using hvalue)]
  simp only [op]
  rw [show k + 6 = (k + 5) + 1 by omega, hRun_structNew2_test]
  rw [show k + 5 = (k + 4) + 1 by omega, hRun_ret]

theorem tailContinue_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (q : Int) (home idx bits : Nat) (hi : idx < T.cap)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31) (scratch : WVal) (k : Nat) :
    let next := (idx + 1) % T.cap
    hRun (dependencies L) (k + 20)
      [lg 4, i32c 1, .i32Add, lg 3, .i32Mask, ls 4,
       lg 4, lg 8, op .i32Eq, .ifThen (miss M L v), .br 0]
      ((loopLocals L T q home idx).set 7 scratch) [] =
      if next = home then some (.ret (missWord M L v))
      else some (.br 0 ((loopLocals L T q home next).set 7 scratch) []) := by
  dsimp only
  let next := (idx + 1) % T.cap
  have hpos : 0 < T.cap := T.positive
  have hcap31 : T.cap < 2147483648 := by
    rw [hcap]
    exact Nat.pow_lt_pow_right (by decide) hbits
  have hadd : inI32 (idx + 1) = true := by
    rw [inI32_iff_range_test]
    omega
  have hmaskWord : inI32 (T.cap - 1) = true := by
    obtain ⟨c, hc⟩ : ∃ c, T.cap = c + 1 :=
      Nat.exists_eq_succ_of_ne_zero (Nat.ne_of_gt hpos)
    rw [hc]
    simp [inI32]
    omega
  have hmaskNat :
      ((BitVec.ofInt 32 (idx + 1)) &&& (BitVec.ofInt 32 (T.cap - 1))).toNat = next := by
    obtain ⟨c, hc⟩ : ∃ c, T.cap = c + 1 :=
      Nat.exists_eq_succ_of_ne_zero (Nat.ne_of_gt hpos)
    rw [show (idx : Int) + 1 = ((idx + 1 : Nat) : Int) by omega]
    rw [BitVec.ofInt_natCast]
    rw [show BitVec.ofInt 32 (T.cap - 1) = BitVec.ofNat 32 (T.cap - 1) by
      rw [hc]
      simp]
    simpa [next, hcap] using
      (AverCert.MapPhysical.word_mask_is_mod (idx + 1) bits (by omega))
  have hnext : next < T.cap := Nat.mod_lt _ hpos
  have hmaskInt :
      ((BitVec.ofInt 32 (idx + 1)) &&& (BitVec.ofInt 32 (T.cap - 1))).toInt =
        (next : Int) := by
    let z := (BitVec.ofInt 32 (idx + 1)) &&& (BitVec.ofInt 32 (T.cap - 1))
    have hz : z.toNat = next := hmaskNat
    rw [BitVec.toInt_eq_toNat_of_lt (x := z) (by rw [hz]; omega), hz]
  rw [show k + 20 = (k + 19) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by simp [loopLocals])]
  rw [show k + 19 = (k + 18) + 1 by omega, hRun_i32c_test]
  rw [show k + 18 = (k + 17) + 1 by omega, hRun_i32Add_test (h := hadd)]
  rw [show k + 17 = (k + 16) + 1 by omega,
    hRun_lg' (v := .i32v (T.cap - 1)) (h := by simp [loopLocals])]
  rw [show k + 16 = (k + 15) + 1 by omega,
    hRun_i32Mask_test (hx := hadd) (hy := hmaskWord)]
  rw [hmaskInt]
  rw [show k + 15 = (k + 14) + 1 by omega, hRun_ls']
  rw [show k + 14 = (k + 13) + 1 by omega,
    hRun_lg' (v := .i32v next) (h := by simp [loopLocals])]
  rw [show k + 13 = (k + 12) + 1 by omega,
    hRun_lg' (v := .i32v home) (h := by simp [loopLocals])]
  rw [show k + 12 = (k + 11) + 1 by omega, hRun_i32Eq_test]
  by_cases hw : next = home
  · have hwI : (next : Int) = (home : Int) := by omega
    simp only [hw, hwI, decide_true, ite_true]
    rw [show k + 11 = (k + 10) + 1 by omega, hRun_ifThen_btrue_test]
    have hm : hRun (dependencies L) (k + 10) (miss M L v)
        (((loopLocals L T q home idx).set 7 scratch).set 4 (.i32v home)) [] =
          some (.ret (missWord M L v)) := by
      simpa using (miss_run_early M L v hv (dependencies L) k []
        (((loopLocals L T q home idx).set 7 scratch).set 4 (.i32v home)) [])
    rw [hm]
    simp [hw]
    exact hw
  · have hwI : (next : Int) ≠ (home : Int) := by omega
    simp only [hw, decide_eq_false hwI, ite_false]
    rw [show k + 11 = (k + 10) + 1 by omega, hRun_ifThen_bfalse_test]
    rw [show k + 10 = (k + 9) + 1 by omega, hRun_br]
    simp [loopLocals, List.set, hw, next]

theorem eqMissBody_test (L : Layout) (T : AverCert.MapPhysical.Table WVal)
    (q stored : Int) (home idx : Nat) (scratch : WVal)
    (hroles : L.keyEq ≠ L.keyHash) (hne : stored ≠ q) (k : Nat) :
    hRun (dependencies L) (k + 10)
      [lg 7, sg L.keyBox 0, lg 1, call L.keyEq,
       .ifThen [i32c 1, lg 6, lg 4, ag L.valuesTy,
         op (.structNew L.optionTy 2), .ret]]
      ((loopLocals L T q home idx).set 7
        (.structv L.keyBox [carrierSmall L.carrier stored])) [] =
      some (.ok ((loopLocals L T q home idx).set 7
        (.structv L.keyBox [carrierSmall L.carrier stored])) []) := by
  let eqSem := (eqWrapper L).run
    (oneHost L.intEq 2 ((intEqCode L).run noHost 64)) 8
  have hdepEq : dependencies L L.keyEq = some (2, eqSem) := by
    simp [dependencies, eqSem, hroles]
  have heq : eqSem [carrierSmall L.carrier stored, carrierSmall L.carrier q] =
      some (.i32v 0) := by
    simpa [eqSem, hne] using eqWrapper_small L stored q
  rw [show k + 10 = (k + 9) + 1 by omega,
    hRun_lg' (v := .structv L.keyBox [carrierSmall L.carrier stored])
      (h := by simp [loopLocals])]
  rw [show k + 9 = (k + 8) + 1 by omega,
    hRun_sg' (v := carrierSmall L.carrier stored) (h := by rfl)]
  rw [show k + 8 = (k + 7) + 1 by omega,
    hRun_lg' (v := carrierSmall L.carrier q) (h := by simp [loopLocals])]
  simp only [call, op]
  rw [show k + 7 = (k + 6) + 1 by omega,
    hRun_call2_test (g := eqSem) (r := .i32v 0) (hf := hdepEq) (hg := heq)]
  rw [show k + 6 = (k + 5) + 1 by omega, hRun_ifThen_zero_test]
  rw [show k + 5 = (k + 4) + 1 by omega, hRun_nil]

theorem miss_run_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) :
    hRun host (k + 10) (miss M L v ++ rest) l st = some (.ret (missWord M L v)) := by
  cases v <;> simp [Ty.hasDefault, miss, defaultWord, missWord, dfltB, op, i32c,
    hRun_b, step1, eraseI, wRunF, hRun_ret, popArgs_two'] at hv ⊢
  split <;> simp_all [hRun_b, step1, eraseI, wRunF, hRun_ret, popArgs_two']

example {n : Nat} (f : Fin n → WVal) (i : Fin n) :
    (List.ofFn f)[i.val]? = some (f i) := by simp

theorem getLoop_none_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (q : Int) (home idx : Nat) (scratch : WVal) (hi : idx < T.cap)
    (hk : T.keys ⟨idx, hi⟩ = none) (k : Nat) :
    hRun (dependencies L) (k + 17) (getLoop M L v)
      ((loopLocals L T q home idx).set 7 scratch) [] = some (.ret (missWord M L v)) := by
  have hget : (List.ofFn fun i => keyCell L (T.keys i))[idx]? = some .null := by
    rw [show idx = (⟨idx, hi⟩ : Fin T.cap).val by rfl]
    simp [keyCell, hk, hi]
  unfold getLoop loopLocals
  simp only [List.set]
  rw [show k + 17 = (k + 16) + 1 by omega,
    hRun_lg' (v := .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i))) (h := by rfl)]
  rw [show k + 16 = (k + 15) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 15 = (k + 14) + 1 by omega,
    hRun_ag_test (v := .null) (hi := by omega) (hget := by simpa using hget)]
  rw [show k + 14 = (k + 13) + 1 by omega, hRun_ls']
  rw [show k + 13 = (k + 12) + 1 by omega,
    hRun_lg' (v := .null) (h := by rfl)]
  rw [show k + 12 = (k + 11) + 1 by omega, hRun_isNull_null']
  rw [show k + 11 = (k + 10) + 1 by omega, hRun_ifThen_btrue_test]
  have hm : hRun (dependencies L) (k + 10) (miss M L v)
      ((loopLocals L T q home idx).set 7 .null) [] =
        some (.ret (missWord M L v)) := by
    simpa using (miss_run_test M L v hv (dependencies L) k []
      ((loopLocals L T q home idx).set 7 .null) [])
  simp only [loopLocals, List.set] at hm
  simp only [List.set]
  rw [hm]

theorem getLoop_hit_test (M : MCtx) (L : Layout) (v : Ty)
    (T : AverCert.MapPhysical.Table WVal) (q : Int) (home idx : Nat) (scratch : WVal)
    (hi : idx < T.cap) (hk : T.keys ⟨idx, hi⟩ = some q)
    (hh : T.hashes ⟨idx, hi⟩ = AverCert.MapPhysical.intSmallHash q)
    (hroles : L.keyEq ≠ L.keyHash) (k : Nat) :
    hRun (dependencies L) (k + 50) (getLoop M L v)
      ((loopLocals L T q home idx).set 7 scratch) [] =
        some (.ret (someWord L (T.values ⟨idx, hi⟩))) := by
  let H := AverCert.MapPhysical.intSmallHash q
  have hkey : (List.ofFn fun i => keyCell L (T.keys i))[idx]? =
      some (.structv L.keyBox [carrierSmall L.carrier q]) := by
    rw [show idx = (⟨idx, hi⟩ : Fin T.cap).val by rfl]
    simp [keyCell, hk, hi]
  have hhashes : (List.ofFn fun i => WVal.i32v (T.hashes i).toInt)[idx]? =
      some (WVal.i32v H.toInt) := by
    rw [show idx = (⟨idx, hi⟩ : Fin T.cap).val by rfl]
    simp [hh, hi, H]
  have hvalue : (List.ofFn T.values)[idx]? = some (T.values ⟨idx, hi⟩) := by
    simp [hi]
  let eqSem := (eqWrapper L).run
    (oneHost L.intEq 2 ((intEqCode L).run noHost 64)) 8
  have hdepEq : dependencies L L.keyEq = some (2, eqSem) := by
    simp [dependencies, eqSem, hroles]
  have heq : eqSem [carrierSmall L.carrier q, carrierSmall L.carrier q] =
      some (.i32v 1) := by
    simpa [eqSem] using eqWrapper_small L q q
  unfold getLoop loopLocals
  simp only [List.set]
  rw [show k + 50 = (k + 49) + 1 by omega,
    hRun_lg' (v := .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i))) (h := by rfl)]
  rw [show k + 49 = (k + 48) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 48 = (k + 47) + 1 by omega,
    hRun_ag_test (v := .structv L.keyBox [carrierSmall L.carrier q])
      (hi := by omega) (hget := by simpa using hkey)]
  rw [show k + 47 = (k + 46) + 1 by omega, hRun_ls']
  rw [show k + 46 = (k + 45) + 1 by omega,
    hRun_lg' (v := .structv L.keyBox [carrierSmall L.carrier q]) (h := by rfl)]
  rw [show k + 45 = (k + 44) + 1 by omega, hRun_isNull_struct_test]
  rw [show k + 44 = (k + 43) + 1 by omega, hRun_ifThen_bfalse_test]
  rw [show k + 43 = (k + 42) + 1 by omega,
    hRun_lg' (v := .arr L.hashesTy (List.ofFn fun i => .i32v (T.hashes i).toInt)) (h := by rfl)]
  rw [show k + 42 = (k + 41) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 41 = (k + 40) + 1 by omega,
    hRun_ag_test (v := .i32v H.toInt) (hi := by omega) (hget := by simpa using hhashes)]
  rw [show k + 40 = (k + 39) + 1 by omega,
    hRun_lg' (v := .i32v H.toInt) (h := by rfl)]
  rw [show k + 39 = (k + 38) + 1 by omega, hRun_i32Eq_test]
  simp only [decide_true]
  rw [show k + 38 = (k + 37) + 1 by omega, hRun_ifThen_btrue_test]
  rw [show k + 37 = (k + 36) + 1 by omega,
    hRun_lg' (v := .structv L.keyBox [carrierSmall L.carrier q]) (h := by rfl)]
  rw [show k + 36 = (k + 35) + 1 by omega,
    hRun_sg' (v := carrierSmall L.carrier q) (h := by rfl)]
  rw [show k + 35 = (k + 34) + 1 by omega,
    hRun_lg' (v := carrierSmall L.carrier q) (h := by rfl)]
  simp only [call, op]
  rw [show k + 34 = (k + 33) + 1 by omega,
    hRun_call2_test (g := eqSem) (r := .i32v 1) (hf := hdepEq) (hg := heq)]
  rw [show k + 33 = (k + 32) + 1 by omega, hRun_ifThen_one_test]
  have hm := hitInner_test M L v T q home idx hi
    (.structv L.keyBox [carrierSmall L.carrier q]) (k + 22)
  rw [show k + 22 + 10 = k + 32 by omega] at hm
  simp only [loopLocals, List.set, op] at hm
  simp only [List.set]
  rw [hm]

theorem getLoop_continue2_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (q stored : Int) (home idx bits : Nat) (scratch : WVal) (hi : idx < T.cap)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (hk : T.keys ⟨idx, hi⟩ = some stored)
    (hh : T.hashes ⟨idx, hi⟩ = AverCert.MapPhysical.intSmallHash stored)
    (hne : stored ≠ q) (hroles : L.keyEq ≠ L.keyHash) (k : Nat) :
    let next := (idx + 1) % T.cap
    hRun (dependencies L) (k + 70) (getLoop M L v)
      ((loopLocals L T q home idx).set 7 scratch) [] =
      if next = home then some (.ret (missWord M L v))
      else some (.br 0 ((loopLocals L T q home next).set 7
        (.structv L.keyBox [carrierSmall L.carrier stored])) []) := by
  dsimp only
  let Hq := AverCert.MapPhysical.intSmallHash q
  let Hk := AverCert.MapPhysical.intSmallHash stored
  let next := (idx + 1) % T.cap
  have hkey : (List.ofFn fun i => keyCell L (T.keys i))[idx]? =
      some (.structv L.keyBox [carrierSmall L.carrier stored]) := by
    rw [show idx = (⟨idx, hi⟩ : Fin T.cap).val by rfl]
    simp [keyCell, hk, hi]
  have hhashes : (List.ofFn fun i => WVal.i32v (T.hashes i).toInt)[idx]? =
      some (.i32v Hk.toInt) := by
    rw [show idx = (⟨idx, hi⟩ : Fin T.cap).val by rfl]
    simp [hh, hi, Hk]
  unfold getLoop loopLocals
  simp only [List.set]
  rw [show k + 70 = (k + 69) + 1 by omega,
    hRun_lg' (v := .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i))) (h := by rfl)]
  rw [show k + 69 = (k + 68) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 68 = (k + 67) + 1 by omega,
    hRun_ag_test (v := .structv L.keyBox [carrierSmall L.carrier stored])
      (hi := by omega) (hget := by simpa using hkey)]
  rw [show k + 67 = (k + 66) + 1 by omega, hRun_ls']
  rw [show k + 66 = (k + 65) + 1 by omega,
    hRun_lg' (v := .structv L.keyBox [carrierSmall L.carrier stored]) (h := by rfl)]
  rw [show k + 65 = (k + 64) + 1 by omega, hRun_isNull_struct_test]
  rw [show k + 64 = (k + 63) + 1 by omega, hRun_ifThen_bfalse_test]
  rw [show k + 63 = (k + 62) + 1 by omega,
    hRun_lg' (v := .arr L.hashesTy (List.ofFn fun i => .i32v (T.hashes i).toInt)) (h := by rfl)]
  rw [show k + 62 = (k + 61) + 1 by omega,
    hRun_lg' (v := .i32v idx) (h := by rfl)]
  rw [show k + 61 = (k + 60) + 1 by omega,
    hRun_ag_test (v := .i32v Hk.toInt) (hi := by omega)
      (hget := by simpa using hhashes)]
  rw [show k + 60 = (k + 59) + 1 by omega,
    hRun_lg' (v := .i32v Hq.toInt) (h := by rfl)]
  rw [show k + 59 = (k + 58) + 1 by omega, hRun_i32Eq_test]
  by_cases hhash : Hk.toInt = Hq.toInt
  · simp only [hhash, decide_true]
    rw [show k + 58 = (k + 57) + 1 by omega, hRun_ifThen_btrue_test]
    have heq := eqMissBody_test L T q stored home idx scratch hroles hne (k + 47)
    rw [show k + 47 + 10 = k + 57 by omega] at heq
    simp only [loopLocals, List.set] at heq
    simp only [List.set]
    rw [heq]
    have ht := tailContinue_test M L v hv T q home idx bits hi hcap hbits
      (.structv L.keyBox [carrierSmall L.carrier stored]) (k + 37)
    rw [show k + 37 + 20 = k + 57 by omega] at ht
    simpa [loopLocals, List.set, next] using ht
  · have hhash' : Hk.toInt ≠ Hq.toInt := hhash
    simp only [hhash', decide_false]
    rw [show k + 58 = (k + 57) + 1 by omega, hRun_ifThen_bfalse_test]
    have ht := tailContinue_test M L v hv T q home idx bits hi hcap hbits
      (.structv L.keyBox [carrierSmall L.carrier stored]) (k + 37)
    rw [show k + 37 + 20 = k + 57 by omega] at ht
    simpa [loopLocals, List.set, next] using ht

def probeWord (M : MCtx) (L : Layout) (v : Ty) : Option WVal → WVal
  | none => missWord M L v
  | some w => someWord L w

theorem getLoop_body_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (q : Int) (home idx bits : Nat) (scratch : WVal) (hi : idx < T.cap)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) (k : Nat) :
    hRun (dependencies L) (k + 70) (getLoop M L v)
      ((loopLocals L T q home idx).set 7 scratch) [] =
      match T.keys ⟨idx, hi⟩ with
      | none => some (HOut.ret (missWord M L v))
      | some stored =>
        if stored = q then some (.ret (someWord L (T.values ⟨idx, hi⟩)))
        else
          let next := (idx + 1) % T.cap
          if next = home then some (.ret (missWord M L v))
          else some (.br 0 ((loopLocals L T q home next).set 7
            (.structv L.keyBox [carrierSmall L.carrier stored])) []) := by
  cases hk : T.keys ⟨idx, hi⟩ with
  | none =>
      have hb := getLoop_none_test M L v hv T q home idx scratch hi hk (k + 53)
      rw [show k + 53 + 17 = k + 70 by omega] at hb
      rw [hb]
  | some stored =>
      by_cases heq : stored = q
      · subst stored
        have hh := R.cached ⟨idx, hi⟩ q hk
        have hb := getLoop_hit_test M L v T q home idx scratch hi hk hh hroles (k + 20)
        rw [show k + 20 + 50 = k + 70 by omega] at hb
        rw [hb]
        simp
      · have hh := R.cached ⟨idx, hi⟩ stored hk
        have hb := getLoop_continue2_test M L v hv T q stored home idx bits scratch hi
          hcap hbits hk hh heq hroles k
        dsimp only at hb
        rw [hb]
        simp [heq]


theorem lastOutcome_probe_test (M : MCtx) (L : Layout) (v : Ty)
    (T : AverCert.MapPhysical.Table WVal) (q : Int) (d : Nat)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hspan : d + 1 = T.cap) :
    let H := AverCert.MapPhysical.intSmallHash q
    let home := H.toNat % T.cap
    let i := AverCert.MapPhysical.slotAt T H d
    (match T.keys i with
      | none => some (.ret (missWord M L v))
      | some stored =>
        if stored = q then some (HOut.ret (someWord L (T.values i)))
        else
          let next := (i.val + 1) % T.cap
          if next = home then some (HOut.ret (missWord M L v))
          else some (HOut.br 0 ((loopLocals L T q home next).set 7
            (.structv L.keyBox [carrierSmall L.carrier stored])) [])) =
      some (HOut.ret (probeWord M L v
        (AverCert.MapPhysical.probe AverCert.MapPhysical.intSmallHash T q 1 d))) := by
  dsimp only
  let H := AverCert.MapPhysical.intSmallHash q
  let home := H.toNat % T.cap
  let i := AverCert.MapPhysical.slotAt T H d
  have hi : i.val < T.cap := i.isLt
  cases hk : T.keys i with
  | none =>
      simp [AverCert.MapPhysical.probe, i, H, hk, probeWord, missWord]
  | some stored =>
      simp only
      by_cases heq : stored = q
      · subst stored
        rw [if_pos rfl]
        have hh := R.cached i q hk
        simp [AverCert.MapPhysical.probe, i, H, hk, hh, probeWord, someWord]
      · rw [if_neg heq]
        have hnext : (i.val + 1) % T.cap = home := by
          have hd : d < T.cap := by omega
          have hw := (AverCert.MapPhysical.wrap_iff T.cap home d T.positive
            (Nat.mod_lt _ T.positive) hd).mpr (by omega)
          have hival : i.val = (H.toNat + d) % T.cap := by
            simpa only [i] using (AverCert.MapPhysical.slotAt_val T H d)
          rw [hival, AverCert.MapPhysical.next_index T.cap H.toNat d]
          simpa [H, home, Nat.add_mod] using hw
        rw [if_pos hnext]
        simp [AverCert.MapPhysical.probe, i, H, hk, heq, probeWord, missWord]

theorem getLoop_iter_probe_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (q : Int) (bits : Nat) (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    ∀ pad fuel d scratch, d + (fuel + 1) = T.cap →
      let H := AverCert.MapPhysical.intSmallHash q
      let home := H.toNat % T.cap
      let idx := (AverCert.MapPhysical.slotAt T H d).val
      hRun (dependencies L) (pad + fuel + 72) [.loop (getLoop M L v)]
        ((loopLocals L T q home idx).set 7 scratch) [] =
        some (.ret (probeWord M L v
          (AverCert.MapPhysical.probe AverCert.MapPhysical.intSmallHash T q
            (fuel + 1) d))) := by
  intro pad fuel
  induction fuel with
  | zero =>
      intro d scratch hspan
      dsimp only
      let H := AverCert.MapPhysical.intSmallHash q
      let home := H.toNat % T.cap
      let i := AverCert.MapPhysical.slotAt T H d
      have hi : i.val < T.cap := i.isLt
      rw [show pad + 0 + 72 = (pad + 71) + 1 by omega, hRun_loop]
      have hb := getLoop_body_test M L v hv T q home i.val bits scratch hi
        hcap hbits R hroles (pad + 1)
      rw [show pad + 1 + 70 = pad + 71 by omega] at hb
      rw [hb]
      have fi : (⟨i.val, hi⟩ : Fin T.cap) = i := Fin.ext rfl
      simp only [fi]
      rw [lastOutcome_probe_test M L v T q d R hspan]
  | succ fuel ih =>
      intro d scratch hspan
      dsimp only
      let H := AverCert.MapPhysical.intSmallHash q
      let home := H.toNat % T.cap
      let i := AverCert.MapPhysical.slotAt T H d
      have hi : i.val < T.cap := i.isLt
      rw [show pad + (fuel + 1) + 72 = (pad + fuel + 72) + 1 by omega, hRun_loop]
      have hb := getLoop_body_test M L v hv T q home i.val bits scratch hi
        hcap hbits R hroles (pad + fuel + 2)
      rw [show pad + fuel + 2 + 70 = pad + fuel + 72 by omega] at hb
      rw [hb]
      have fi : (⟨i.val, hi⟩ : Fin T.cap) = i := Fin.ext rfl
      simp only [fi]
      cases hk : T.keys i with
      | none =>
          simp [AverCert.MapPhysical.probe, i, H, hk, probeWord, missWord]
      | some stored =>
          simp only
          by_cases heq : stored = q
          · subst stored
            have hh := R.cached i q hk
            simp [AverCert.MapPhysical.probe, i, H, hk, hh, probeWord, someWord]
          · rw [if_neg heq]
            have hnextIdx : (i.val + 1) % T.cap =
                (AverCert.MapPhysical.slotAt T H (d + 1)).val := by
              simp only [i, AverCert.MapPhysical.slotAt_val]
              exact AverCert.MapPhysical.next_index T.cap H.toNat d
            have hnotwrap : (i.val + 1) % T.cap ≠ home := by
              intro hw
              have hd : d < T.cap := by omega
              have heqwrap : (home + (d + 1)) % T.cap = home := by
                rw [← AverCert.MapPhysical.next_index T.cap home d]
                simpa [i, AverCert.MapPhysical.slotAt_val, H, home, Nat.add_mod] using hw
              have hx := (AverCert.MapPhysical.wrap_iff T.cap home d T.positive
                (Nat.mod_lt _ T.positive) hd).mp heqwrap
              omega
            rw [if_neg hnotwrap]
            have hr := ih (d + 1)
              (.structv L.keyBox [carrierSmall L.carrier stored]) (by omega)
            dsimp only at hr
            have hr' : hRun (dependencies L) (pad + fuel + 72) [.loop (getLoop M L v)]
                ((loopLocals L T q home
                  (AverCert.MapPhysical.slotAt T H (d + 1)).val).set 7
                  (.structv L.keyBox [carrierSmall L.carrier stored])) [] =
                some (.ret (probeWord M L v
                  (AverCert.MapPhysical.probe AverCert.MapPhysical.intSmallHash T q
                    (fuel + 1) (d + 1)))) := by
              simpa [H, home] using hr
            rw [hnextIdx]
            simp only
            rw [hr']
            simp [AverCert.MapPhysical.probe, i, H, hk, heq]


end AverCert.MapHelpers
