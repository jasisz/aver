/- Exact instruction templates for current-map Small-Int lookup.

   The Big and stale branches are encoded in full. They receive no body
   correctness credit here. In particular a template pin alone is not a
   soundness theorem, and does not replace HostContracts.mapGet. -/
import ListHelpers
import MapPhysical

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

/-- Physical types and dependency indices, to be confirmed against bytes.
    Names in a wasm name section are not evidence for any of these roles. -/
structure Layout where
  mapTy : Nat
  diffTy : Nat
  keysTy : Nat
  valuesTy : Nat
  hashesTy : Nat
  keyBox : Nat
  optionTy : Nat
  carrier : Nat
  magnitude : Nat
  get : Nat
  reroot : Nat
  keyHash : Nat
  intHash : Nat
  keyEq : Nat
  intEq : Nat

/-- Preserve the actual local groups: WAT merges adjacent equal locals;
    the map emitter explicitly writes one group per local. The interpreter
    and byte encoder derive their locals from this same list. -/
structure Code where
  params : Nat
  groups : List (Nat × LTy)
  body : List HI

def Code.helper (c : Code) : HCode :=
  ⟨c.params, c.groups.flatMap (fun (n, t) => List.replicate n t), c.body⟩

def groupBytes (M : MCtx) : List (Nat × LTy) → Option (List Nat)
  | [] => some []
  | (n, t) :: rest => do
      return (← uleb32 n) ++ (← t.bytes M) ++ (← groupBytes M rest)

def Code.bytes (M : MCtx) (c : Code) : Option (List Nat) := do
  return (← uleb32 c.groups.length) ++ (← groupBytes M c.groups) ++
    (← encHL M c.body) ++ [0x0b]

def Code.run (host : HostTbl) (c : Code) (fuel : Nat) (args : List WVal) : Option WVal :=
  hCall host c.helper fuel args

def op (i : WInstr) : HI := .b (.op i)
def i32c (n : Int) : HI := op (.i32Const n)
def sg (t f : Nat) : HI := op (.structGet t f)
def ag (t : Nat) : HI := op (.arrayGet t)
def call (f : Nat) : HI := op (.call f)

/-- Primitive-key wrappers, including their empty locals vectors. -/
def hashWrapper (L : Layout) : Code :=
  ⟨1, [], [lg 0, call L.intHash]⟩

def eqWrapper (L : Layout) : Code :=
  ⟨2, [], [lg 0, lg 1, call L.intEq]⟩

/-- The Big hash arm is pinned, but is outside the Small-only run domain. -/
def bigHash (L : Layout) : List HI :=
  [i32c 5381, ls 4, lg 1, op .arrayLen, ls 3, i32c 0, ls 2,
   .block [.loop [lg 2, lg 3, .rawOp [0x4f], .brIf 1,
     lg 1, lg 2, ag L.magnitude, ls 6,
     lg 4, i32c 5, .rawOp [0x74], lg 4, .i32Add, lg 6, .wrapI64, .i32Add, ls 4,
     lg 4, i32c 5, .rawOp [0x74], lg 4, .i32Add,
       lg 6, i64c 32, .i64ShrU, .wrapI64, .i32Add, ls 4,
     lg 2, i32c 1, .i32Add, ls 2, .br 0]],
   lg 4, i32c 5, .rawOp [0x74], lg 4, .i32Add, lg 0, sg L.carrier 2, .i32Add]

def smallHashBody (L : Layout) : List HI :=
  [lg 0, sg L.carrier 0, ls 5,
   lg 5, lg 5, i64c 30, .i64ShrU, .i64Xor,
     i64c (-4658895280553007687), .i64Mul, ls 5,
   lg 5, lg 5, i64c 27, .i64ShrU, .i64Xor,
     i64c (-7723592293110705685), .i64Mul, ls 5,
   lg 5, lg 5, i64c 31, .i64ShrU, .i64Xor, .wrapI64]

/-- Whole `hash.wat`, including the uncredited Big branch. -/
def intHashCode (L : Layout) : Code :=
  ⟨1, [(1, .ref L.magnitude), (3, .i32), (2, .i64)],
    [lg 0, sg L.carrier 1, ls 1, lg 1, isNull,
     .ifElseI32 (smallHashBody L) [.dead (bigHash L)]]⟩

def bigEq (L : Layout) : List HI :=
  [lg 3, isNull, .ifElseI32 [i32c 0]
    [lg 0, sg L.carrier 2, lg 1, sg L.carrier 2, op .i32Ne,
     .ifElseI32 [i32c 0]
       [lg 2, op .arrayLen, lg 3, op .arrayLen, op .i32Ne,
        .ifElseI32 [i32c 0]
          [lg 2, op .arrayLen, ls 5, i32c 0, ls 4, i32c 1, ls 6,
           .block [.loop [lg 4, lg 5, .rawOp [0x4f], .brIf 1,
             lg 2, lg 4, ag L.magnitude, lg 3, lg 4, ag L.magnitude, op .i64Ne,
             .ifThen [i32c 0, ls 6, .br 2],
             lg 4, i32c 1, .i32Add, ls 4, .br 0]], lg 6]]]]

/-- Whole `eq.wat`. Small/Small executes signed payload equality. -/
def intEqCode (L : Layout) : Code :=
  ⟨2, [(2, .ref L.magnitude), (3, .i32)],
    [lg 0, sg L.carrier 1, ls 2, lg 1, sg L.carrier 1, ls 3, lg 2, isNull,
     .ifElseI32
       [lg 3, isNull, .ifElseI32
         [lg 0, sg L.carrier 0, lg 1, sg L.carrier 0, op .i64Eq] [i32c 0]]
       [.dead (bigEq L)]]⟩

def miss (M : MCtx) (L : Layout) (v : Ty) : List HI :=
  -- The runtime helper uses the raw Wasm default, including null for Int.
  -- `dfltB .int` is the plan emitter's boxed zero, a different byte sequence.
  let filler := if v = .int then [BI.nullOf L.carrier] else dfltB M v
  [i32c 0] ++ filler.map HI.b ++ [op (.structNew L.optionTy 2), .ret]

def getLoop (M : MCtx) (L : Layout) (v : Ty) : List HI :=
  [lg 5, lg 4, ag L.keysTy, ls 7, lg 7, isNull, .ifThen (miss M L v),
   lg 9, lg 4, ag L.hashesTy, lg 10, op .i32Eq,
   .ifThen [lg 7, sg L.keyBox 0, lg 1, call L.keyEq,
     .ifThen [i32c 1, lg 6, lg 4, ag L.valuesTy, op (.structNew L.optionTy 2), .ret]],
   lg 4, i32c 1, .i32Add, lg 3, .i32Mask, ls 4,
   lg 4, lg 8, op .i32Eq, .ifThen (miss M L v), .br 0]

def getCode (M : MCtx) (L : Layout) (v : Ty) : Code :=
  ⟨2, [(1, .i32), (1, .i32), (1, .i32), (1, .ref L.keysTy),
    (1, .ref L.valuesTy), (1, .ref L.keyBox), (1, .i32),
    (1, .ref L.hashesTy), (1, .i32)],
    [lg 0, sg L.mapTy 5, isNull, op .i32Eqz,
     .ifThen [lg 0, call L.reroot, ls 0],
     lg 0, sg L.mapTy 1, ls 2, lg 2, i32c 1, .i32Sub, ls 3,
     lg 0, sg L.mapTy 2, ls 5, lg 0, sg L.mapTy 3, ls 6,
     lg 0, sg L.mapTy 4, ls 9, lg 1, call L.keyHash, ls 10,
     lg 10, lg 3, .i32Mask, ls 4, lg 4, ls 8,
     .block [.loop (getLoop M L v)], .unreachable]⟩

/-- Callees execute their templates too. No equality/hash host contract is
    installed. Reroot has no meaning here: the current-map domain must prove
    its call unreachable, not infer correctness from a stuck execution. -/
def dependencies (L : Layout) : HostTbl :=
  let ih := (intHashCode L).run noHost 128
  let ie := (intEqCode L).run noHost 64
  let kh := (hashWrapper L).run (oneHost L.intHash 1 ih) 8
  let ke := (eqWrapper L).run (oneHost L.intEq 2 ie) 8
  fun f => if f = L.keyHash then some (1, kh)
    else if f = L.keyEq then some (2, ke) else none
/-! ## Small-Int dependency execution

The two primitive helpers below are not contracts.  Their results are derived
by executing the exact templates pinned above.  The range premise is the
credited Small representation; the encoded Big arms remain unreachable. -/

theorem inI64_iff_range (x : Int) :
    inI64 x = true ↔ -(2 ^ 63 : Int) ≤ x ∧ x < 2 ^ 63 := by
  cases x <;> simp [inI64] <;> omega

@[simp] theorem inI64_bitvec_toInt (x : BitVec 64) : inI64 x.toInt = true := by
  rw [inI64_iff_range]
  exact ⟨BitVec.le_toInt x, BitVec.toInt_lt⟩

@[simp] theorem hRun_lg' (host : HostTbl) (k i : Nat) (rest : List HI)
    (l st : List WVal) (v : WVal) (h : l[i]? = some v) :
    hRun host (k + 1) (lg i :: rest) l st = hRun host k rest l (v :: st) := by
  simp [lg, hRun_b, step1, eraseI, wRunF, h]

@[simp] theorem hRun_ls' (host : HostTbl) (k i : Nat) (rest : List HI)
    (l st : List WVal) (v : WVal) :
    hRun host (k + 1) (ls i :: rest) l (v :: st) =
      hRun host k rest (l.set i v) st := by
  simp [ls, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_sg' (host : HostTbl) (k t f : Nat) (rest : List HI)
    (l st fs : List WVal) (v : WVal) (h : fs[f]? = some v) :
    hRun host (k + 1) (sg t f :: rest) l (.structv t fs :: st) =
      hRun host k rest l (v :: st) := by
  simp [sg, op, hRun_b, step1, eraseI, wRunF, h]

@[simp] theorem hRun_i64c' (host : HostTbl) (k : Nat) (n : Int) (rest : List HI)
    (l st : List WVal) :
    hRun host (k + 1) (i64c n :: rest) l st = hRun host k rest l (.i64v n :: st) :=
  hRun_i64c host k n rest l st

@[simp] theorem hRun_isNull_null' (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) :
    hRun host (k + 1) (isNull :: rest) l (.null :: st) =
      hRun host k rest l (b32 true :: st) := by
  simp [isNull, hRun_b, step1, eraseI, wRunF]

@[simp] theorem hRun_ifElseI32_true' (host : HostTbl) (k : Nat) (t e rest : List HI)
    (l st : List WVal) :
    hRun host (k + 1) (.ifElseI32 t e :: rest) l (b32 true :: st) =
      match hRun host k t l st with
      | some (.ok l' st') => hRun host k rest l' st'
      | some (.ret v) => some (.ret v)
      | _ => none := by
  simp only [hRun, b32]
  rfl

@[simp] theorem hRun_wrap' (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x : BitVec 64) :
    hRun host (k + 1) (.wrapI64 :: rest) l (.i64v x.toInt :: st) =
      hRun host k rest l (.i32v (wrapI32 x.toInt) :: st) := by
  simp [hRun]

@[simp] theorem hRun_xor_int' (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (hx : inI64 x = true) (hy : inI64 y = true) :
    hRun host (k + 1) (.i64Xor :: rest) l (.i64v y :: .i64v x :: st) =
      hRun host k rest l
        (.i64v ((BitVec.ofInt 64 x) ^^^ (BitVec.ofInt 64 y)).toInt :: st) := by
  simp [hRun, hx, hy]

@[simp] theorem hRun_shr_int' (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x : Int) (n : Nat) (hx : inI64 x = true) (hn : n < 64) :
    hRun host (k + 1) (.i64ShrU :: rest) l (.i64v n :: .i64v x :: st) =
      hRun host k rest l (.i64v ((BitVec.ofInt 64 x) >>> n).toInt :: st) := by
  have hnword : inI64 (n : Int) = true := (inI64_iff_range _).mpr (by omega)
  simp [hRun, hx, hnword, hn, Nat.mod_eq_of_lt]

@[simp] theorem hRun_mul_int' (host : HostTbl) (k : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (hx : inI64 x = true) (hy : inI64 y = true) :
    hRun host (k + 1) (.i64Mul :: rest) l (.i64v y :: .i64v x :: st) =
      hRun host k rest l
        (.i64v ((BitVec.ofInt 64 x) * (BitVec.ofInt 64 y)).toInt :: st) := by
  simp [hRun, hx, hy]

@[simp] theorem hRun_xor_fuel (host : HostTbl) (fuel : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (hf : 0 < fuel)
    (hx : inI64 x = true) (hy : inI64 y = true) :
    hRun host fuel (.i64Xor :: rest) l (.i64v y :: .i64v x :: st) =
      hRun host (fuel - 1) rest l
        (.i64v ((BitVec.ofInt 64 x) ^^^ (BitVec.ofInt 64 y)).toInt :: st) := by
  cases fuel <;> simp [hRun, hx, hy] at hf ⊢

@[simp] theorem hRun_i64c_fuel (host : HostTbl) (fuel : Nat) (n : Int)
    (rest : List HI) (l st : List WVal) (hf : 0 < fuel) :
    hRun host fuel (i64c n :: rest) l st =
      hRun host (fuel - 1) rest l (.i64v n :: st) := by
  cases fuel <;> simp [i64c, hRun_b, step1, eraseI, wRunF] at hf ⊢

@[simp] theorem hRun_mul_fuel (host : HostTbl) (fuel : Nat) (rest : List HI)
    (l st : List WVal) (x y : Int) (hf : 0 < fuel)
    (hx : inI64 x = true) (hy : inI64 y = true) :
    hRun host fuel (.i64Mul :: rest) l (.i64v y :: .i64v x :: st) =
      hRun host (fuel - 1) rest l
        (.i64v ((BitVec.ofInt 64 x) * (BitVec.ofInt 64 y)).toInt :: st) := by
  cases fuel <;> simp [hRun, hx, hy] at hf ⊢

@[simp] theorem hRun_wrap_fuel (host : HostTbl) (fuel : Nat) (rest : List HI)
    (l st : List WVal) (x : Int) (hf : 0 < fuel) :
    hRun host fuel (.wrapI64 :: rest) l (.i64v x :: st) =
      hRun host (fuel - 1) rest l (.i32v (wrapI32 x) :: st) := by
  cases fuel <;> simp [hRun] at hf ⊢

@[simp] theorem hRun_lg_fuel (host : HostTbl) (fuel i : Nat) (rest : List HI)
    (l st : List WVal) (v : WVal) (hf : 0 < fuel) (h : l[i]? = some v) :
    hRun host fuel (lg i :: rest) l st = hRun host (fuel - 1) rest l (v :: st) := by
  cases fuel <;> simp [lg, hRun_b, step1, eraseI, wRunF, h] at hf ⊢

@[simp] theorem hRun_ls_fuel (host : HostTbl) (fuel i : Nat) (rest : List HI)
    (l st : List WVal) (v : WVal) (hf : 0 < fuel) :
    hRun host fuel (ls i :: rest) l (v :: st) =
      hRun host (fuel - 1) rest (l.set i v) st := by
  cases fuel <;> simp [ls, hRun_b, step1, eraseI, wRunF] at hf ⊢

@[simp] theorem hRun_shr_fuel (host : HostTbl) (fuel : Nat) (rest : List HI)
    (l st : List WVal) (x : Int) (n : Nat) (hf : 0 < fuel)
    (hx : inI64 x = true) (hn : inI64 (n : Int) = true)
    (hnlt : n < 64) :
    hRun host fuel (.i64ShrU :: rest) l (.i64v n :: .i64v x :: st) =
      hRun host (fuel - 1) rest l (.i64v ((BitVec.ofInt 64 x) >>> n).toInt :: st) := by
  cases fuel <;> simp [hRun, hx, hn, Nat.mod_eq_of_lt hnlt] at hf ⊢

theorem intHash_enter (host : HostTbl) (L : Layout) (n : Int) (k : Nat) :
    hRun host (k + 6) (intHashCode L).body
        [carrierSmall L.carrier n, .null, .i32v 0, .i32v 0, .i32v 0,
          .i64v 0, .i64v 0] [] =
      match hRun host k (smallHashBody L)
          [carrierSmall L.carrier n, .null, .i32v 0, .i32v 0, .i32v 0,
            .i64v 0, .i64v 0] [] with
      | some (.ok l st) => hRun host k [] l st
      | some (.ret v) => some (.ret v)
      | _ => none := by
  simp [intHashCode, hRun_b, step1, eraseI, wRunF, lg, ls, sg, op,
    isNull, carrierSmall, hRun_ifElseI32_true']

theorem smallHashBody_run (host : HostTbl) (L : Layout) (n : Int) (k : Nat)
    (hn : inI64 n = true) :
    let w := BitVec.ofInt 64 n
    let a := (w ^^^ (w >>> 30)) * 0xbf58476d1ce4e5b9#64
    let b := (a ^^^ (a >>> 27)) * 0x94d049bb133111eb#64
    let c := b ^^^ (b >>> 31)
    hRun host (k + 28) (smallHashBody L)
        [carrierSmall L.carrier n, .null, .i32v 0, .i32v 0, .i32v 0,
          .i64v 0, .i64v 0] [] =
      some (.ok
        [carrierSmall L.carrier n, .null, .i32v 0, .i32v 0, .i32v 0,
          .i64v b.toInt, .i64v 0]
        [.i32v (wrapI32 c.toInt)]) := by
  have hc1 : inI64 (-4658895280553007687) = true := by decide
  have hc2 : inI64 (-7723592293110705685) = true := by decide
  have h30 : inI64 30 = true := by decide
  have h27 : inI64 27 = true := by decide
  have h31 : inI64 31 = true := by decide
  have hb30 : (BitVec.ofInt 64 30).toNat % 64 = 30 := by decide
  have hb27 : (BitVec.ofInt 64 27).toNat % 64 = 27 := by decide
  have hb31 : (BitVec.ofInt 64 31).toNat % 64 = 31 := by decide
  have hk1 : BitVec.ofInt 64 (-4658895280553007687) = 0xbf58476d1ce4e5b9#64 := by decide
  have hk2 : BitVec.ofInt 64 (-7723592293110705685) = 0x94d049bb133111eb#64 := by decide
  simp (config := { zeta := false }) [smallHashBody, hRun_lg', hRun_ls',
    hRun_sg', hRun_i64c', carrierSmall]
  rw [hRun]
  simp only [hn, h30, Bool.true_and, ite_true, hb30]
  rw [hRun]
  simp only [hn, inI64_bitvec_toInt, Bool.true_and, ite_true, BitVec.ofInt_toInt]
  rw [hRun_i64c_fuel (fuel := k + 20) (hf := by omega)]
  rw [show k + 20 - 1 = k + 19 by omega]
  rw [hRun_mul_fuel (fuel := k + 19) (hf := by omega)
    (hx := inI64_bitvec_toInt _) (hy := hc1)]
  rw [show k + 19 - 1 = k + 18 by omega, BitVec.ofInt_toInt]
  rw [hRun_ls_fuel (fuel := k + 18) (hf := by omega)]
  rw [show k + 18 - 1 = k + 17 by omega]
  rw [hRun_lg_fuel (fuel := k + 17) (hf := by omega) (h := by rfl)]
  rw [show k + 17 - 1 = k + 16 by omega]
  rw [hRun_lg_fuel (fuel := k + 16) (hf := by omega) (h := by rfl)]
  rw [show k + 16 - 1 = k + 15 by omega]
  rw [hRun_i64c_fuel (fuel := k + 15) (hf := by omega)]
  rw [show k + 15 - 1 = k + 14 by omega]
  rw [hRun]
  simp only [inI64_bitvec_toInt, h27, Bool.true_and, ite_true, hb27]
  rw [hRun]
  simp only [inI64_bitvec_toInt, Bool.true_and, ite_true, BitVec.ofInt_toInt]
  rw [hRun_i64c_fuel (fuel := k + 12) (hf := by omega)]
  rw [show k + 12 - 1 = k + 11 by omega]
  rw [hRun_mul_fuel (fuel := k + 11) (hf := by omega)
    (hx := inI64_bitvec_toInt _) (hy := hc2)]
  rw [show k + 11 - 1 = k + 10 by omega, BitVec.ofInt_toInt]
  rw [hRun_ls_fuel (fuel := k + 10) (hf := by omega)]
  rw [show k + 10 - 1 = k + 9 by omega]
  rw [hRun_lg_fuel (fuel := k + 9) (hf := by omega) (h := by rfl)]
  rw [show k + 9 - 1 = k + 8 by omega]
  rw [hRun_lg_fuel (fuel := k + 8) (hf := by omega) (h := by rfl)]
  rw [show k + 8 - 1 = k + 7 by omega]
  rw [hRun_i64c_fuel (fuel := k + 7) (hf := by omega)]
  rw [show k + 7 - 1 = k + 6 by omega]
  rw [hRun]
  simp only [inI64_bitvec_toInt, h31, Bool.true_and, ite_true, hb31]
  rw [hRun]
  simp only [inI64_bitvec_toInt, Bool.true_and, ite_true, BitVec.ofInt_toInt]
  rw [hRun_wrap_fuel (fuel := k + 4) (hf := by omega)]
  rw [show k + 4 - 1 = (k + 2) + 1 by omega, hRun_nil]
  simp only [hk1, hk2, List.set]

theorem intHash_small (L : Layout) (n : Int)
    (hn : -(2 ^ 63 : Int) ≤ n ∧ n < 2 ^ 63) :
    (intHashCode L).run noHost 128 [carrierSmall L.carrier n] =
      some (.i32v (AverCert.MapPhysical.intSmallHash n).toInt) := by
  have hword : inI64 n = true := (inI64_iff_range n).mpr hn
  have hc1 : inI64 (-4658895280553007687) = true := by decide
  have hc2 : inI64 (-7723592293110705685) = true := by decide
  let w := BitVec.ofInt 64 n
  let a := (w ^^^ (w >>> 30)) * 0xbf58476d1ce4e5b9#64
  let b := (a ^^^ (a >>> 27)) * 0x94d049bb133111eb#64
  let c := b ^^^ (b >>> 31)
  have hr : (intHashCode L).run noHost 128 [carrierSmall L.carrier n] =
      some (.i32v (wrapI32 c.toInt)) := by
    unfold Code.run hCall
    simp only [Code.helper, List.length_cons, List.length_nil, Nat.reduceAdd,
      Nat.reduceEqDiff, ite_true]
    change (match hRun noHost 128 (intHashCode L).body
      [carrierSmall L.carrier n, .null, .i32v 0, .i32v 0, .i32v 0,
        .i64v 0, .i64v 0] [] with
      | some (.ok _ [v]) => some v | some (.ret v) => some v | _ => none) = _
    rw [show 128 = 122 + 6 by omega, intHash_enter]
    rw [show 122 = 94 + 28 by omega, smallHashBody_run noHost L n 94 hword]
    rfl
  rw [hr]
  have hc := AverCert.MapPhysical.wrap32_range c.toInt
  have hout : (AverCert.MapPhysical.intSmallHash n).toInt = wrapI32 c.toInt := by
    change (BitVec.ofInt 32 (AverCert.MapPhysical.wrap32 c.toInt)).toInt = _
    rw [BitVec.toInt_ofInt_eq_self (by decide) hc.1 hc.2]
    rfl
  rw [hout]

theorem intEq_small (L : Layout) (a b : Int) :
    (intEqCode L).run noHost 64 [carrierSmall L.carrier a, carrierSmall L.carrier b] =
      some (.i32v (if a = b then 1 else 0)) := by
  simp [Code.run, Code.helper, intEqCode, carrierSmall, hCall, hRun, step1,
    eraseI, wRunF, lg, ls, sg, op, isNull, i32c, b32]

theorem hashWrapper_run (L : Layout) (g : List WVal → Option WVal) (x r : WVal)
    (hg : g [x] = some r) :
    (hashWrapper L).run (oneHost L.intHash 1 g) 8 [x] = some r := by
  simp [Code.run, Code.helper, hashWrapper, hCall, hRun, hRun_b, step1,
    eraseI, wRunF, popArgs, lg, call, op, oneHost, hg]

theorem hashWrapper_small (L : Layout) (n : Int)
    (hn : -(2 ^ 63 : Int) ≤ n ∧ n < 2 ^ 63) :
    (hashWrapper L).run
        (oneHost L.intHash 1 ((intHashCode L).run noHost 128)) 8
        [carrierSmall L.carrier n] =
      some (.i32v (AverCert.MapPhysical.intSmallHash n).toInt) := by
  apply hashWrapper_run
  exact intHash_small L n hn

theorem eqWrapper_run (L : Layout) (g : List WVal → Option WVal) (a b r : WVal)
    (hg : g [a, b] = some r) :
    (eqWrapper L).run (oneHost L.intEq 2 g) 8 [a, b] = some r := by
  simp [Code.run, Code.helper, eqWrapper, hCall, hRun, hRun_b, step1,
    eraseI, wRunF, popArgs, lg, call, op, oneHost, hg]

theorem eqWrapper_small (L : Layout) (a b : Int) :
    (eqWrapper L).run
        (oneHost L.intEq 2 ((intEqCode L).run noHost 64)) 8
        [carrierSmall L.carrier a, carrierSmall L.carrier b] =
      some (.i32v (if a = b then 1 else 0)) := by
  apply eqWrapper_run
  exact intEq_small L a b

/-- A physical key bucket: null is empty; a present Small key is boxed once. -/
def keyCell (L : Layout) : Option Int → WVal
  | none => .null
  | some n => .structv L.keyBox [carrierSmall L.carrier n]

/-- The exact immutable image consumed by the credited current-map run.
    The unused size field is pinned to zero because lookup never reads it. -/
def mapWord (L : Layout) (T : AverCert.MapPhysical.Table WVal) : WVal :=
  .structv L.mapTy [.i32v 0, .i32v T.cap,
    .arr L.keysTy (List.ofFn fun i => keyCell L (T.keys i)),
    .arr L.valuesTy (List.ofFn T.values),
    .arr L.hashesTy (List.ofFn fun i => .i32v (T.hashes i).toInt), .null]

def getFuel (args : List WVal) : Nat :=
  match args with
  | .structv _ [_size, .i32v cap, _keys, _values, _hashes, .null] :: _ =>
      if 0 < cap then cap.toNat + 128 else 0
  | _ => 0

/-- The installed body meaning: the exact get template, with the exact
    hash/equality template dependency table, run by the wall interpreter. -/
def getSem (M : MCtx) (L : Layout) (v : Ty) (args : List WVal) : Option WVal :=
  (getCode M L v).run (dependencies L) (getFuel args) args


end AverCert.MapHelpers
