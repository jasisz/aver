/- GrammarSound — the simulation theorem for the one-grammar plan.

   ONE statement, `agreement`, by induction on the size of a `Grammar.Expr`
   (mutually with the argument lists and with one statement per admitted
   `Match` arm shape, each by induction over the arms):
   a successful run of the lowered instructions in the audited interpreter
   means the source semantics succeeds with a value the run represents. It
   depends on no particular function body. Calls cite a `Contract` for the
   callee, never its body; `fn_certified_group` supplies those contracts for
   a whole group of functions (one SCC: self and mutual calls) by induction
   on the interpreter fuel, and takes functions outside the group as
   `FnCertified` hypotheses from earlier groups.

   Representation: Int is a canonical carrier word (`CanonRepr`, as in the
   existing wall), Bool is `i32` 0/1, a record is the struct of its type (a
   one-field newtype record its field's value, a word record the `i64` of its
   Int, in the band) and a variant the struct of
   its constructor, both with pointwise represented fields; an Option /
   Result is the struct of its instantiation with the tag in field 0; a
   Float is its `f64` bits, a String the `$string` array of its bytes, a
   Vector the array of its elements, a List `null` or a cons struct. The
   locals relation `LRel` constrains only the slots the source environment
   defines, and all of them sit below the resolver slot count `X.n`; the
   scratch locals (subject scratch, const-compare scratch) sit at or above it
   and are free for the templates to overwrite, and need not exist at all
   (a stash is read back at once, and that read fails on a missing local). A
   match reads its stashed subject only before any arm body runs, so a
   nested match reusing the same scratch is harmless.

   The String and Vector nodes call three more runtime helpers, taken with
   exactly the contracts `Schema.Obligation.holds` already assumes of them
   (`XHost`): `__wasmgc_concat_n`, `__wasmgc_string_eq`, `__aint_to_index`.
   An Int interpolation part calls `String.fromInt`, whose meaning is the
   wall's run of its pinned template (`StringHelpers.fromIntSem_spec`).

   A `try_` may return early from any position: `agreement` then concludes
   the escape disjunct `Esc` (the run returned, the source evaluation failed,
   and its early return `escv` is represented by the returned value), which
   every node propagates and a `scope` turns into its value.

   The interpreter's `ref.test` is exact while wasm GC tests subtyping; the
   S-3 section below shows the two agree on constructor structs under the
   byte pin `GrammarLower.S3Pin`, which the acceptance must check. -/
import GrammarLower
import ListHelpers
import BytesHelpers
import InterpreterSequencing

set_option maxHeartbeats 4000000
set_option maxRecDepth 100000
set_option linter.unusedSectionVars false
set_option linter.unusedSimpArgs false

namespace AverCert.Grammar
open CertPrelude AverCert.Schema InterpreterSequencing

/-! ## Relations -/

/-- The source environment agrees with the typing environment. -/
def EnvTy (M : MCtx) (env : Nat → Option SVal) (Γ : Nat → Option Ty) :
    Prop :=
  ∀ i, (env i = none ∧ Γ i = none) ∨
    ∃ v T, env i = some v ∧ Γ i = some T ∧ HasTy M v T

section Rel
variable {C : Nat} (S : CarrierSpec C) (M : MCtx) (X : LCtx)

/-- Locals relation: every resolver slot is a local, and every defined source
    slot sits below the resolver slot count `X.n` and is represented at its
    own wasm local. The scratch locals sit at or above `X.n`, so the
    templates may overwrite them freely. A scratch local need not exist (a
    carrier-free function declares no locals at all): a template that stashes
    into a missing scratch reads it back next, and that read fails. -/
def LRel (env : Nat → Option SVal) (wl : List WVal) : Prop :=
  (X.n ≤ X.cmp ∧ X.n ≤ X.subj ∧ X.n ≤ wl.length) ∧
    ∀ i v, env i = some v → i < X.n ∧ ∃ w, wl[i]? = some w ∧ SRepr S M v w

/-- What a node's run looks like: a normal run pushes exactly one represented
    value on the untouched stack and keeps the locals relation; a `.ret` (a
    `return_call`) happens only in tail position. -/
def Res (tail : Bool) (env : Nat → Option SVal) (st : List WVal) (sv : SVal) : Out → Prop
  | .ok wl' st' => ∃ w, st' = w :: st ∧ SRepr S M sv w ∧ LRel S M X env wl'
  | .ret w => tail = true ∧ SRepr S M sv w
  | .br _ _ _ => False

/-- An early return out of a node (a `try_` meeting an `Err`): the run
    returned `w`, the source evaluation `ev` failed, and the escape `es` is a
    value `w` represents, at the return type of one of the `try_` nodes `tys`
    it passed through (`bareTries`). -/
def Esc {α : Type} (ev : Option α) (es : Option SVal) (tys : List Ty) : Out → Prop
  | .ret w => ev = none ∧ ∃ x, es = some x ∧ SRepr S M x w ∧ ∃ R ∈ tys, HasTy M x R
  | .ok _ _ => False
  | .br _ _ _ => False

end Rel

open AverCert.ListHelpers (wList) in
/-- What a caller knows of the declared `List<t>` helper of role `r`: what
    `ListHelpers` proves the helper's template computes, over represented
    lists (cons cells of `M.listStruct t`). -/
def ListSpec {C : Nat} (S : CarrierSpec C) (M : MCtx) (r : ListRole) (t : Ty)
    (g : List WVal → Option WVal) : Prop :=
  match r with
  | .len => ∀ ws v, g [wList (M.listStruct t) ws] = some v →
      v = .i64v ws.length ∧ ws.length < 9223372036854775808
  | .reverse => ∀ ws v, g [wList (M.listStruct t) ws] = some v →
      v = wList (M.listStruct t) ws.reverse
  | .concat => ∀ ws ws' v,
      g [wList (M.listStruct t) ws, wList (M.listStruct t) ws'] = some v →
      v = wList (M.listStruct t) (ws ++ ws')
  | .take => ∀ ws c v, g [wList (M.listStruct t) ws, .i64v c] = some v →
      v = wList (M.listStruct t) (ws.take c.toNat) ∧ ws.length < 9223372036854775808
  | .drop => ∀ ws c v, g [wList (M.listStruct t) ws, .i64v c] = some v →
      v = wList (M.listStruct t) (ws.drop c.toNat) ∧ ws.length < 9223372036854775808
  | .contains => ∀ vs ws x wx v, HasTyAll M vs t → HasTy M x t → SReprL S M vs ws →
      SRepr S M x wx → g [wList (M.listStruct t) ws, wx] = some v →
      v = b32 (vs.any fun y => svEq y x)

open AverCert.ListHelpers (wList) in
open AverCert.BytesHelpers (bytesW smallW RelI) in
/-- What a caller knows of the declared `Bytes` helper of role `r`: what
    `BytesHelpers` proves the helper's template computes, over packed byte
    arrays (`M.bytesArr`) and `List<Int>` cons cells. -/
def BytesSpec {C : Nat} (S : CarrierSpec C) (M : MCtx) (r : BytesRole)
    (g : List WVal → Option WVal) : Prop :=
  match r with
  | .pack => ∀ ns ws v, RelI S.Repr ns ws → g [wList (M.listStruct .int) ws] = some v →
      v = bytesW M.bytesArr (ns.map byteOf) ∧ ns.length < 2147483648
  | .unpack => ∀ bs v, (∀ b ∈ bs, b < 256) → bs.length < 2147483648 →
      g [bytesW M.bytesArr bs] = some v → v = wList (M.listStruct .int) (smallW M.carrier bs)
  | .concat => ∀ a b v, g [bytesW M.bytesArr a, bytesW M.bytesArr b] = some v →
      v = bytesW M.bytesArr (a ++ b) ∧ a.length + b.length < 2147483648
  | .take => ∀ a c v, a.length < 2147483648 → g [bytesW M.bytesArr a, .i64v c] = some v →
      v = bytesW M.bytesArr (a.take c.toNat)
  | .drop => ∀ a c v, a.length < 2147483648 → g [bytesW M.bytesArr a, .i64v c] = some v →
      v = bytesW M.bytesArr (a.drop c.toNat)

def MapSpec {C : Nat} (S : CarrierSpec C) (M : MCtx) (kt vt : Ty)
    (g : List WVal → Option WVal) : Prop :=
  ∀ m key wm wk r, HasTy M m (.map kt vt) → HasTy M key kt →
    SRepr S M m wm → SRepr S M key wk → g [wm, wk] = some r →
    ∃ sv, builtinEval .mapGet [m, key] = some sv ∧
      HasTy M sv (.option vt) ∧ SRepr S M sv r

/-- `__aint_divmod(a, b, want_mod)`: Euclidean division (`want_mod = 0`) or
    remainder (`want_mod = 1`) on a canonical pair with a nonzero divisor, with
    a canonical result. -/
def DivmodSpec {C : Nat} (S : CarrierSpec C) (M : MCtx) (host : HostTbl) : Prop :=
  ∃ g, host M.divmod = some (3, g) ∧
    ∀ a b wa wb m r, CanonRepr S a wa → CanonRepr S b wb → b ≠ 0 → (m = 0 ∨ m = 1) →
      g [wa, wb, .i32v m] = some r → CanonRepr S (if m = 1 then a % b else a / b) r

/-- `__aint_bitwise(a, b, op)`: pointwise and (`op = 0`), or (`op = 1`) or xor
    (`op = 2`) under infinite two's complement on a canonical pair, with a
    canonical result. -/
def BitwiseSpec {C : Nat} (S : CarrierSpec C) (M : MCtx) (host : HostTbl) : Prop :=
  ∃ g, host M.bitwise = some (3, g) ∧
    ∀ (bb : BitwiseBuiltin) a b wa wb r, CanonRepr S a wa → CanonRepr S b wb →
      g [wa, wb, .i32v bb.flag] = some r → CanonRepr S (bb.z a b) r

/-- The runtime helpers the String and Vector nodes call, at their indices,
    each with the contract `Schema.Obligation.holds` already assumes of it:
    `__wasmgc_concat_n` concatenates the byte arrays of its `Vector<String>`
    argument into a `$string` array, `__wasmgc_string_eq` is byte equality,
    and `__aint_to_index` maps a represented Int to its `i32` index or the
    `-1` sentinel; `__aint_divmod(a, b, want_mod)` is Euclidean division
    (`want_mod = 0`) or remainder (`want_mod = 1`) on a canonical pair with a
    nonzero divisor, with a canonical result. -/
structure XHost {C : Nat} (S : CarrierSpec C) (M : MCtx) (host : HostTbl) : Prop where
  concat : ∃ g, host M.concat = some (1, g) ∧
    ∀ parts c, g [parts] = some c → stringConcatW M.str parts = some c
  streq : ∃ g, host M.streq = some (2, g) ∧
    ∀ a b r, g [a, b] = some r → r = b32 (stringEqW a b)
  toIndex : ∃ g, host M.toIndex = some (1, g) ∧
    ∀ n v r, S.Repr n v → g [v] = some r → r = .i32v (toIndexW n)
  divmod : DivmodSpec S M host
  /-- `__aint_bitwise(a, b, op)`, the `Bits.and` / `or` / `xor` helper. -/
  bitwise : BitwiseSpec S M host
  /-- `__aint_to_i64_sat`, the wall's run of its pinned template. -/
  toI64Sat : ∃ g, host M.toI64Sat = some (1, g) ∧
    ∀ n w v, CanonRepr S n w → g [w] = some v →
      ∃ c, v = .i64v c ∧ AverCert.ListHelpers.satOk n c
  /-- Every declared List helper, the wall's run of its pinned template. -/
  listHelper : ∀ r t f, M.listHelper r t = some f →
    ∃ g, host f = some (r.arity, g) ∧ ListSpec S M r t g
  /-- Every declared `Bytes` helper, the wall's run of its pinned template. -/
  bytesHelper : ∀ r f, M.bytesHelper r = some f →
    ∃ g, host f = some (r.arity, g) ∧ BytesSpec S M r g
  mapHelper : ∀ kt vt f, M.mapHelper kt vt = some f →
    ∃ g, host f = some (2, g) ∧ MapSpec S M kt vt g
  /-- `String.fromInt`, the wall's run of its pinned template
      (`StringHelpers.fromIntSem_spec`): the decimal bytes of a represented
      Int. -/
  fromInt : ∃ g, host M.fromInt = some (1, g) ∧
    ∀ n w v, S.Repr n w → g [w] = some v → v = strW M (decBytes n)
  /-- `__aint_to_i64_checked`, the wall's run of its pinned template
      (`BytesHelpers.chkSem_canon`): on a canonical Int, the Int's own `i64`,
      in the band, or a trap. -/
  toI64Chk : ∃ g, host M.toI64Chk = some (1, g) ∧
    ∀ n w v, CanonRepr S n w → g [w] = some v →
      v = .i64v n ∧ -(2 ^ 63 : Int) ≤ n ∧ n < 2 ^ 63

/-- Assume–guarantee contract of a code function `f` at signature `sig` for
    one opaque `callee`: the ONLY thing a caller knows about `f`. -/
def Contract {C : Nat} (S : CarrierSpec C) (M : MCtx)
    (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (f : Nat) (sig : Sig) (model : List SVal → Option SVal) : Prop :=
  host f = none ∧ ar f = some sig.params.length ∧
  ∀ svs ws r, HasTyL M svs sig.params → SReprL S M svs ws → callee f ws = some r →
    ∃ sv, model svs = some sv ∧ SRepr S M sv r ∧ HasTy M sv sig.ret

/-- The certificate face of one function, with a fuel-indexed model. -/
def FnCertified {C : Nat} (S : CarrierSpec C) (M : MCtx)
    (code : CodeTbl) (host : HostTbl) (f : Nat) (sig : Sig)
    (model : Nat → List SVal → Option SVal) : Prop :=
  host f = none ∧ (code f).map (·.arity) = some sig.params.length ∧
  ∀ fuel svs ws r, HasTyL M svs sig.params → SReprL S M svs ws →
    wFuncN code host fuel f ws = some r →
    ∃ sv, model fuel svs = some sv ∧ SRepr S M sv r ∧ HasTy M sv sig.ret

theorem FnCertified.contract {C : Nat} {S : CarrierSpec C} {M : MCtx}
    {code : CodeTbl} {host : HostTbl} {f : Nat} {sig : Sig}
    {model : Nat → List SVal → Option SVal}
    (h : FnCertified S M code host f sig model) (fuel : Nat) :
    Contract S M host (fun g => (code g).map (·.arity))
      (fun g as => wFuncN code host fuel g as) f sig (model fuel) :=
  ⟨h.1, h.2.1, fun svs ws r hT hr hc => h.2.2 fuel svs ws r hT hr hc⟩

/-! ## Small lemmas -/

section Small
variable {M : MCtx}

theorem hasTy_int {v : SVal} (h : HasTy M v .int) : ∃ n, v = .i n := by
  cases v <;> simp_all [HasTy]

theorem hasTy_bool {v : SVal} (h : HasTy M v .bool) : ∃ b, v = .b b := by
  cases v <;> simp_all [HasTy]

theorem hasTy_record {v : SVal} {tid : Nat} (h : HasTy M v (.record tid)) :
    ∃ fs fts, v = .record tid fs ∧ M.recFields tid = some fts ∧ HasTyL M fs fts := by
  cases v <;> simp only [HasTy] at h
  obtain ⟨rfl, fts, hR, hfs⟩ := h
  exact ⟨_, fts, rfl, hR, hfs⟩

theorem hasTy_sum {v : SVal} {tid : Nat} (h : HasTy M v (.sum tid)) :
    ∃ c fs fts, v = .variant tid c fs ∧ ctorFields M tid c = some fts ∧ HasTyL M fs fts := by
  cases v <;> simp only [HasTy] at h
  obtain ⟨rfl, fts, hR, hfs⟩ := h
  exact ⟨_, _, fts, rfl, hR, hfs⟩

theorem hasTy_option {v : SVal} {t : Ty} (h : HasTy M v (.option t)) :
    v = .none t ∨ ∃ x, v = .some t x ∧ HasTy M x t := by
  cases v <;> simp only [HasTy] at h
  · subst h; exact Or.inl rfl
  · obtain ⟨rfl, hx⟩ := h; exact Or.inr ⟨_, rfl, hx⟩

theorem hasTy_result {v : SVal} {t e : Ty} (h : HasTy M v (.result t e)) :
    (∃ x, v = .ok t e x ∧ HasTy M x t) ∨ (∃ x, v = .err t e x ∧ HasTy M x e) := by
  cases v <;> simp only [HasTy] at h
  · obtain ⟨rfl, rfl, hx⟩ := h; exact Or.inl ⟨_, rfl, hx⟩
  · obtain ⟨rfl, rfl, hx⟩ := h; exact Or.inr ⟨_, rfl, hx⟩

theorem hasTy_float {v : SVal} (h : HasTy M v .float) : ∃ x, v = .f x := by
  cases v <;> simp_all [HasTy]

theorem hasTy_string {v : SVal} (h : HasTy M v .string) : ∃ x, v = .s x := by
  cases v <;> simp_all [HasTy]

theorem hasTy_vec {v : SVal} {t : Ty} (h : HasTy M v (.vec t)) :
    ∃ vs, v = .vec t vs ∧ HasTyAll M vs t := by
  cases v <;> simp only [HasTy] at h
  obtain ⟨rfl, h⟩ := h
  exact ⟨_, rfl, h⟩

theorem hasTyAll_get : ∀ {vs : List SVal} {t : Ty}, HasTyAll M vs t →
    ∀ {i : Nat} {v : SVal}, vs[i]? = some v → HasTy M v t
  | [], _, _, i, v, hv => by simp at hv
  | v' :: vs, t, h, i, v, hv => by
      cases i with
      | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq] at hv
          subst hv
          exact h.1
      | succ i =>
          simp only [List.getElem?_cons_succ] at hv
          exact hasTyAll_get h.2 hv

theorem hasTyL_length : ∀ {vs : List SVal} {ts : List Ty}, HasTyL M vs ts →
    vs.length = ts.length
  | [], [], _ => rfl
  | _ :: _, _ :: _, h => by simp [hasTyL_length h.2]
  | [], _ :: _, h => by simp [HasTyL] at h
  | _ :: _, [], h => by simp [HasTyL] at h

theorem hasTyL_get : ∀ {vs : List SVal} {ts : List Ty}, HasTyL M vs ts →
    ∀ {i : Nat} {t : Ty}, ts[i]? = some t → ∃ v, vs[i]? = some v ∧ HasTy M v t
  | [], [], _, i, t, ht => by simp at ht
  | v :: vs, t' :: ts, h, i, t, ht => by
      cases i with
      | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq] at ht
          subst ht
          exact ⟨v, rfl, h.1⟩
      | succ i =>
          simp only [List.getElem?_cons_succ] at ht ⊢
          exact hasTyL_get h.2 ht
  | [], _ :: _, h, _, _, _ => by simp [HasTyL] at h
  | _ :: _, [], h, _, _, _ => by simp [HasTyL] at h

theorem hasTyL_get' : ∀ {vs : List SVal} {ts : List Ty}, HasTyL M vs ts →
    ∀ {i : Nat} {v : SVal}, vs[i]? = some v → ∃ t, ts[i]? = some t ∧ HasTy M v t
  | [], [], _, i, v, hv => by simp at hv
  | v' :: vs, t :: ts, h, i, v, hv => by
      cases i with
      | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq] at hv
          subst hv
          exact ⟨t, rfl, h.1⟩
      | succ i =>
          simp only [List.getElem?_cons_succ] at hv ⊢
          exact hasTyL_get' h.2 hv
  | [], _ :: _, h, _, _, _ => by simp [HasTyL] at h
  | _ :: _, [], h, _, _, _ => by simp [HasTyL] at h

end Small

section SmallRepr
variable {C : Nat} {S : CarrierSpec C} {M : MCtx}

theorem sreprL_length : ∀ {vs : List SVal} {ws : List WVal}, SReprL S M vs ws →
    vs.length = ws.length
  | [], [], _ => rfl
  | _ :: _, _ :: _, h => by simp [sreprL_length h.2]
  | [], _ :: _, h => by simp [SReprL] at h
  | _ :: _, [], h => by simp [SReprL] at h

theorem sreprL_get : ∀ {vs : List SVal} {ws : List WVal}, SReprL S M vs ws →
    ∀ {i : Nat} {v : SVal}, vs[i]? = some v → ∃ w, ws[i]? = some w ∧ SRepr S M v w
  | [], [], _, i, v, hv => by simp at hv
  | v' :: vs, w :: ws, h, i, v, hv => by
      cases i with
      | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq] at hv
          subst hv
          exact ⟨w, rfl, h.1⟩
      | succ i =>
          simp only [List.getElem?_cons_succ] at hv ⊢
          exact sreprL_get h.2 hv
  | [], _ :: _, h, _, _, _ => by simp [SReprL] at h
  | _ :: _, [], h, _, _, _ => by simp [SReprL] at h

theorem srepr_b {v : Bool} {w : WVal} (h : SRepr S M (.b v) w) : w = b32 v := by
  simpa [SRepr] using h

end SmallRepr

theorem popArgs_rev {ws st : List WVal} :
    popArgs ws.length (ws.reverse ++ st) = some (ws, st) := by
  simp [popArgs]

theorem popArgs_one (a : WVal) (st : List WVal) : popArgs 1 (a :: st) = some ([a], st) := by
  simp [popArgs]

theorem popArgs_two (a b : WVal) (st : List WVal) :
    popArgs 2 (b :: a :: st) = some ([a, b], st) := by
  simp [popArgs]

theorem run_split {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee}
    {xs ys : List WInstr} {l st : List WVal} {out : Out}
    (h : wRunF host ar callee (xs ++ ys) l st = some out) :
    ∃ o, wRunF host ar callee xs l st = some o ∧
      seqOut host ar callee ys (some o) = some out := by
  rw [wRunF_append] at h
  cases hx : wRunF host ar callee xs l st with
  | none => rw [hx] at h; simp [seqOut] at h
  | some o => exact ⟨o, rfl, by rw [hx] at h; exact h⟩

/-- Running a lone `if` on an i32 condition is running the chosen branch,
    when neither arm branches out of itself (lowered code never does,
    `escFree_lowerB`). -/
theorem wRunF_ifElse_single (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (tB eB : List WInstr) (l : List WVal) (c : Int) (st : List WVal)
    (ht : escFreeL 0 tB = true) (he : escFreeL 0 eB = true) :
    wRunF host ar callee [.ifElse tB eB] l (.i32v c :: st) =
      if c = 0 then wRunF host ar callee eB l st else wRunF host ar callee tB l st := by
  by_cases hc : c = 0
  · simp only [wRunF, hc, ite_true]
    cases h : wRunF host ar callee eB l st with
    | none => rfl
    | some o =>
        cases o with
        | ok _ _ => simp
        | ret _ => simp
        | br _ _ _ => exact (wRunF_not_br host ar callee he h).elim
  · simp only [wRunF, hc, ite_false]
    cases h : wRunF host ar callee tB l st with
    | none => rfl
    | some o =>
        cases o with
        | ok _ _ => simp
        | ret _ => simp
        | br _ _ _ => exact (wRunF_not_br host ar callee ht h).elim

/-! ### Lowered code never branches out of itself -/

section EscFree

theorem escFree_eraseL_append (k : Nat) (xs ys : List BI) :
    escFreeL k (eraseL (xs ++ ys)) = (escFreeL k (eraseL xs) && escFreeL k (eraseL ys)) := by
  rw [eraseL_append, escFreeL_append]

theorem escFree_ops (k : Nat) (is : List WInstr) :
    escFreeL k (eraseL (is.map BI.op)) = escFreeL k is := by
  rw [eraseL_ops]

theorem escFree_smallCmp (k : Nat) (op : BinOp) : escFreeI k (smallCmpInstr op) = true := by
  cases op <;> rfl

theorem escFree_boolCmp (k : Nat) (op : BinOp) : escFreeI k (boolCmpInstr op) = true := by
  cases op <;> rfl

theorem escFree_floatCmp (k : Nat) (op : BinOp) : escFreeI k (floatCmpInstr op) = true := by
  cases op <;> rfl

theorem escFree_bigCmpArm (k C s : Nat) (op : BinOp) : escFreeL k (bigCmpArm C s op) = true := by
  cases op <;> rfl

theorem escFree_intCmpTail (k : Nat) (M : MCtx) (op : BinOp) :
    escFreeL k (intCmpTail M op) = true := by
  cases op <;> rfl

theorem escFree_dfltB (k : Nat) (M : MCtx) (t : Ty) : escFreeL k (eraseL (dfltB M t)) = true := by
  cases t <;> try rfl
  simp only [dfltB]; split <;> rfl

theorem escFree_bindFieldB (k ss idx i b : Nat) :
    escFreeL k (eraseL (bindFieldB ss idx i b)) = true := by
  unfold bindFieldB; split <;> rfl

theorem escFree_extractB (k ss idx : Nat) : ∀ (i : Nat) (bs : List Nat),
    escFreeL k (eraseL (extractB ss idx i bs)) = true
  | _, [] => rfl
  | i, b :: bs => by
      simp only [extractB, escFree_eraseL_append, escFree_bindFieldB,
        escFree_extractB k ss idx (i + 1) bs, Bool.and_self]

theorem escFree_builtinTail (k : Nat) (M : MCtx) (bi : Builtin) (ts : Option (List Ty)) :
    escFreeL k (eraseL (builtinTail M bi ts)) = true := by
  unfold builtinTail helperCall bytesCall
  (repeat' split) <;> rfl

theorem escFree_strOpTail (k : Nat) (M : MCtx) (op : BinOp) :
    escFreeL k (eraseL (strOpTail M op)) = true := by
  cases op <;> rfl

theorem escFree_replicate (k : Nat) (i : BI) (hi : escFreeI k (eraseI i) = true) :
    ∀ n, escFreeL k (eraseL (List.replicate n i)) = true
  | 0 => rfl
  | n + 1 => by
      simp only [List.replicate_succ, eraseL, escFreeL_cons, hi, escFree_replicate k i hi n,
        Bool.and_self]

theorem escFree_treeOpW (k w : Nat) (op : BinOp) (hk : 0 < k) :
    escFreeL k (treeOpW w op) = true := by
  cases op <;> simp [treeOpW, escFreeI, hk]

theorem escFree_fastW (k C w : Nat) (hk : 0 < k) :
    ∀ t : WTree, escFreeL k (fastW C w t) = true
  | .leaf l => by cases l <;> simp [fastW, WLeaf.fastW, smallReadW, escFreeI, hk]
  | .op o a b => by
      simp only [fastW, escFreeL_append, escFree_fastW k C w hk a, escFree_fastW k C w hk b,
        escFree_treeOpW k w o hk, Bool.and_self]
  | .lit _ => by simp [fastW, escFreeI]
  | .pick p a b => by
      simp only [fastW, escFreeL_append, escFree_fastW k C w hk a, escFree_fastW k C w hk b,
        Bool.and_self, Bool.true_and]
      cases p <;> simp [pickOpW, escFreeI]
  | .mulLit _ _ a => by
      simp only [fastW, escFreeL_append, escFree_fastW k C w hk a, Bool.true_and, guardW]
      split <;> (try split) <;> simp [escFreeI, hk]
  | .divLit _ a => by
      simp only [fastW, escFreeL_append, escFree_fastW k C w hk a, Bool.true_and, divOpW, divGenW]
      repeat' split
      all_goals simp [escFreeI, hk]
  | .modLit _ a => by
      simp only [fastW, escFreeL_append, escFree_fastW k C w hk a, Bool.true_and, modOpW, modGenW]
      split <;> simp [escFreeI, hk]

theorem escFree_exactW (M : MCtx) : ∀ (t : WTree) (k : Nat), escFreeL k (exactW M t) = true
  | .leaf l, k => by cases l <;> simp [exactW_leaf, WLeaf.exactW, escFreeI]
  | .op _ a b, k => by
      simp [exactW_op, escFree_exactW M a, escFree_exactW M b, escFreeI]
  | .lit _, k => by simp [exactW_lit, escFreeI]
  | .pick _ a b, k => by
      simp [exactW_pick, escFree_exactW M a, escFree_exactW M b, escFreeI, escFree_intCmpTail]
  | .mulLit _ lf a, k => by
      cases lf <;> simp [exactW_mulLit, escFree_exactW M a, escFreeI]
  | .divLit _ a, k => by simp [exactW_divLit, escFree_exactW M a, escFreeI]
  | .modLit _ a, k => by simp [exactW_modLit, escFree_exactW M a, escFreeI]

theorem escFree_aheadW (k : Nat) (M : MCtx) : ∀ t : WTree, escFreeL k (aheadW M t) = true
  | .leaf (.local _) => by simp [aheadW]
  | .leaf (.field _ _ _ _) => by simp [aheadW, escFreeI]
  | .leaf (.word _ _ _) => by simp [aheadW, escFreeI]
  | .op _ a b => by simp [aheadW, escFree_aheadW k M a, escFree_aheadW k M b]
  | .lit _ => by simp [aheadW]
  | .pick _ a b => by simp [aheadW, escFree_aheadW k M a, escFree_aheadW k M b]
  | .mulLit _ _ a => by simp [aheadW, escFree_aheadW k M a]
  | .divLit _ a => by simp [aheadW, escFree_aheadW k M a]
  | .modLit _ a => by simp [aheadW, escFree_aheadW k M a]

theorem escFree_wordBlock (k : Nat) (M : MCtx) (t : WTree) (w : Nat) :
    escFreeI k (eraseI (wordBlock M t w)) = true := by
  simp only [wordBlock, eraseI, eraseL, eraseL_ops, escFreeI, escFreeL_cons, escFreeL_append,
    escFree_fastW (k + 1 + 1) M.carrier w (by omega) t]
  have he := escFree_exactW M t (k + 1)
  simp only [exactW] at he
  simp [escFreeI, he]

theorem escFree_cmpBlock (k : Nat) (M : MCtx) (op : BinOp) (a b : WTree) (w : Nat) :
    escFreeI k (eraseI (cmpBlock M op a b w)) = true := by
  simp only [cmpBlock, eraseI, eraseL, eraseL_ops, eraseL_append, escFreeI, escFreeL_cons,
    escFreeL_append, escFree_fastW (k + 1 + 1) M.carrier w (by omega) a,
    escFree_fastW (k + 1 + 1) M.carrier w (by omega) b]
  have ha := escFree_exactW M a (k + 1)
  have hb := escFree_exactW M b (k + 1)
  simp only [exactW] at ha hb
  simp [escFreeI, ha, hb, escFree_intCmpTail, escFree_smallCmp]

/-- The lemmas that decide the escape-freedom of the templates. -/
macro "esc_simp" "[" ls:Lean.Parser.Tactic.simpLemma,* "]" : tactic =>
  `(tactic| simp only [escFree_eraseL_append, escFree_ops, eraseL, eraseI, escFreeL_cons,
      escFreeL_nil, escFreeL_append, escFreeI, Bool.and_true, Bool.true_and, Bool.and_self,
      escFree_smallCmp, escFree_boolCmp, escFree_floatCmp, escFree_bigCmpArm, escFree_intCmpTail,
      escFree_dfltB, escFree_bindFieldB, escFree_extractB, escFree_builtinTail, escFree_strOpTail,
strLitB, concatB, cmpArmB, vecGetB, vecGetCondB, vecGetSomeB, vecGetNoneB, vecGetOrB,
divOrB, tryB, tagTestB, List.map,
      List.cons_append, List.nil_append, $ls,*])

theorem escFree_builtinB (k : Nat) (M : MCtx) (X : LCtx) (bi : Builtin)
    (ts : Option (List Ty)) : escFreeL k (eraseL (builtinB M X bi ts)) = true := by
  unfold builtinB
  split
  · unfold vecGetB
    (repeat' split) <;> esc_simp []
  · exact escFree_builtinTail k M bi ts

mutual
  theorem escFree_lowerB (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (e : Expr) (k : Nat), escFreeL k (eraseL (lowerB M X Γ tail e)) = true
    | _, _, .literal l, k => by cases l <;> simp only [lowerB] <;> esc_simp []
    | _, _, .local _, k => by simp only [lowerB]; esc_simp []
    | Γ, tail, .let_ b v body, k => by
        simp only [lowerB]; esc_simp [escFree_lowerB M X _ _ v, escFree_lowerB M X _ _ body]
    | Γ, _, .call (.fn f) args, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ args]
    | Γ, _, .call (.builtin bi) args, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ args, escFree_builtinB k M X bi]
    | Γ, _, .tailCall f args, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ args]
    | Γ, _, .binOp op l r, k => by
        simp only [lowerB]
        (repeat' split) <;>
          esc_simp [escFree_lowerB M X _ _ l, escFree_lowerB M X _ _ r]
    | Γ, _, .neg e, k => by simp only [lowerB]; esc_simp [escFree_lowerB M X _ _ e]
    | Γ, tail, .ifThenElse c t e, k => by
        simp only [lowerB]
        esc_simp [escFree_lowerB M X _ _ c, escFree_lowerB M X _ _ t, escFree_lowerB M X _ _ e]
    | Γ, _, .recordCreate tid fs, k => by
        simp only [lowerB]; split <;> esc_simp [escFree_lowerArgsB M X _ fs]
    | Γ, _, .project tid i base, k => by
        simp only [lowerB]; split <;> esc_simp [escFree_lowerB M X _ _ base]
    | Γ, _, .call (.lazy lb) [o, d], k => by
        simp only [lowerB]
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ o, escFree_lowerB M X _ _ d]
    | Γ, _, .call (.lazy lb) [], k => by simp only [lowerB]; esc_simp []
    | Γ, _, .call (.lazy lb) [_], k => by simp only [lowerB]; esc_simp []
    | Γ, _, .call (.lazy lb) (_ :: _ :: _ :: _), k => by simp only [lowerB]; esc_simp []
    | Γ, _, .call (.intrinsic ie) args, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ args]
    | Γ, _, .call (.pick pb) [a, b], k => by
        simp only [lowerB]; esc_simp [escFree_lowerB M X _ _ a, escFree_lowerB M X _ _ b]
    | Γ, _, .call (.bitwise bb) args, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ args]
    | Γ, _, .call (.pick pb) [], k => by simp only [lowerB]; esc_simp []
    | Γ, _, .call (.pick pb) [_], k => by simp only [lowerB]; esc_simp []
    | Γ, _, .call (.pick pb) (_ :: _ :: _ :: _), k => by simp only [lowerB]; esc_simp []
    | Γ, _, .construct c ty args, k => by
        simp only [lowerB]
        (repeat' split) <;> esc_simp [escFree_lowerArgsB M X _ args]
    | Γ, tail, .match_ s arms, k => by
        have hs : ∀ k, escFreeL k (eraseL (lowerB M X Γ false s)) = true :=
          escFree_lowerB M X Γ false s
        simp only [lowerB]
        (repeat' split) <;>
          esc_simp [escFree_lowerB M X _ _ s, escFree_lowerIntArms M X _ _ _ _ arms _ hs,
            escFree_lowerBoolArms M X _ _ _ arms, escFree_lowerOptArms M X _ _ _ _ arms,
            escFree_lowerResArms M X _ _ _ _ _ arms, escFree_lowerVarArms M X _ _ _ _ arms,
            escFree_lowerStrArms M X _ _ _ arms, escFree_lowerTupArms M X _ _ _ arms,
            escFree_lowerListArms M X _ _ _ _ arms]
    | Γ, _, .interp parts, k => by
        simp only [lowerB]; esc_simp [escFree_lowerArgsB M X _ parts]
    | Γ, _, .list t items, k => by
        simp only [lowerB]
        (repeat' split) <;>
          esc_simp [escFree_lowerArgsB M X _ items, escFree_replicate k (BI.op (WInstr.call _)) rfl]
    | Γ, _, .try_ e R, k => by
        simp only [lowerB]
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ e]
    | Γ, tail, .scope e, k => by simp only [lowerB]; esc_simp [escFree_lowerB M X _ _ e]
    | Γ, _, .intWord t w, k => by
        simp only [lowerB, escFree_eraseL_append, escFree_ops, escFree_aheadW, eraseL,
          escFreeL_cons, escFree_wordBlock, escFreeL_nil, Bool.and_self]
    | Γ, _, .intCmp op a b w, k => by
        simp only [lowerB, escFree_eraseL_append, escFree_ops, escFreeL_append, escFree_aheadW,
          eraseL, escFreeL_cons, escFree_cmpBlock, escFreeL_nil, Bool.and_self]
  theorem escFree_lowerArgsB (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (es : List Expr)
      (k : Nat), escFreeL k (eraseL (lowerArgsB M X Γ es)) = true
    | _, [], k => by simp only [lowerArgsB]; esc_simp []
    | Γ, e :: es, k => by
        simp only [lowerArgsB]
        esc_simp [escFree_lowerB M X _ _ e, escFree_lowerArgsB M X _ es]
  theorem escFree_lowerIntArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (sc : List BI) (bt : Option Ty) (arms : Arms) (k : Nat),
      (∀ k, escFreeL k (eraseL sc) = true) →
      escFreeL k (eraseL (lowerIntArms M X Γ tail sc bt arms)) = true
    | _, _, _, _, .nil, k, _ => by simp only [lowerIntArms]; esc_simp []
    | Γ, tail, sc, bt, .cons p b rest, k, hsc => by
        simp only [lowerIntArms]
        (repeat' split) <;>
          esc_simp [hsc, escFree_lowerB M X _ _ b,
            escFree_lowerIntArms M X _ _ sc bt rest _ hsc]
  theorem escFree_lowerBoolArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerBoolArms M X Γ tail bt arms)) = true
    | Γ, tail, bt, .cons p t (.cons p' e r), k => by
        have ht := escFree_lowerB M X Γ tail t
        have he := escFree_lowerB M X Γ tail e
        unfold lowerBoolArms
        (repeat' split) <;> (try injections) <;> (try subst_vars) <;> esc_simp [ht, he]
    | _, _, _, .nil, k => by unfold lowerBoolArms; esc_simp []
    | _, _, _, .cons _ _ .nil, k => by unfold lowerBoolArms; esc_simp []
  theorem escFree_lowerOptArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (t : Ty) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerOptArms M X Γ tail bt t arms)) = true
    | Γ, tail, bt, t, .cons p1 b1 (.cons p2 b2 _), k => by
        unfold lowerOptArms
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ b1, escFree_lowerB M X _ _ b2]
    | _, _, _, _, .nil, k => by unfold lowerOptArms; esc_simp []
    | _, _, _, _, .cons _ _ .nil, k => by unfold lowerOptArms; esc_simp []
  theorem escFree_lowerResArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (t e : Ty) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerResArms M X Γ tail bt t e arms)) = true
    | Γ, tail, bt, t, e, .cons p1 b1 (.cons p2 b2 _), k => by
        unfold lowerResArms
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ b1, escFree_lowerB M X _ _ b2]
    | _, _, _, _, _, .nil, k => by unfold lowerResArms; esc_simp []
    | _, _, _, _, _, .cons _ _ .nil, k => by unfold lowerResArms; esc_simp []
  theorem escFree_lowerVarArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (tid : Nat) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerVarArms M X Γ tail bt tid arms)) = true
    | _, _, _, _, .nil, k => by unfold lowerVarArms; esc_simp []
    | Γ, tail, bt, tid, .cons p b .nil, k => by
        unfold lowerVarArms
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ b]
    | Γ, tail, bt, tid, .cons p b (.cons p' b' r), k => by
        unfold lowerVarArms
        (repeat' split) <;>
          esc_simp [escFree_lowerB M X _ _ b, escFree_lowerVarArms M X _ _ _ _ (.cons p' b' r)]
  theorem escFree_lowerStrArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerStrArms M X Γ tail bt arms)) = true
    | _, _, _, .nil, k => by unfold lowerStrArms; esc_simp []
    | Γ, tail, bt, .cons p b rest, k => by
        unfold lowerStrArms
        (repeat' split) <;>
          esc_simp [escFree_lowerB M X _ _ b, escFree_lowerStrArms M X _ _ _ rest]
  theorem escFree_lowerTupArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (tid : Nat) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerTupArms M X Γ tail tid arms)) = true
    | Γ, tail, tid, .cons p b _, k => by
        have hb : ∀ Γ' k, escFreeL k (eraseL (lowerB M X Γ' tail b)) = true :=
          fun Γ' => escFree_lowerB M X Γ' tail b
        unfold lowerTupArms
        (repeat' split) <;> (try injections) <;> (try subst_vars) <;> esc_simp [hb]
    | _, _, _, .nil, k => by unfold lowerTupArms; esc_simp []
  theorem escFree_lowerListArms (M : MCtx) (X : LCtx) : ∀ (Γ : Nat → Option Ty) (tail : Bool)
      (bt : Option Ty) (t : Ty) (arms : Arms) (k : Nat),
      escFreeL k (eraseL (lowerListArms M X Γ tail bt t arms)) = true
    | Γ, tail, bt, t, .cons p1 b1 (.cons p2 b2 _), k => by
        unfold lowerListArms
        (repeat' split) <;> esc_simp [escFree_lowerB M X _ _ b1, escFree_lowerB M X _ _ b2]
    | _, _, _, _, .nil, k => by unfold lowerListArms; esc_simp []
    | _, _, _, _, .cons _ _ .nil, k => by unfold lowerListArms; esc_simp []
end

theorem escFree_lowerW (M : MCtx) (X : LCtx) (Γ : Nat → Option Ty) (tail : Bool) (e : Expr)
    (k : Nat) : escFreeL k (lowerW M X Γ tail e) = true :=
  escFree_lowerB M X Γ tail e k

theorem escFree_lowerArgsW (M : MCtx) (X : LCtx) (Γ : Nat → Option Ty) (es : List Expr)
    (k : Nat) : escFreeL k (lowerArgsW M X Γ es) = true :=
  escFree_lowerArgsB M X Γ es k

end EscFree

/-- Rewrite a lone `if` to its chosen arm, the arms' escape-freedom decided
    by the lowering lemmas. -/
macro "rw_if" " at " h:ident : tactic =>
  `(tactic| (rw [wRunF_ifElse_single] at $h:ident <;>
    try (show escFreeL _ _ = true
         first
           | exact escFree_lowerW _ _ _ _ _ _
           | exact escFree_lowerB _ _ _ _ _ _
           | (esc_simp [escFree_lowerB, escFree_lowerArgsB, escFree_lowerBoolArms,
                escFree_lowerOptArms, escFree_lowerResArms, escFree_lowerVarArms,
                escFree_lowerStrArms, escFree_lowerTupArms, escFree_lowerListArms,
                escFree_lowerW, escFree_lowerArgsW]; done)
           | exact escFree_lowerIntArms _ _ _ _ _ _ _ _ (by assumption)
           | apply_assumption
           | (simp [escFreeI]; done))))

theorem upd_same {α : Type} (f : Nat → Option α) (i : Nat) (a : α) : upd f i a i = some a := by
  simp [upd]

theorem upd_ne {α : Type} (f : Nat → Option α) {i j : Nat} (a : α) (h : j ≠ i) :
    upd f i a j = f j := by
  simp [upd, h]

theorem list_set_stored {α : Type} {xs : List α} {i : Nat} {x : α}
    (h : xs[i]? = some x) : xs.set i x = xs := by
  apply List.ext_getElem?
  intro j
  by_cases hj : j = i
  · subst j
    obtain ⟨hi, _⟩ := List.getElem?_eq_some_iff.mp h
    rw [List.getElem?_set_self hi]
    exact h.symm
  · rw [List.getElem?_set_ne (fun h' => hj h'.symm)]

/-! ## Locals-relation maintenance -/

section LRelLemmas
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {X : LCtx}

/-- Writing a slot the source environment does not define keeps the relation
    (the stash into the scratch local). -/
theorem lrel_set_free {env : Nat → Option SVal} {wl : List WVal} {j : Nat} (w : WVal)
    (hl : LRel S M X env wl) (hj : X.n ≤ j) : LRel S M X env (wl.set j w) := by
  refine ⟨by simpa using hl.1, ?_⟩
  intro i v hv
  obtain ⟨hi, w', hw', hr⟩ := hl.2 i v hv
  refine ⟨hi, w', ?_, hr⟩
  rw [List.getElem?_set_ne (by omega)]
  exact hw'

/-- Binding a fresh slot `b < n` on both sides keeps the relation. -/
theorem lrel_bind {env : Nat → Option SVal} {wl : List WVal} {b : Nat} {v : SVal} {w : WVal}
    (hl : LRel S M X env wl) (hb : b < X.n) (hr : SRepr S M v w) :
    LRel S M X (upd env b v) (wl.set b w) := by
  refine ⟨by simpa using hl.1, ?_⟩
  intro i v' hv'
  by_cases hib : i = b
  · subst hib
    rw [upd_same] at hv'
    cases hv'
    refine ⟨hb, w, ?_, hr⟩
    rw [List.getElem?_set_self (by have := hl.1; omega)]
  · rw [upd_ne _ _ hib] at hv'
    obtain ⟨hi, w', hw', hr'⟩ := hl.2 i v' hv'
    refine ⟨hi, w', ?_, hr'⟩
    rw [List.getElem?_set_ne (fun h => hib h.symm)]
    exact hw'

/-- A relation for an extended environment implies the one for the original
    when the new slot was unbound. -/
theorem lrel_of_upd {env : Nat → Option SVal} {wl : List WVal} {b : Nat} {v : SVal}
    (hfree : env b = none) (hl : LRel S M X (upd env b v) wl) : LRel S M X env wl := by
  refine ⟨hl.1, ?_⟩
  intro i v' hv'
  have hib : i ≠ b := by
    intro h; subst h; rw [hfree] at hv'; cases hv'
  exact hl.2 i v' (by rw [upd_ne _ _ hib]; exact hv')

theorem res_of_upd {tail : Bool} {env : Nat → Option SVal} {st : List WVal} {sv : SVal}
    {out : Out} {b : Nat} {v : SVal} (hfree : env b = none)
    (h : Res S M X tail (upd env b v) st sv out) : Res S M X tail env st sv out := by
  cases out with
  | ok wl' st' =>
      obtain ⟨w, h1, h2, h3⟩ := h
      exact ⟨w, h1, h2, lrel_of_upd hfree h3⟩
  | ret w => exact h
  | br _ _ _ => exact h.elim

theorem res_ok {tail : Bool} {env : Nat → Option SVal} {st wl' : List WVal} {sv : SVal}
    {w : WVal} (h : SRepr S M sv w) (hl : LRel S M X env wl') :
    Res S M X tail env st sv (.ok wl' (w :: st)) :=
  ⟨w, rfl, h, hl⟩

/-- A non-tail node never returns: its run is a normal frame. -/
theorem res_false {env : Nat → Option SVal} {st : List WVal} {sv : SVal} {out : Out}
    (h : Res S M X false env st sv out) :
    ∃ wl' w, out = .ok wl' (w :: st) ∧ SRepr S M sv w ∧ LRel S M X env wl' := by
  cases out with
  | ok wl' st' =>
      obtain ⟨w, rfl, hw, hl⟩ := h
      exact ⟨wl', w, rfl, hw, hl⟩
  | ret w => exact absurd h.1 (by simp)
  | br _ _ _ => exact h.elim

/-- An early return out of a part is one out of the whole: the run is the
    part's `return`, the whole's evaluation fails where the part's does, the
    whole returns the part's escape, through the part's `try_` nodes. -/
theorem esc_lift {α β : Type} {ev : Option α} {ev' : Option β} {es es' : Option SVal}
    {tys tys' : List Ty} {out : Out} (h : Esc S M ev es tys out)
    (hev : ev = none → ev' = none) (hes : ∀ x, es = some x → es' = some x)
    (htys : ∀ R ∈ tys, R ∈ tys') : Esc S M ev' es' tys' out := by
  cases out with
  | ok _ _ => exact h.elim
  | ret w =>
      obtain ⟨h1, x, hx, hw, R, hR, hxR⟩ := h
      exact ⟨hev h1, x, hes x hx, hw, R, htys R hR, hxR⟩
  | br _ _ _ => exact h.elim

/-- The same, past the rest of the run: a `return` skips it. -/
theorem esc_up {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee} {ys : List WInstr}
    {α β : Type} {ev : Option α} {ev' : Option β} {es es' : Option SVal}
    {tys tys' : List Ty} {o out : Out} (h : Esc S M ev es tys o)
    (hseq : seqOut host ar callee ys (some o) = some out)
    (hev : ev = none → ev' = none) (hes : ∀ x, es = some x → es' = some x)
    (htys : ∀ R ∈ tys, R ∈ tys') : Esc S M ev' es' tys' out := by
  cases o with
  | ok _ _ => exact h.elim
  | ret w =>
      simp only [seqOut, Option.some.injEq] at hseq
      subst hseq
      exact esc_lift h hev hes htys
  | br _ _ _ => exact h.elim

/-- An early return is a `return`. -/
theorem esc_ret {α : Type} {ev : Option α} {es : Option SVal} {tys : List Ty} {out : Out}
    (h : Esc S M ev es tys out) : ∃ w, out = .ret w := by
  cases out with
  | ok _ _ => exact h.elim
  | ret w => exact ⟨w, rfl⟩
  | br _ _ _ => exact h.elim

/-- No early return leaves a node without a bare `try_`. -/
theorem esc_nil {α : Type} {ev : Option α} {es : Option SVal} {out : Out}
    (h : Esc S M ev es [] out) : False := by
  cases out with
  | ok _ _ => exact h
  | ret w =>
      obtain ⟨_, _, _, _, R, hR, _⟩ := h
      cases hR
  | br _ _ _ => exact h

/-- An early return is never a successful evaluation. -/
theorem esc_some {α : Type} {ev : Option α} {v : α} {es : Option SVal} {tys : List Ty}
    {out : Out} (h : Esc S M ev es tys out) (hv : ev = some v) : False := by
  cases out with
  | ok _ _ => exact h
  | ret w =>
      obtain ⟨h1, _⟩ := h
      rw [hv] at h1
      cases h1
  | br _ _ _ => exact h

end LRelLemmas

theorem envTy_upd {M : MCtx} {env : Nat → Option SVal}
    {Γ : Nat → Option Ty} {b : Nat} {v : SVal} {T : Ty}
    (h : EnvTy M env Γ) (hv : HasTy M v T) : EnvTy M (upd env b v) (upd Γ b T) := by
  intro i
  by_cases hib : i = b
  · subst hib
    exact Or.inr ⟨v, T, upd_same _ _ _, upd_same _ _ _, hv⟩
  · rw [upd_ne _ _ hib, upd_ne _ _ hib]
    exact h i

theorem envTy_get {M : MCtx} {env : Nat → Option SVal}
    {Γ : Nat → Option Ty} {i : Nat} {T : Ty}
    (h : EnvTy M env Γ) (hT : Γ i = some T) : ∃ v, env i = some v ∧ HasTy M v T := by
  rcases h i with ⟨_, h2⟩ | ⟨v, T', h1, h2, h3⟩
  · rw [hT] at h2; cases h2
  · rw [hT] at h2; cases h2; exact ⟨v, h1, h3⟩

theorem envTy_free {M : MCtx} {env : Nat → Option SVal}
    {Γ : Nat → Option Ty} {i : Nat}
    (h : EnvTy M env Γ) (hT : Γ i = none) : env i = none := by
  rcases h i with ⟨h1, _⟩ | ⟨v, T', h1, h2, h3⟩
  · exact h1
  · rw [hT] at h2; cases h2

/-! ## Comparison semantics and the two comparison templates -/

/-- The source meaning of the six comparisons (arithmetic operators map to
    `false`; they never reach this function). -/
def cmpDen : BinOp → Int → Int → Bool
  | .eq, x, y => decide (x = y)
  | .neq, x, y => decide (x ≠ y)
  | .lt, x, y => decide (x < y)
  | .gt, x, y => decide (x > y)
  | .lte, x, y => decide (x ≤ y)
  | .gte, x, y => decide (x ≥ y)
  | _, _, _ => false

theorem intBin_cmp {op : BinOp} (h : op.isArith = false) (x y : Int) :
    intBin op x y = .b (cmpDen op x y) := by
  cases op <;> simp_all [intBin, cmpDen, BinOp.isArith]

theorem cmpDen_flip (op : BinOp) (x y : Int) : cmpDen op.flip x y = cmpDen op y x := by
  cases op <;> simp [cmpDen, BinOp.flip, eq_comm]

theorem flip_isArith {op : BinOp} (h : op.isArith = false) : op.flip.isArith = false := by
  cases op <;> simp_all [BinOp.flip, BinOp.isArith]

/-- One lemma for BOTH literal-comparison templates: the re-emit template
    reads the bare local's own slot, the stash template the scratch slot. -/
theorem cmpArm_step {C : Nat} (S : CarrierSpec C)
    (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (op : BinOp) (hop : op.isArith = false) (k : Int) (slot : Nat)
    (locals stack : List WVal) (n : Int) (w : WVal) (out : Out)
    (hband : inI64Band k = true)
    (hget : locals[slot]? = some w)
    (hR : CanonRepr S n w)
    (hrun : wRunF host ar callee (eraseL (cmpArmB C slot op k)) locals stack = some out) :
    out = .ok locals (b32 (cmpDen op n k) :: stack) := by
  have hk : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
    simpa [inI64Band, Bool.and_eq_true, decide_eq_true_eq] using hband
  rcases S.car n w hR.1 with ⟨s, sg, rfl⟩ | ⟨s, lty, les, sg, rfl⟩
  · have hs : s = n := S.smallElim n s sg hR.1
    subst hs
    cases op <;> simp [BinOp.isArith] at hop <;>
      · simp [cmpArmB, eraseL, eraseI, bigCmpArm, smallCmpInstr, wRunF, hget, b32] at hrun
        subst hrun
        simp [cmpDen, b32]
  · obtain ⟨hnb, hsgne⟩ := S.canonBig n s lty les sg hR.1 hR.2
    obtain ⟨hsign, _hnz⟩ := S.bigElim n s lty les sg hR.1
    have hLtIff : (sg < 0) ↔ n < k := by
      constructor
      · intro h; have := hsign.mp h; omega
      · intro h; exact hsign.mpr (by omega)
    have hGtIff : (0 < sg) ↔ k < n := by
      constructor
      · intro h
        have hnn : ¬ n < 0 := by intro hc; have := hsign.mpr hc; omega
        omega
      · intro h
        have hnn : ¬ sg < 0 := by intro hc; have := hsign.mp hc; omega
        omega
    have hNe : ¬ n = k := by
      intro he; subst he; omega
    have hLe : (n ≤ k) = (n < k) := by
      simp only [eq_iff_iff]
      constructor
      · intro h; omega
      · intro h; omega
    have hGe : (k ≤ n) = (k < n) := by
      simp only [eq_iff_iff]
      constructor
      · intro h; omega
      · intro h; omega
    cases op <;> simp [BinOp.isArith] at hop <;>
      · simp [cmpArmB, eraseL, eraseI, bigCmpArm, smallCmpInstr, wRunF, hget, b32] at hrun
        subst hrun
        simp [cmpDen, b32, hLtIff, hGtIff, hNe, hLe, hGe]

section Templates
variable {C : Nat} (S : CarrierSpec C)
  (box add sub mul cmp eq : List WVal → Option WVal)
  (Ctr : Contracts S box add sub mul cmp eq)
  (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (M : MCtx)
include Ctr

/-- Int against Int without a literal: `__aint_cmp` against `0`, or
    `__aint_eq` (and `i32.eqz`). -/
theorem intCmpTail_step
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (op : BinOp) (hop : op.isArith = false) (a b : Int) (wa wb : WVal)
    (ha : CanonRepr S a wa) (hb : CanonRepr S b wb)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (intCmpTail M op) wl (wb :: wa :: st) = some out) :
    out = .ok wl (b32 (cmpDen op a b) :: st) := by
  cases op <;> simp [BinOp.isArith] at hop
  · -- eq
    cases hr : eq [wa, wb] with
    | none => simp [intCmpTail, wRunF, hEq, popArgs_two, hr] at hrun
    | some r =>
        have hr' := Ctr.hEq a b wa wb r ha.1 hb.1 ha.2 hb.2 hr
        subst hr'
        simp [intCmpTail, wRunF, hEq, popArgs_two, hr] at hrun
        subst hrun
        by_cases h : a = b <;> simp [cmpDen, eqW, b32, h]
  · -- neq
    cases hr : eq [wa, wb] with
    | none => simp [intCmpTail, wRunF, hEq, popArgs_two, hr] at hrun
    | some r =>
        have hr' := Ctr.hEq a b wa wb r ha.1 hb.1 ha.2 hb.2 hr
        subst hr'
        simp [intCmpTail, wRunF, hEq, popArgs_two, hr] at hrun
        subst hrun
        by_cases h : a = b <;> simp [cmpDen, eqW, b32, h]
  all_goals
    cases hr : cmp [wa, wb] with
    | none => simp [intCmpTail, wRunF, hCmp, popArgs_two, hr] at hrun
    | some r =>
        have hr' := Ctr.hCmp a b wa wb r ha.1 hb.1 ha.2 hb.2 hr
        subst hr'
        simp [intCmpTail, wRunF, hCmp, popArgs_two, hr] at hrun
        subst hrun
        unfold cmpW
        by_cases h1 : a < b
        · simp [cmpDen, b32, h1] <;> omega
        · by_cases h2 : a = b
          · subst h2; simp [cmpDen, b32]
          · simp [cmpDen, b32, h1, h2] <;> omega

/-- Int arithmetic through the named helper contracts. -/
theorem arith_step
    (hAdd : host M.add = some (2, add)) (hSub : host M.sub = some (2, sub))
    (hMul : host M.mul = some (2, mul))
    (op : BinOp) (hop : op.isArith = true) (a b : Int) (wa wb : WVal)
    (ha : CanonRepr S a wa) (hb : CanonRepr S b wb)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee [.call (M.arithIdx op)] wl (wb :: wa :: st) = some out) :
    ∃ w, out = .ok wl (w :: st) ∧ SRepr S M (intBin op a b) w ∧
      HasTy M (intBin op a b) .int := by
  cases op <;> simp [BinOp.isArith] at hop
  · cases hr : add [wa, wb] with
    | none => simp [MCtx.arithIdx, wRunF, hAdd, popArgs_two, hr] at hrun
    | some r =>
        simp [MCtx.arithIdx, wRunF, hAdd, popArgs_two, hr] at hrun
        exact ⟨r, hrun.symm, by simp only [intBin, SRepr]; exact Ctr.hAdd a b wa wb r ha.1 hb.1 hr,
          by simp [intBin, HasTy]⟩
  · cases hr : sub [wa, wb] with
    | none => simp [MCtx.arithIdx, wRunF, hSub, popArgs_two, hr] at hrun
    | some r =>
        simp [MCtx.arithIdx, wRunF, hSub, popArgs_two, hr] at hrun
        exact ⟨r, hrun.symm, by simp only [intBin, SRepr]; exact Ctr.hSub a b wa wb r ha.1 hb.1 hr,
          by simp [intBin, HasTy]⟩
  · cases hr : mul [wa, wb] with
    | none => simp [MCtx.arithIdx, wRunF, hMul, popArgs_two, hr] at hrun
    | some r =>
        simp [MCtx.arithIdx, wRunF, hMul, popArgs_two, hr] at hrun
        exact ⟨r, hrun.symm, by simp only [intBin, SRepr]; exact Ctr.hMul a b wa wb r ha.1 hb.1 hr,
          by simp [intBin, HasTy]⟩

end Templates

theorem boolCmp_step (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (op : BinOp) (hop : op.isEquality = true) (x y : Bool) (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee [boolCmpInstr op] wl (b32 y :: b32 x :: st) = some out) :
    ∃ v, boolBin op x y = some (.b v) ∧ out = .ok wl (b32 v :: st) := by
  cases op <;> simp [BinOp.isEquality] at hop
  · refine ⟨x == y, rfl, ?_⟩
    cases x <;> cases y <;> simp [boolCmpInstr, wRunF, b32] at hrun ⊢ <;>
      exact hrun.symm
  · refine ⟨x != y, rfl, ?_⟩
    cases x <;> cases y <;> simp [boolCmpInstr, wRunF, b32] at hrun ⊢ <;>
      exact hrun.symm

theorem hasTyL_cons_inv {M : MCtx} {svs : List SVal} {t : Ty}
    {ts : List Ty} (h : HasTyL M svs (t :: ts)) :
    ∃ v vs, svs = v :: vs ∧ HasTy M v t ∧ HasTyL M vs ts := by
  cases svs with
  | nil => simp [HasTyL] at h
  | cons v vs => exact ⟨v, vs, rfl, h.1, h.2⟩

theorem hasTyL_nil_inv {M : MCtx} {svs : List SVal}
    (h : HasTyL M svs []) : svs = [] := by
  cases svs with
  | nil => rfl
  | cons _ _ => simp [HasTyL] at h

theorem sreprL_cons_inv {C : Nat} {S : CarrierSpec C} {M : MCtx} {v : SVal}
    {vs : List SVal} {ws : List WVal} (h : SReprL S M (v :: vs) ws) :
    ∃ w ws', ws = w :: ws' ∧ SRepr S M v w ∧ SReprL S M vs ws' := by
  cases ws with
  | nil => simp [SReprL] at h
  | cons w ws' => exact ⟨w, ws', rfl, h.1, h.2⟩

theorem sreprL_nil_inv {C : Nat} {S : CarrierSpec C} {M : MCtx} {ws : List WVal}
    (h : SReprL S M [] ws) : ws = [] := by
  cases ws with
  | nil => rfl
  | cons _ _ => simp [SReprL] at h

theorem hasTy_list {M : MCtx} {v : SVal} {t : Ty} (h : HasTy M v (.list t)) :
    v = .nil t ∨ ∃ x r, v = .cons t x r ∧ HasTy M x t ∧ HasTy M r (.list t) := by
  cases v <;> simp only [HasTy] at h
  · left; rw [h]
  · obtain ⟨rfl, hx, hr⟩ := h
    exact Or.inr ⟨_, _, rfl, hx, hr⟩

/-- A builtin call's tail after its arguments: the Bool builtins are one
    `i32` instruction, `List.prepend` builds the cons cell of the tail's
    type. -/
theorem builtin_step (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    {C : Nat} {S : CarrierSpec C} {M : MCtx}
    (bi : Builtin) (hnl : bi.listRole = none) (hnb : bi.isBytes = false)
    (hfi : bi ≠ .strFromInt) (hvg : bi ≠ .vecGet) (hmg : bi ≠ .mapGet)
    (ts : List Ty) (T : Ty)
    (hty : builtinTy M bi ts = some T)
    (svs : List SVal) (ws : List WVal) (hT : HasTyL M svs ts) (hr : SReprL S M svs ws)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (builtinTail M bi (some ts))) wl (ws.reverse ++ st) =
      some out) :
    ∃ sv w, builtinEval bi svs = some sv ∧ HasTy M sv T ∧ SRepr S M sv w ∧
      out = .ok wl (w :: st) := by
  unfold builtinTy at hty
  split at hty
  · simp only [Option.some.injEq] at hty
    subst hty
    obtain ⟨a, svs1, rfl, ha, hT1⟩ := hasTyL_cons_inv hT
    obtain ⟨b, svs2, rfl, hb, hT2⟩ := hasTyL_cons_inv hT1
    have := hasTyL_nil_inv hT2; subst this
    obtain ⟨wa, ws1, rfl, hwa, hr1⟩ := sreprL_cons_inv hr
    obtain ⟨wb, ws2, rfl, hwb, hr2⟩ := sreprL_cons_inv hr1
    have := sreprL_nil_inv hr2; subst this
    obtain ⟨x, rfl⟩ := hasTy_bool ha
    obtain ⟨y, rfl⟩ := hasTy_bool hb
    have hwa' := srepr_b hwa
    have hwb' := srepr_b hwb
    subst hwa' hwb'
    cases x <;> cases y <;>
      simp [builtinTail, eraseL, eraseI, wRunF, b32, builtinEval, HasTy, SRepr] at hrun ⊢ <;>
      exact hrun.symm
  · simp only [Option.some.injEq] at hty
    subst hty
    obtain ⟨a, svs1, rfl, ha, hT1⟩ := hasTyL_cons_inv hT
    obtain ⟨b, svs2, rfl, hb, hT2⟩ := hasTyL_cons_inv hT1
    have := hasTyL_nil_inv hT2; subst this
    obtain ⟨wa, ws1, rfl, hwa, hr1⟩ := sreprL_cons_inv hr
    obtain ⟨wb, ws2, rfl, hwb, hr2⟩ := sreprL_cons_inv hr1
    have := sreprL_nil_inv hr2; subst this
    obtain ⟨x, rfl⟩ := hasTy_bool ha
    obtain ⟨y, rfl⟩ := hasTy_bool hb
    have hwa' := srepr_b hwa
    have hwb' := srepr_b hwb
    subst hwa' hwb'
    cases x <;> cases y <;>
      simp [builtinTail, eraseL, eraseI, wRunF, b32, builtinEval, HasTy, SRepr] at hrun ⊢ <;>
      exact hrun.symm
  · simp only [Option.some.injEq] at hty
    subst hty
    obtain ⟨a, svs1, rfl, ha, hT1⟩ := hasTyL_cons_inv hT
    have := hasTyL_nil_inv hT1; subst this
    obtain ⟨wa, ws1, rfl, hwa, hr1⟩ := sreprL_cons_inv hr
    have := sreprL_nil_inv hr1; subst this
    obtain ⟨x, rfl⟩ := hasTy_bool ha
    have hwa' := srepr_b hwa
    subst hwa'
    cases x <;>
      simp [builtinTail, eraseL, eraseI, wRunF, b32, builtinEval, HasTy, SRepr] at hrun ⊢ <;>
      exact hrun.symm
  · rename_i t t'
    split at hty
    · rename_i htt
      subst htt
      simp only [Option.some.injEq] at hty
      subst hty
      obtain ⟨h, svs1, rfl, hh, hT1⟩ := hasTyL_cons_inv hT
      obtain ⟨tl, svs2, rfl, htl, hT2⟩ := hasTyL_cons_inv hT1
      have := hasTyL_nil_inv hT2; subst this
      obtain ⟨wh, ws1, rfl, hwh, hr1⟩ := sreprL_cons_inv hr
      obtain ⟨wt, ws2, rfl, hwt, hr2⟩ := sreprL_cons_inv hr1
      have := sreprL_nil_inv hr2; subst this
      simp [builtinTail, eraseL, eraseI, wRunF, popArgs_two] at hrun
      subst hrun
      refine ⟨.cons t h tl, .structv (M.listStruct t) [wh, wt], ?_, ⟨rfl, hh, htl⟩,
        ⟨wh, wt, rfl, hwh, hwt⟩, rfl⟩
      rcases hasTy_list htl with rfl | ⟨x, r, rfl, _, _⟩ <;> rfl
    · cases hty
  all_goals first | (simp [Builtin.isBytes] at hnb; done) | exact absurd rfl hfi |
    exact absurd rfl hvg | exact absurd rfl hmg | cases hty |
    (simp [Builtin.listRole] at hnl; done)

theorem builtinTy_vecGet_inv {M : MCtx} {ts : List Ty} {T : Ty}
    (h : builtinTy M .vecGet ts = some T) :
    ∃ t, ts = [.vec t, .int] ∧ t.hasDefault = true ∧ T = .option t := by
  rcases ts with _ | ⟨a, rest⟩
  · simp [builtinTy] at h
  rcases rest with _ | ⟨b, rest⟩
  · simp [builtinTy] at h
  rcases rest with _ | ⟨c, rest⟩
  · cases a <;> try {simp [builtinTy] at h}
    rename_i t
    cases b <;> try {simp [builtinTy] at h}
    simp only [builtinTy] at h
    split at h
    · rename_i hd
      simp only [Option.some.injEq] at h
      exact ⟨t, rfl, hd, h.symm⟩
    · cases h
  · simp [builtinTy] at h

theorem builtinTy_mapGet_inv {M : MCtx} {ts : List Ty} {T : Ty}
    (h : builtinTy M .mapGet ts = some T) :
    ∃ k v f, ts = [.map k v, k] ∧ k.containsEq = true ∧ v.hasDefault = true ∧
      M.mapHelper k v = some f ∧ T = .option v := by
  rcases ts with _ | ⟨a, _ | ⟨b, _ | ⟨c, rest⟩⟩⟩
  · simp [builtinTy] at h
  · simp [builtinTy] at h
  · cases a <;> try {simp [builtinTy] at h}
    rename_i k v
    simp only [builtinTy] at h
    split at h
    · rename_i hall
      simp only [Option.some.injEq] at h
      rcases hall with ⟨rfl, hk, hv, hh⟩
      simp only [Option.isSome_iff_exists] at hh
      obtain ⟨f, hf⟩ := hh
      exact ⟨k, v, f, rfl, hk, hv, hf, h.symm⟩
    · cases h
  · simp [builtinTy] at h

theorem mapGet_step (R : XHost S M host) (ar : Nat → Option Nat) (callee : Callee)
    {f : Nat}
    {kt vt : Ty} {m key : SVal} {wm wk : WVal} {wl st : List WVal} {out : Out}
    (hf : M.mapHelper kt vt = some f)
    (hm : HasTy M m (.map kt vt)) (hk : HasTy M key kt)
    (hrm : SRepr S M m wm) (hrk : SRepr S M key wk)
    (hrun : wRunF host ar callee (eraseL (builtinTail M .mapGet (some [.map kt vt, kt])))
      wl (wk :: wm :: st) = some out) :
    ∃ sv w, builtinEval .mapGet [m, key] = some sv ∧ HasTy M sv (.option vt) ∧
      SRepr S M sv w ∧ out = .ok wl (w :: st) := by
  obtain ⟨g, hg, hspec⟩ := R.mapHelper kt vt f hf
  simp only [builtinTail, hf, eraseL, eraseI] at hrun
  cases hr : g [wm, wk] with
  | none => simp [wRunF, hg, popArgs_two, hr] at hrun
  | some r =>
      simp [wRunF, hg, popArgs_two, hr] at hrun
      subst hrun
      obtain ⟨sv, he, ht, hs⟩ := hspec m key wm wk r hm hk hrm hrk hr
      exact ⟨sv, r, he, ht, hs, rfl⟩

/-- An `Int` interpolation part: the `String.fromInt` helper returns the
    decimal bytes of the Int (`XHost.fromInt`). -/
theorem fromInt_step {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
    (R : XHost S M host) (ar : Nat → Option Nat) (callee : Callee) (ts : List Ty) (T : Ty)
    (hty : builtinTy M .strFromInt ts = some T)
    (svs : List SVal) (ws : List WVal) (hT : HasTyL M svs ts) (hr : SReprL S M svs ws)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (builtinTail M .strFromInt (some ts))) wl
      (ws.reverse ++ st) = some out) :
    ∃ sv w, builtinEval .strFromInt svs = some sv ∧ HasTy M sv T ∧ SRepr S M sv w ∧
      out = .ok wl (w :: st) := by
  obtain ⟨rfl, rfl⟩ : ts = [.int] ∧ T = .string := by
    rcases ts with _ | ⟨t, _ | ⟨t', ts'⟩⟩
    · simp [builtinTy] at hty
    · cases t <;> simp [builtinTy] at hty
      subst hty
      exact ⟨rfl, rfl⟩
    · simp [builtinTy] at hty
  obtain ⟨a, svs1, rfl, ha, hT1⟩ := hasTyL_cons_inv hT
  have := hasTyL_nil_inv hT1; subst this
  obtain ⟨wa, ws1, rfl, hwa, hr1⟩ := sreprL_cons_inv hr
  have := sreprL_nil_inv hr1; subst this
  obtain ⟨x, rfl⟩ := hasTy_int ha
  obtain ⟨g, hg, hgs⟩ := R.fromInt
  simp only [builtinTail, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
    List.nil_append, List.cons_append] at hrun
  cases hq : g [wa] with
  | none => simp [wRunF, hg, popArgs_one, hq] at hrun
  | some r =>
      simp [wRunF, hg, popArgs_one, hq] at hrun
      subst hrun
      have hrr := hgs x wa r hwa.1 hq
      subst hrr
      exact ⟨.s (decBytes x), strW M (decBytes x), by simp [builtinEval], by simp [HasTy],
        by simp [SRepr], rfl⟩

/-! ## Strings and Floats -/

theorem newtype_false {M : MCtx} {tid : Nat} {fts : List Ty} (hR : M.recFields tid = some fts)
    (h2 : 2 ≤ fts.length) : M.newtype tid = false := by
  match fts, h2 with
  | _ :: _ :: _, _ => simp [MCtx.newtype, hR]

/-- A record of two or more fields is the struct of its type. -/
theorem srepr_record {C : Nat} {S : CarrierSpec C} {M : MCtx} {tid : Nat} {fts : List Ty}
    (hR : M.recFields tid = some fts) (h2 : 2 ≤ fts.length) (fs : List SVal) (w : WVal) :
    SRepr S M (.record tid fs) w ↔ ∃ ws, w = .structv (M.structOf tid) ws ∧ SReprL S M fs ws := by
  simp [SRepr, newtype_false hR h2]

theorem isWord_fields {M : MCtx} {tid : Nat} (h : M.isWord tid = true) :
    M.recFields tid = some [.int] := by
  simp only [MCtx.isWord, Bool.and_eq_true, decide_eq_true_eq] at h
  exact h.2

theorem isWord_false {M : MCtx} {tid : Nat} {fts : List Ty} (hR : M.recFields tid = some fts)
    (h2 : 2 ≤ fts.length) : M.isWord tid = false := by
  match fts, h2 with
  | _ :: _ :: _, _ => simp [MCtx.isWord, hR]

/-- A word record is the `i64` of its Int, in the i64 band. -/
theorem srepr_word {C : Nat} {S : CarrierSpec C} {M : MCtx} {tid : Nat}
    (h : M.isWord tid = true) (fs : List SVal) (w : WVal) :
    SRepr S M (.record tid fs) w ↔
      ∃ n, fs = [.i n] ∧ w = .i64v n ∧ -(2 ^ 63 : Int) ≤ n ∧ n < 2 ^ 63 := by
  have hn : M.newtype tid = true := by simp [MCtx.newtype, isWord_fields h]
  simp [SRepr, hn, h]

theorem wByteListEq_map : ∀ (x y : List Nat),
    wByteListEq (x.map fun (b : Nat) => .i32v (b : Int)) (y.map fun (b : Nat) => .i32v (b : Int)) =
      (x == y)
  | [], [] => rfl
  | [], _ :: _ => rfl
  | _ :: _, [] => rfl
  | a :: x, b :: y => by
      simp only [List.map_cons, wByteListEq, wByteListEq_map x y]
      by_cases h : a = b
      · subst h; simp
      · have : (a :: x == b :: y) = false := by simp [h]
        rw [this]
        have hc : ((a : Int) == (b : Int)) = false := by
          simp only [beq_eq_false_iff_ne, ne_eq]
          intro hab
          exact h (by exact_mod_cast hab)
        rw [hc]
        rfl

theorem stringEqW_strW (M : MCtx) (x y : List Nat) :
    stringEqW (strW M x) (strW M y) = (x == y) := by
  unfold stringEqW strW
  exact wByteListEq_map x y

theorem wByteAppend_map (acc : List WVal) : ∀ x : List Nat,
    wByteAppend (x.map fun (b : Nat) => .i32v (b : Int)) acc =
      some (x.map (fun (b : Nat) => .i32v (b : Int)) ++ acc)
  | [] => rfl
  | a :: x => by
      simp only [List.map_cons, wByteAppend]
      rw [wByteAppend_map acc x]
      rfl

theorem stringConcatParts_of {C : Nat} {S : CarrierSpec C} {M : MCtx} :
    ∀ {svs : List SVal} {ws : List WVal} {bs : List Nat},
    SReprL S M svs ws → strCat svs = some bs →
    stringConcatParts ws = some (bs.map fun (b : Nat) => .i32v (b : Int))
  | [], [], bs, _, hc => by
      simp only [strCat, Option.some.injEq] at hc
      subst hc
      rfl
  | v :: vs, w :: ws, bs, h, hc => by
      cases v with
      | s x =>
          simp only [strCat] at hc
          cases hr : strCat vs with
          | none => simp [hr] at hc
          | some rest =>
              simp only [hr, Option.map_some, Option.some.injEq] at hc
              subst hc
              have hw : w = strW M x := h.1
              subst hw
              have ih := stringConcatParts_of h.2 hr
              simp [stringConcatParts, ih, strW, wByteAppend_map]
      | _ => simp [strCat] at hc
  | [], _ :: _, _, h, _ => by simp [SReprL] at h
  | _ :: _, [], _, h, _ => by simp [SReprL] at h

theorem allStr_cons {t : Ty} {ts : List Ty} (h : allStr (t :: ts) = true) :
    t = .string ∧ (ts = [] ∨ allStr ts = true) := by
  cases t <;> cases ts <;> simp_all [allStr]

theorem strCat_of_allStr {M : MCtx} : ∀ {svs : List SVal} {ts : List Ty},
    HasTyL M svs ts → allStr ts = true → ∃ bs, strCat svs = some bs
  | [], [], _, h => by simp [allStr] at h
  | v :: vs, t :: ts, hT, ha => by
      obtain ⟨rfl, hrest⟩ := allStr_cons ha
      obtain ⟨x, rfl⟩ := hasTy_string hT.1
      rcases hrest with rfl | hrest
      · have := hasTyL_nil_inv hT.2
        subst this
        exact ⟨x, by simp [strCat]⟩
      · obtain ⟨bs, hbs⟩ := strCat_of_allStr hT.2 hrest
        exact ⟨x ++ bs, by simp [strCat, hbs]⟩
  | [], _ :: _, h, _ => by simp [HasTyL] at h
  | _ :: _, [], h, _ => by simp [HasTyL] at h

theorem floatCmp_step (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (op : BinOp) (hop : op.isFloatCmp = true) (x y : UInt64) (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee [floatCmpInstr op] wl (.f64v y :: .f64v x :: st) = some out) :
    ∃ v, floatBin op x y = some (.b v) ∧ out = .ok wl (b32 v :: st) := by
  cases op <;> simp [BinOp.isFloatCmp] at hop <;>
    simp only [floatCmpInstr, wRunF, Option.some.injEq] at hrun <;>
    exact ⟨_, rfl, hrun.symm⟩

section StrHost
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
  {ar : Nat → Option Nat} {callee : Callee}

/-- `__wasmgc_concat_n` over the Strings on the stack. -/
theorem concat_run (R : XHost S M host) {svs : List SVal} {ws : List WVal} {bs : List Nat}
    (hrep : SReprL S M svs ws) (hcat : strCat svs = some bs) (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (concatB M ws.length)) wl (ws.reverse ++ st) =
      some out) :
    out = .ok wl (strW M bs :: st) := by
  obtain ⟨g, hg, hgc⟩ := R.concat
  have hparts := stringConcatParts_of hrep hcat
  simp only [concatB, eraseL, eraseI, wRunF, popArgs_rev, hg, popArgs_one] at hrun
  cases hc : g [.arr M.strVec ws] with
  | none => simp [hc] at hrun
  | some c =>
      simp only [hc, Option.some.injEq] at hrun
      have h := hgc _ _ hc
      simp [stringConcatW, hparts] at h
      subst h
      try simp only [wRunF, Option.some.injEq] at hrun
      exact hrun.symm

/-- `__wasmgc_string_eq` (and `i32.eqz` for `!=`) on two Strings. -/
theorem streq_step (R : XHost S M host) (op : BinOp) (hs : op.isStrOp = true) (hne : op ≠ .add)
    (x y : List Nat) (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (strOpTail M op)) wl (strW M y :: strW M x :: st) =
      some out) :
    ∃ v, strBin op x y = some (.b v) ∧ out = .ok wl (b32 v :: st) := by
  obtain ⟨g, hg, hgc⟩ := R.streq
  cases hr : g [strW M x, strW M y] with
  | none =>
      cases op <;> simp [BinOp.isStrOp] at hs hne <;>
        simp [strOpTail, eraseL, eraseI, wRunF, hg, popArgs_two, hr] at hrun
  | some r =>
      have h := hgc _ _ _ hr
      rw [stringEqW_strW] at h
      subst h
      cases op <;> simp [BinOp.isStrOp] at hs hne
      · simp [strOpTail, eraseL, eraseI, wRunF, hg, popArgs_two, hr] at hrun
        exact ⟨_, rfl, hrun.symm⟩
      · simp [strOpTail, eraseL, eraseI, wRunF, hg, popArgs_two, hr] at hrun
        refine ⟨_, rfl, ?_⟩
        by_cases hxy : x = y <;> simp [b32, wRunF, hxy] at hrun ⊢ <;> exact hrun.symm

theorem toIndex_cond (n : Int) (len : Nat) (hlen : len < 2147483648) :
    (0 ≤ toIndexW n ∧ toIndexW n % 4294967296 < (len : Int) % 4294967296) ↔
      (0 ≤ n ∧ n < len) := by
  unfold toIndexW
  split <;> omega

/-- The bounds test of the fused `Vector.get`: `__aint_to_index` twice, the
    signed `>= 0` and the unsigned `< array.len`, conjoined. -/
theorem vecCond_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (ti : Nat)
    (g : List WVal → Option WVal) (hg : host ti = some (1, g)) (wl st : List WVal) (wi : WVal)
    (ws : List WVal) (a : Int) (i v ty : Nat)
    (hwi : wl[i]? = some wi) (hwv : wl[v]? = some (.arr ty ws)) (hr : g [wi] = some (.i32v a)) :
    wRunF host ar callee [.localGet i, .call ti, .i32Const 0, .i32GeS, .localGet i, .call ti,
      .localGet v, .arrayLen, .i32LtU, .i32And] wl st =
    some (.ok wl (.i32v (if 0 ≤ a ∧ a % 4294967296 < (ws.length : Int) % 4294967296 then 1 else 0)
      :: st)) := by
  simp [wRunF, hwi, hwv, hg, hr, popArgs_one, b32]
  by_cases h1 : 0 ≤ a <;> by_cases h2 : a % 4294967296 < (ws.length : Int) % 4294967296 <;>
    simp [h1, h2]
  all_goals first | exact h2 | exact Int.not_lt.mp h2

/-- The standalone Vector bounds test reads its array through the universal
subject scratch, so its byte shape includes the checked `ref.cast`. -/
theorem vecCondCast_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (M : MCtx)
    (X : LCtx) (g : List WVal → Option WVal) (hg : host M.toIndex = some (1, g))
    (wl st : List WVal) (wi : WVal) (ws : List WVal) (a : Int) (t : Ty)
    (hwi : wl[X.cmp]? = some wi) (hwv : wl[X.subj]? = some (.arr (M.vecStruct t) ws))
    (hr : g [wi] = some (.i32v a)) :
    wRunF host ar callee (eraseL (vecGetCondB M X t)) wl st =
    some (.ok wl (.i32v (if 0 ≤ a ∧ a % 4294967296 < (ws.length : Int) % 4294967296 then 1 else 0)
      :: st)) := by
  simp [vecGetCondB, eraseL, eraseI, wRunF, hwi, hwv, hg, hr, popArgs_one, b32]
  by_cases h1 : 0 ≤ a <;> by_cases h2 : a % 4294967296 < (ws.length : Int) % 4294967296 <;>
    simp [h1, h2]
  all_goals first | exact h2 | exact Int.not_lt.mp h2

/-- The fused `Vector.get`-or-default: in range, the element; otherwise the
    default's code runs. -/
theorem vecGetOr_step (R : XHost S M host) {v i : Nat} {t : Ty} {vs : List SVal} {n : Int}
    {wv wi : WVal} {wl st : List WVal} {dc : List BI} {out : Out}
    (hwv : wl[v]? = some wv) (hrv : SRepr S M (.vec t vs) wv)
    (hwi : wl[i]? = some wi) (hri : SRepr S M (.i n) wi)
    (hdc : ∀ k, escFreeL k (eraseL dc) = true)
    (hrun : wRunF host ar callee (eraseL (vecGetOrB M v i t dc)) wl st = some out) :
    ((0 ≤ n ∧ n < vs.length) ∧ ∃ x wx, vs[n.toNat]? = some x ∧ SRepr S M x wx ∧
      out = .ok wl (wx :: st)) ∨
    (¬(0 ≤ n ∧ n < vs.length) ∧ wRunF host ar callee (eraseL dc) wl st = some out) := by
  obtain ⟨g, hg, hgc⟩ := R.toIndex
  simp only [SRepr] at hrv hri
  obtain ⟨hlen, ws, rfl, hws⟩ := hrv
  have hwsl : ws.length = vs.length := (sreprL_length hws).symm
  cases hr : g [wi] with
  | none =>
      simp [vecGetOrB, eraseL, eraseI, wRunF, hwi, hg, popArgs_one, hr] at hrun
  | some r =>
      have hr' := hgc n wi r hri.1 hr
      subst hr'
      have hc := toIndex_cond n ws.length (by omega)
      have hpre := vecCond_run host ar callee M.toIndex g hg wl st wi ws (toIndexW n) i v
        (M.vecStruct t) hwi hwv hr
      have hsplit : eraseL (vecGetOrB M v i t dc) =
          [.localGet i, .call M.toIndex, .i32Const 0, .i32GeS, .localGet i, .call M.toIndex,
            .localGet v, .arrayLen, .i32LtU, .i32And] ++
          [.ifElse [.localGet v, .localGet i, .call M.toIndex, .arrayGet (M.vecStruct t)]
            (eraseL dc)] := rfl
      rw [hsplit, wRunF_append, hpre] at hrun
      have hseq := hrun
      simp only [seqOut] at hseq
      rw_if at hseq
      by_cases hin : 0 ≤ n ∧ n < vs.length
      · left
        have hC := hc.mpr (by rw [hwsl]; exact hin)
        simp only [hC, and_self, ↓reduceIte, Int.reduceEq] at hseq
        have hti : toIndexW n = n := by unfold toIndexW; split <;> omega
        obtain ⟨x, hx⟩ : ∃ x, vs[n.toNat]? = some x :=
          ⟨vs[n.toNat]'(by omega), List.getElem?_eq_getElem (by omega)⟩
        obtain ⟨wx, hwx, hsx⟩ := sreprL_get hws hx
        refine ⟨hin, x, wx, hx, hsx, ?_⟩
        simp [wRunF, hwi, hwv, hg, popArgs_one, hr, hti, hin.1, hwx] at hseq
        exact hseq.symm
      · right
        have hC : ¬(0 ≤ toIndexW n ∧ toIndexW n % 4294967296 < (ws.length : Int) % 4294967296) :=
          fun h => hin (by have := hc.mp h; rw [hwsl] at this; exact this)
        simp only [hC, ↓reduceIte] at hseq
        exact ⟨hin, hseq⟩

/-- A successful continuation whose next instruction reads a just-written
scratch proves that the write landed (the local may otherwise be absent). -/
theorem stash_read {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee}
    {j : Nat} {w : WVal} {wl st : List WVal} {xs ys : List WInstr} {out : Out}
    (hx : xs = .localGet j :: ys)
    (h : wRunF host ar callee xs (wl.set j w) st = some out) :
    (wl.set j w)[j]? = some w := by
  by_cases hj : j < wl.length
  · exact List.getElem?_set_self hj
  · subst hx
    have hn : (wl.set j w)[j]? = none := by
      rw [List.getElem?_eq_none]
      simp only [List.length_set]
      omega
    simp [wRunF, hn] at h

/-- Three concrete stack values are restored in source argument order. -/
theorem popArgs_three (a b c : WVal) (st : List WVal) :
    popArgs 3 (c :: b :: a :: st) = some ([a, b, c], st) := by
  unfold popArgs
  split
  · rename_i h; simp at h; omega
  · simp

/-- The default filler runs, pushes one value and touches no local. -/
theorem dflt_run {M : MCtx} (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (t : Ty) (ht : t.hasDefault = true) (wl st : List WVal) :
    ∃ d, wRunF host ar callee (eraseL (dfltB M t)) wl st = some (.ok wl (d :: st)) := by
  cases t <;> simp_all [Ty.hasDefault, dfltB, eraseL, eraseI, wRunF, popArgs_three]
  split <;> simp [eraseL, eraseI, wRunF]

/-- Standalone `Vector.get`: its operands are evaluated once before this
tail, then parked in the certificate scratches. The result is a represented
`Some` exactly in range and a represented `None` otherwise. -/
theorem vecGet_step (R : XHost S M host) (X : LCtx) {env : Nat → Option SVal}
    {t : Ty} {vs : List SVal} {n : Int}
    {wv wi : WVal} {wl st : List WVal} {out : Out}
    (hdt : t.hasDefault = true) (hvs : HasTyAll M vs t)
    (hrv : SRepr S M (.vec t vs) wv) (hri : SRepr S M (.i n) wi)
    (hl : LRel S M X env wl)
    (hrun : wRunF host ar callee (eraseL (vecGetB M X t)) wl (wi :: wv :: st) = some out) :
    ∃ sv w wl', builtinEval .vecGet [.vec t vs, .i n] = some sv ∧
      HasTy M sv (.option t) ∧ SRepr S M sv w ∧ out = .ok wl' (w :: st) ∧
      LRel S M X env wl' := by
  obtain ⟨g, hg, hgc⟩ := R.toIndex
  simp only [SRepr] at hrv hri
  obtain ⟨hlen, ws, rfl, hws⟩ := hrv
  have hwsl : ws.length = vs.length := (sreprL_length hws).symm
  by_cases hscratch : X.cmp = X.subj
  · simp [vecGetB, hscratch, eraseL, eraseI, wRunF] at hrun
  simp only [vecGetB, if_neg hscratch] at hrun
  let wl0 := (wl.set X.cmp wi).set X.subj (.arr (M.vecStruct t) ws)
  have hrun1 : wRunF host ar callee
      (eraseL ([.op (.localGet X.subj), .op (.refCast (M.vecStruct t)),
          .op (.localSet X.subj)] ++ vecGetCondB M X t ++
        [.ifElse (some (.option t)) (vecGetSomeB M X t) (vecGetNoneB M t)]))
      wl0 st = some out := by
    simpa [eraseL, eraseI, wRunF, wl0] using hrun
  have hsubj : wl0[X.subj]? = some (.arr (M.vecStruct t) ws) := stash_read rfl hrun1
  have hrun2 : wRunF host ar callee
      (eraseL (vecGetCondB M X t ++
        [.ifElse (some (.option t)) (vecGetSomeB M X t) (vecGetNoneB M t)]))
      wl0 st = some out := by
    simpa [eraseL, eraseI, wRunF, hsubj, list_set_stored hsubj] using hrun1
  have hread : ∃ w, wl0[X.cmp]? = some w := by
    simp only [vecGetCondB, eraseL_append, eraseL, eraseI, List.cons_append,
      List.nil_append] at hrun2
    cases hg' : wl0[X.cmp]? with
    | none => simp [wRunF, hg'] at hrun2
    | some w => exact ⟨w, rfl⟩
  have hwi : wl0[X.cmp]? = some wi := by
    dsimp [wl0]
    rw [List.getElem?_set_ne (fun h => hscratch h.symm)]
    by_cases hi : X.cmp < wl.length
    · exact List.getElem?_set_self hi
    · obtain ⟨w, hw⟩ := hread
      dsimp [wl0] at hw
      rw [List.getElem?_set_ne (fun h => hscratch h.symm)] at hw
      have hn : (wl.set X.cmp wi)[X.cmp]? = none := by
        rw [List.getElem?_eq_none]
        simp only [List.length_set]
        omega
      rw [hn] at hw
      cases hw
  cases hr : g [wi] with
  | none =>
      simp [vecGetCondB, eraseL, eraseI, wRunF, hwi, hg, popArgs_one, hr] at hrun2
  | some r =>
      have hr' := hgc n wi r hri.1 hr
      subst hr'
      have hc := toIndex_cond n ws.length (by omega)
      have hpre := vecCondCast_run host ar callee M X g hg wl0 st wi ws (toIndexW n) t
        hwi hsubj hr
      rw [eraseL_append, wRunF_append, hpre] at hrun2
      simp only [seqOut] at hrun2
      simp only [eraseL, eraseI] at hrun2
      rw_if at hrun2
      have hl0 := lrel_set_free (.arr (M.vecStruct t) ws)
        (lrel_set_free wi hl hl.1.1) hl.1.2.1
      by_cases hin : 0 ≤ n ∧ n < vs.length
      · have hC := hc.mpr (by rw [hwsl]; exact hin)
        simp only [hC, and_self, ↓reduceIte, Int.reduceEq] at hrun2
        have hti : toIndexW n = n := by unfold toIndexW; split <;> omega
        obtain ⟨x, hx⟩ : ∃ x, vs[n.toNat]? = some x :=
          ⟨vs[n.toNat]'(by omega), List.getElem?_eq_getElem (by omega)⟩
        obtain ⟨hlt, hx'⟩ := List.getElem?_eq_some_iff.mp hx
        obtain ⟨wx, hwx, hsx⟩ := sreprL_get hws hx
        simp [vecGetSomeB, eraseL, eraseI, wRunF, hsubj, hwi, hg, hr, hti, hwx,
          popArgs_one, popArgs_two] at hrun2
        obtain ⟨_, hout⟩ := hrun2
        subst out
        refine ⟨.some t x, .structv (M.optStruct t) [.i32v 1, wx], wl0, ?_, ?_, ?_, rfl, hl0⟩
        · simp [builtinEval, hin, List.getElem?_eq_getElem hlt, hx']
        · exact ⟨rfl, hasTyAll_get hvs hx⟩
        · exact ⟨wx, rfl, hsx⟩
      · have hC : ¬(0 ≤ toIndexW n ∧
            toIndexW n % 4294967296 < (ws.length : Int) % 4294967296) :=
          fun h => hin (by have := hc.mp h; rw [hwsl] at this; exact this)
        simp only [hC, ↓reduceIte] at hrun2
        obtain ⟨d, hd⟩ := dflt_run host ar callee (M := M) t hdt wl0 (.i32v 0 :: st)
        simp only [vecGetNoneB, eraseL_append, eraseL, eraseI, List.cons_append,
          List.nil_append, wRunF] at hrun2
        rw [wRunF_append, hd, seqOut] at hrun2
        simp [eraseL, eraseI, wRunF, popArgs_two] at hrun2
        subst hrun2
        refine ⟨.none t, .structv (M.optStruct t) [.i32v 0, d], wl0, ?_, ?_, ?_, rfl, hl0⟩
        · simp [builtinEval, hin]
        · simp [HasTy]
        · exact ⟨d, rfl⟩

end StrHost

theorem vecGetOr?_some {lb : LazyBuiltin} {o d : Expr} {v i : Nat}
    (h : vecGetOr? lb o d = some (v, i)) :
    lb = .optWithDefault ∧ o = .call (.builtin .vecGet) [.local v, .local i] ∧
      ∃ lit, d = .literal lit := by
  unfold vecGetOr? at h
  split at h
  · simp only [Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl⟩ := h
    exact ⟨rfl, rfl, _, rfl⟩
  · cases h

/-- `divOr?` names exactly the fused `Result.withDefault(Int.div/mod(a, b), k)`. -/
theorem divOr?_some {lb : LazyBuiltin} {o d : Expr} {m : Bool} {a b : Expr}
    (h : divOr? lb o d = some (m, a, b)) :
    lb = .resWithDefault ∧ o = .call (.builtin (if m then .intMod else .intDiv)) [a, b] ∧
      ∃ k, d = .literal (.int k) := by
  unfold divOr? at h
  split at h
  · simp only [Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl, rfl⟩ := h
    exact ⟨rfl, rfl, _, rfl⟩
  · simp only [Option.some.injEq, Prod.mk.injEq] at h
    obtain ⟨rfl, rfl, rfl⟩ := h
    exact ⟨rfl, rfl, _, rfl⟩
  · cases h

theorem lowerStrArms_head (M : MCtx) (X : LCtx) (Γ : Nat → Option Ty) (tail : Bool)
    (bt : Option Ty) (k : List Nat) (b : Expr) (r : Arms) :
    ∃ ys, eraseL (lowerStrArms M X Γ tail bt (.cons (.litStr k) b r)) =
      .localGet X.subj :: ys := by
  simp [lowerStrArms, eraseL, eraseI]

theorem extractB_head (ss idx : Nat) : ∀ (i : Nat) (bs : List Nat) (zs : List BI),
    bs.any (· != noSlot) = true →
    ∃ ys, eraseL (extractB ss idx i bs ++ zs) = .localGet ss :: ys
  | _, [], _, h => by simp at h
  | i, b :: bs, zs, h => by
      by_cases hb : b = noSlot
      · have h' : bs.any (· != noSlot) = true := by simpa [hb] using h
        obtain ⟨ys, hys⟩ := extractB_head ss idx (i + 1) bs zs h'
        refine ⟨ys, ?_⟩
        simpa [extractB, bindFieldB, hb] using hys
      · simp [extractB, bindFieldB, hb, eraseL, eraseI]

theorem tyTupArms_shape {M : MCtx} {n : Nat} {Γ : Nat → Option Ty} {tail : Bool} {tid : Nat}
    {arms : Arms} {T : Ty} {fts : List Ty}
    (hR : M.recFields tid = some fts) (h : tyTupArms M n Γ tail tid arms = some T) :
    ∃ bs b, 2 ≤ fts.length ∧ bs.any (· != noSlot) = true ∧ arms = .cons (.tuple bs) b .nil := by
  cases arms with
  | nil => simp [tyTupArms] at h
  | cons p b rest =>
      cases p
      case tuple bs =>
        cases rest with
        | cons _ _ _ => simp [tyTupArms] at h
        | nil =>
            simp only [tyTupArms, hR] at h
            split at h
            · rename_i hc
              exact ⟨bs, b, hc.1, hc.2, rfl⟩
            · cases h
      all_goals simp [tyTupArms] at h

theorem lowerTupArms_head {M : MCtx} {X : LCtx} {Γ : Nat → Option Ty} {tail : Bool} {tid : Nat}
    {arms : Arms} {bs : List Nat} {b : Expr} (hany : bs.any (· != noSlot) = true)
    (harms : arms = .cons (.tuple bs) b .nil) :
    ∃ ys, eraseL (lowerTupArms M X Γ tail tid arms) = .localGet X.subj :: ys := by
  subst harms
  simp only [lowerTupArms]
  exact extractB_head X.subj (M.structOf tid) 0 bs _ hany

/-! ## Binders, fillers and tag tests

The pieces the match and constructor templates share: the binder
extraction from a struct held in the subject scratch (one `local.set` per
non-ignored binder, in field order, mirrored by `bindTys` on the typing side
and `bindVals` on the value side), the default filler of an unused payload
field, and the Option / Result tag test. -/

theorem run_seq {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee}
    {xs ys : List WInstr} {l st l' st' : List WVal} {out : Out}
    (hx : wRunF host ar callee xs l st = some (.ok l' st'))
    (h : wRunF host ar callee (xs ++ ys) l st = some out) :
    wRunF host ar callee ys l' st' = some out := by
  rw [wRunF_append, hx] at h
  exact h

theorem run_seq_eq {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee}
    {xs ys : List WInstr} {l st l' st' : List WVal}
    (hx : wRunF host ar callee xs l st = some (.ok l' st')) :
    wRunF host ar callee (xs ++ ys) l st = wRunF host ar callee ys l' st' := by
  rw [wRunF_append, hx]
  rfl

theorem hasTyL_nil_inv' {M : MCtx} {svs : List SVal} (h : HasTyL M svs []) : svs = [] := by
  cases svs with
  | nil => rfl
  | cons _ _ => simp [HasTyL] at h

section Binders
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {X : LCtx}
  (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)

/-- A non-tail run is a run at any tail position. -/
theorem res_any_tail {tail : Bool} {env : Nat → Option SVal} {st : List WVal} {sv : SVal}
    {out : Out} (h : Res S M X false env st sv out) : Res S M X tail env st sv out := by
  cases out with
  | ok wl' st' => exact h
  | ret w => exact absurd h.1 (by simp)
  | br _ _ _ => exact h.elim

/-- The Option / Result tag test on the struct in the subject scratch. -/
theorem tagTest_run (ss idx : Nat) (tag : Int) (fs : List WVal) (wl st : List WVal)
    (hss : wl[ss]? = some (.structv idx (.i32v tag :: fs))) :
    wRunF host ar callee (eraseL (tagTestB ss idx)) wl st =
      some (.ok wl (b32 (tag = 1) :: st)) := by
  simp [tagTestB, eraseL, eraseI, wRunF, hss, b32]

/-- One binder read from field `i` of the struct in the scratch `ss`. -/
theorem bindField_run (ss idx i b : Nat) (ws : List WVal) (x : WVal) (wl st : List WVal)
    (hss : wl[ss]? = some (.structv idx ws)) (hx : ws[i]? = some x) :
    wRunF host ar callee (eraseL (bindFieldB ss idx i b)) wl st =
      some (.ok (if b = noSlot then wl else wl.set b x) st) := by
  by_cases hb : b = noSlot
  · simp [bindFieldB, hb, eraseL, wRunF]
  · simp [bindFieldB, hb, eraseL, eraseI, wRunF, hss, hx]

/-- The binder extraction of a constructor arm: it binds exactly what
    `bindVals` binds, keeps the relations, leaves the scratch alone, and a
    result for the extended environment is one for the original. -/
theorem extract_run (ss idx : Nat) (ws : List WVal) :
    ∀ (bs : List Nat) (i : Nat) (vs : List SVal) (ts : List Ty) (fs : List WVal)
      (env : Nat → Option SVal) (Γ Γ' : Nat → Option Ty) (wl st : List WVal),
      X.n ≤ ss →
      wl[ss]? = some (.structv idx ws) →
      (∀ j y, fs[j]? = some y → ws[i + j]? = some y) →
      HasTyL M vs ts → SReprL S M vs fs →
      bindTys X.n Γ bs ts = some Γ' →
      EnvTy M env Γ → LRel S M X env wl →
      ∃ env' wl', bindVals env bs vs = some env' ∧ EnvTy M env' Γ' ∧
        LRel S M X env' wl' ∧ wl'[ss]? = some (.structv idx ws) ∧
        wRunF host ar callee (eraseL (extractB ss idx i bs)) wl st = some (.ok wl' st) ∧
        (∀ tail st' sv o, Res S M X tail env' st' sv o → Res S M X tail env st' sv o)
  | [], i, vs, ts, fs, env, Γ, Γ', wl, st, hssn, hss, hws, hT, hR, hb, henv, hl => by
      cases ts with
      | cons _ _ => simp [bindTys] at hb
      | nil =>
          simp only [bindTys, Option.some.injEq] at hb
          subst hb
          have := hasTyL_nil_inv' hT
          subst this
          exact ⟨env, wl, by simp [bindVals], henv, hl, hss, by simp [extractB, eraseL, wRunF],
            fun _ _ _ _ h => h⟩
  | b :: bs, i, vs, ts, fs, env, Γ, Γ', wl, st, hssn, hss, hws, hT, hR, hb, henv, hl => by
      cases ts with
      | nil => simp [bindTys] at hb
      | cons t ts =>
          obtain ⟨v, vs', rfl, hvT, hT'⟩ := hasTyL_cons_inv hT
          obtain ⟨x, fs', rfl, hvx, hR'⟩ := sreprL_cons_inv hR
          have hx : ws[i]? = some x := by simpa using hws 0 x (by simp)
          have hws' : ∀ j y, fs'[j]? = some y → ws[i + 1 + j]? = some y := by
            intro j y hy
            have := hws (j + 1) y (by simpa using hy)
            rw [show i + (j + 1) = i + 1 + j by omega] at this
            exact this
          have hstep := bindField_run host ar callee ss idx i b ws x wl st hss hx
          by_cases hns : b = noSlot
          · simp only [bindTys, hns, ↓reduceIte] at hb
            rw [show (if b = noSlot then wl else wl.set b x) = wl by simp [hns]] at hstep
            obtain ⟨env', wl', hbv, henv', hl', hss', hrun', hres⟩ :=
              extract_run ss idx ws bs (i + 1) vs' ts fs' env Γ Γ' wl st hssn hss hws' hT' hR'
                hb henv hl
            refine ⟨env', wl', by simp [bindVals, hns, hbv], henv', hl', hss', ?_, hres⟩
            simp only [extractB, eraseL_append]
            rw [run_seq_eq hstep]
            exact hrun'
          · simp only [bindTys, hns, ↓reduceIte] at hb
            split at hb
            · rename_i hfresh
              obtain ⟨hbn, hΓb⟩ := hfresh
              rw [show (if b = noSlot then wl else wl.set b x) = wl.set b x by simp [hns]] at hstep
              have hbs : b ≠ ss := by omega
              have hss1 : (wl.set b x)[ss]? = some (.structv idx ws) := by
                rw [List.getElem?_set_ne (fun h => hbs h)]
                exact hss
              obtain ⟨env', wl', hbv, henv', hl', hss', hrun', hres⟩ :=
                extract_run ss idx ws bs (i + 1) vs' ts fs' (upd env b v) (upd Γ b t) Γ'
                  (wl.set b x) st hssn hss1 hws' hT' hR' hb (envTy_upd henv hvT)
                  (lrel_bind hl hbn hvx)
              refine ⟨env', wl', by simp [bindVals, hns, hbv], henv', hl', hss', ?_, ?_⟩
              · simp only [extractB, eraseL_append]
                rw [run_seq_eq hstep]
                exact hrun'
              · intro tl st' sv o h
                exact res_of_upd (envTy_free henv hΓb) (hres tl st' sv o h)
            · cases hb

/-- A single payload binder (Option / Result), field `i`. -/
theorem bindOne_run (ss idx i b : Nat) (ws : List WVal) (v : SVal) (t : Ty) (x : WVal)
    (env : Nat → Option SVal) (Γ Γ' : Nat → Option Ty) (wl st : List WVal)
    (hssn : X.n ≤ ss) (hss : wl[ss]? = some (.structv idx ws)) (hx : ws[i]? = some x)
    (hvT : HasTy M v t) (hvx : SRepr S M v x) (hb : bindOne X.n Γ b t = some Γ')
    (henv : EnvTy M env Γ) (hl : LRel S M X env wl) :
    ∃ env' wl', bindVals env [b] [v] = some env' ∧ EnvTy M env' Γ' ∧
      LRel S M X env' wl' ∧
      wRunF host ar callee (eraseL (bindFieldB ss idx i b)) wl st = some (.ok wl' st) ∧
      (∀ tail st' sv o, Res S M X tail env' st' sv o → Res S M X tail env st' sv o) := by
  have hws : ∀ j y, [x][j]? = some y → ws[i + j]? = some y := by
    intro j y hy
    cases j with
    | zero => simp at hy; subst hy; simpa using hx
    | succ j => simp at hy
  obtain ⟨env', wl', hbv, henv', hl', _, hrun, hres⟩ :=
    extract_run host ar callee ss idx ws [b] i [v] [t] [x] env Γ Γ' wl st hssn hss hws
      ⟨hvT, trivial⟩ ⟨hvx, trivial⟩ hb henv hl
  refine ⟨env', wl', hbv, henv', hl', ?_, hres⟩
  simpa [extractB, eraseL_append, eraseL] using hrun

end Binders

/-! ## Typing inversions -/

section TypingInv
variable {M : MCtx} {n : Nat} {Γ : Nat → Option Ty} {tail : Bool}

theorem tyOf_litInt_inv {k : Int} {T : Ty}
    (h : tyOf M n Γ tail (.literal (.int k)) = some T) :
    inI64Band k = true ∧ T = .int := by
  simp only [tyOf] at h
  split at h <;> simp_all

theorem tyOf_litBool_inv {v : Bool} {T : Ty}
    (h : tyOf M n Γ tail (.literal (.bool v)) = some T) : T = .bool := by
  simp only [tyOf, Option.some.injEq] at h
  exact h.symm

theorem tyOf_let_inv {b : Nat} {v body : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.let_ b v body) = some T) :
    b < n ∧ Γ b = none ∧ ∃ Tv, tyOf M n Γ false v = some Tv ∧
      tyOf M n (upd Γ b Tv) tail body = some T := by
  simp only [tyOf] at h
  split at h
  · rename_i hc
    split at h
    · rename_i Tv hv
      exact ⟨hc.1, hc.2, Tv, hv, h⟩
    · simp at h
  · simp at h

theorem tyOf_callFn_inv {f : Nat} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.fn f) args) = some T) :
    ∃ sig, M.sigs f = some sig ∧ tysOf M n Γ args = some sig.params ∧ T = sig.ret := by
  simp only [tyOf] at h
  split at h
  · rename_i sig ts hs hts
    split at h
    · simp_all
    · simp at h
  · simp at h

theorem tyOf_callBuiltin_inv {bi : Builtin} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.builtin bi) args) = some T) :
    ∃ ts, tysOf M n Γ args = some ts ∧ builtinTy M bi ts = some T := by
  simp only [tyOf] at h
  split at h
  · rename_i ts hts
    exact ⟨ts, hts, h⟩
  · simp at h

theorem tyOf_tailCall_inv {f : Nat} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.tailCall f args) = some T) :
    tail = true ∧ ∃ sig, M.sigs f = some sig ∧ tysOf M n Γ args = some sig.params ∧
      T = sig.ret := by
  simp only [tyOf] at h
  split at h
  · rename_i ht
    refine ⟨ht, ?_⟩
    split at h
    · rename_i sig ts hs hts
      split at h
      · simp_all
      · simp at h
    · simp at h
  · simp at h

theorem tyOf_binOp_inv {op : BinOp} {l r : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.binOp op l r) = some T) :
    (tyOf M n Γ false l = some .int ∧ tyOf M n Γ false r = some .int ∧
      T = if op.isArith then .int else .bool) ∨
    (tyOf M n Γ false l = some .bool ∧ tyOf M n Γ false r = some .bool ∧
      op.isEquality = true ∧ T = .bool) ∨
    (tyOf M n Γ false l = some .float ∧ tyOf M n Γ false r = some .float ∧
      op.isFloatCmp = true ∧ T = .bool) ∨
    (tyOf M n Γ false l = some .string ∧ tyOf M n Γ false r = some .string ∧
      ((op = .add ∧ T = .string) ∨ (op.isStrOp = true ∧ op ≠ .add ∧ T = .bool))) := by
  simp only [tyOf] at h
  split at h
  · rename_i hl hr
    left
    refine ⟨hl, hr, ?_⟩
    split at h <;> simp_all
  · rename_i hl hr
    right; left
    split at h
    · simp_all
    · simp at h
  · rename_i hl hr
    right; right; left
    split at h
    · simp_all
    · simp at h
  · rename_i hl hr
    right; right; right
    refine ⟨hl, hr, ?_⟩
    split at h
    · simp_all
    · split at h
      · rename_i hne hs
        simp only [Option.some.injEq] at h
        exact Or.inr ⟨hs, hne, h.symm⟩
      · simp at h
  · simp at h

theorem tyOf_neg_inv {e : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.neg e) = some T) : tyOf M n Γ false e = some .int ∧ T = .int := by
  simp only [tyOf] at h
  split at h <;> simp_all

theorem tyOf_ite_inv {c t e : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.ifThenElse c t e) = some T) :
    tyOf M n Γ false c = some .bool ∧ tyOf M n Γ tail t = some T ∧
      tyOf M n Γ tail e = some T := by
  simp only [tyOf] at h
  split at h
  · split at h <;> simp_all
  · simp at h

theorem tyOf_rec_inv {tid : Nat} {fs : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.recordCreate tid fs) = some T) :
    ∃ fts, M.recFields tid = some fts ∧ tysOf M n Γ fs = some fts ∧
      (2 ≤ fts.length ∨ M.isWord tid = true) ∧ T = .record tid := by
  simp only [tyOf] at h
  split at h
  · rename_i fts ts hR hts
    split at h
    · rename_i hc
      simp only [Option.some.injEq] at h
      exact ⟨fts, hR, hc.2 ▸ hts, hc.1, h.symm⟩
    · simp at h
  · simp at h

theorem tyOf_proj_inv {tid i : Nat} {base : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.project tid i base) = some T) :
    tyOf M n Γ false base = some (.record tid) ∧
      ∃ fts, M.recFields tid = some fts ∧ (2 ≤ fts.length ∨ M.isWord tid = true) ∧
        fts[i]? = some T := by
  simp only [tyOf] at h
  split at h
  · rename_i tid' fts hb hR
    split at h
    · rename_i hc
      obtain ⟨rfl, h2⟩ := hc
      exact ⟨hb, fts, hR, h2, h⟩
    · simp at h
  · simp at h

theorem tysOf_cons_inv {e : Expr} {es : List Expr} {Ts : List Ty}
    (h : tysOf M n Γ (e :: es) = some Ts) :
    ∃ t ts, tyOf M n Γ false e = some t ∧ tysOf M n Γ es = some ts ∧ Ts = t :: ts := by
  simp only [tysOf] at h
  split at h <;> simp_all

theorem tysOf_length : ∀ {es : List Expr} {ts : List Ty}, tysOf M n Γ es = some ts →
    ts.length = es.length
  | [], ts, h => by simp [tysOf] at h; subst h; rfl
  | e :: es, ts, h => by
      obtain ⟨t, ts', _, hts, rfl⟩ := tysOf_cons_inv h
      simp [tysOf_length hts]

theorem tyOf_lazy_inv {lb : LazyBuiltin} {o d : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.lazy lb) [o, d]) = some T) :
    (vecGetOr? lb o d = none ∧ divOr? lb o d = none ∧ ∃ to td, tyOf M n Γ false o = some to ∧
      tyOf M n Γ false d = some td ∧ lazyTy lb to td = some T) ∨
    (∃ v i t, vecGetOr? lb o d = some (v, i) ∧ Γ v = some (.vec t) ∧ Γ i = some .int ∧
      tyOf M n Γ false d = some t ∧ T = t) ∨
    (vecGetOr? lb o d = none ∧ ∃ m a b, divOr? lb o d = some (m, a, b) ∧
      tyOf M n Γ false a = some .int ∧ tyOf M n Γ false b = some .int ∧
      tyOf M n Γ false d = some .int ∧ T = .int) := by
  simp only [tyOf] at h
  split at h
  · rename_i v i hvg
    right; left
    split at h
    · rename_i t td hv hi hd
      split at h
      · rename_i htd
        subst htd
        simp only [Option.some.injEq] at h
        exact ⟨v, i, td, hvg, hv, hi, hd, h.symm⟩
      · simp at h
    · simp at h
  · rename_i hvg
    split at h
    · rename_i p hdg
      right; right
      obtain ⟨m, a, b⟩ := p
      obtain ⟨_, ho, _⟩ := divOr?_some hdg
      split at h
      · rename_i hc
        obtain ⟨hops, hd⟩ := hc
        simp only [Option.some.injEq] at h
        rw [ho] at hops
        simp only [tyDivOperands, tysOf] at hops
        refine ⟨hvg, m, a, b, hdg, ?_, ?_, hd, h.symm⟩
        · cases ha : tyOf M n Γ false a <;> cases hb : tyOf M n Γ false b <;>
            simp only [ha, hb] at hops <;> (try cases hops)
          rename_i ta tb
          cases ta <;> cases tb <;> simp_all
        · cases ha : tyOf M n Γ false a <;> cases hb : tyOf M n Γ false b <;>
            simp only [ha, hb] at hops <;> (try cases hops)
          rename_i ta tb
          cases ta <;> cases tb <;> simp_all
      · cases h
    · rename_i hdg
      left
      refine ⟨hvg, hdg, ?_⟩
      split at h
      · rename_i to td ho hd
        exact ⟨to, td, ho, hd, h⟩
      · simp at h

theorem tyOf_pick_inv {pb : PickBuiltin} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.pick pb) args) = some T) :
    ∃ a b, args = [a, b] ∧ tyOf M n Γ false a = some .int ∧
      tyOf M n Γ false b = some .int ∧ T = .int := by
  rcases args with _ | ⟨a, _ | ⟨b, _ | ⟨e3, rest⟩⟩⟩
  · simp [tyOf] at h
  · simp [tyOf] at h
  · simp only [tyOf] at h
    cases ha : tyOf M n Γ false a with
    | none => simp [ha] at h
    | some ta =>
        cases hb : tyOf M n Γ false b with
        | none => simp [ha, hb] at h
        | some tb =>
            cases ta <;> cases tb <;> simp [ha, hb] at h
            exact ⟨a, b, rfl, ha, hb, h.symm⟩
  · simp [tyOf] at h

theorem tyOf_bitwise_inv {bb : BitwiseBuiltin} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.bitwise bb) args) = some T) :
    ∃ a b, args = [a, b] ∧ tyOf M n Γ false a = some .int ∧
      tyOf M n Γ false b = some .int ∧ T = .int := by
  rcases args with _ | ⟨a, _ | ⟨b, _ | ⟨e3, rest⟩⟩⟩
  · simp [tyOf] at h
  · simp [tyOf] at h
  · simp only [tyOf] at h
    cases ha : tyOf M n Γ false a with
    | none => simp [ha] at h
    | some ta =>
        cases hb : tyOf M n Γ false b with
        | none => simp [ha, hb] at h
        | some tb =>
            cases ta <;> cases tb <;> simp [ha, hb] at h
            exact ⟨a, b, rfl, ha, hb, h.symm⟩
  · simp [tyOf] at h

theorem tyOf_intrinsic_inv {ie : Intrinsic} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.call (.intrinsic ie) args) = some T) :
    ∃ a k, args = [a, .literal (.int k)] ∧ k ≠ 0 ∧ inI64Band k = true ∧
      tyOf M n Γ false a = some .int ∧ T = .int := by
  rcases args with _ | ⟨a, _ | ⟨dv, _ | ⟨e3, rest⟩⟩⟩
  · simp [tyOf] at h
  · simp [tyOf] at h
  · simp only [tyOf] at h
    cases hdv : divisorLit? dv with
    | none => simp [hdv] at h
    | some k =>
        cases ha : tyOf M n Γ false a with
        | none => simp [hdv, ha] at h
        | some ta =>
            cases ta <;> simp [hdv, ha] at h
            subst h
            unfold divisorLit? at hdv
            split at hdv
            · rename_i k'
              split at hdv
              · rename_i hc
                simp only [Option.some.injEq] at hdv
                subst hdv
                exact ⟨a, k', rfl, hc.1, hc.2, ha, rfl⟩
              · cases hdv
            · cases hdv
  · simp [tyOf] at h

theorem tyOf_litFloat_inv {bits : UInt64} {T : Ty}
    (h : tyOf M n Γ tail (.literal (.float bits)) = some T) : T = .float := by
  simp only [tyOf, Option.some.injEq] at h
  exact h.symm

theorem tyOf_litStr_inv {bytes : List Nat} {T : Ty}
    (h : tyOf M n Γ tail (.literal (.str bytes)) = some T) : T = .string := by
  simp only [tyOf, Option.some.injEq] at h
  exact h.symm

theorem tyOf_interp_inv {parts : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.interp parts) = some T) :
    ∃ ts, tysOf M n Γ parts = some ts ∧ allStr ts = true ∧ T = .string := by
  simp only [tyOf] at h
  split at h
  · rename_i ts hts
    split at h
    · rename_i ha
      simp only [Option.some.injEq] at h
      exact ⟨ts, hts, ha, h.symm⟩
    · simp at h
  · simp at h

theorem tyOf_list_inv {t : Ty} {items : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.list t items) = some T) :
    T = .list t ∧ (items = [] ∨ ∃ f ts, items.isEmpty = false ∧ M.listCons t = some f ∧
      M.sigs f = some (consSig t) ∧ tysOf M n Γ items = some ts ∧ ∀ x ∈ ts, x = t) := by
  simp only [tyOf] at h
  split at h
  · rename_i he
    simp only [Option.some.injEq] at h
    exact ⟨h.symm, Or.inl (List.isEmpty_iff.mp he)⟩
  · rename_i he
    split at h
    · rename_i f ts hf hts
      split at h
      · rename_i hc
        simp only [Option.some.injEq] at h
        refine ⟨h.symm, Or.inr ⟨f, ts, by simpa using he, hf, hc.1, hts, ?_⟩⟩
        have h2 := hc.2
        simp only [List.all_eq_true, decide_eq_true_eq] at h2
        exact h2
      · simp at h
    · simp at h

theorem tyOf_try_inv {e : Expr} {R T : Ty}
    (h : tyOf M n Γ tail (.try_ e R) = some T) :
    ∃ er t', tyOf M n Γ false e = some (.result T er) ∧ R = .result t' er ∧
      t'.hasDefault = true ∧ er.hasDefault = true := by
  simp only [tyOf] at h
  cases he : tyOf M n Γ false e with
  | none => simp [he] at h
  | some te =>
      rw [he] at h
      cases te with
      | result t E =>
          cases R with
          | result t' E' =>
              simp only at h
              split at h
              · rename_i hc
                obtain ⟨rfl, h2, h3⟩ := hc
                simp only [Option.some.injEq] at h
                subst h
                exact ⟨E, t', rfl, rfl, h2, h3⟩
              · cases h
          | _ => simp at h
      | _ => simp at h

theorem tyOf_scope_inv {e : Expr} {T : Ty}
    (h : tyOf M n Γ tail (.scope e) = some T) :
    tail = true ∧ tyOf M n Γ true e = some T ∧ ∀ R ∈ bareTries e, R = T := by
  simp only [tyOf] at h
  split at h
  · rename_i ht
    split at h
    · rename_i T' hte
      split at h
      · rename_i hall
        cases h
        refine ⟨ht, hte, fun R hR => ?_⟩
        have := List.all_eq_true.mp hall R hR
        simpa using this
      · cases h
    · cases h
  · cases h

theorem tyOf_construct_inv {c : CtorTag} {ty : Ty} {args : List Expr} {T : Ty}
    (h : tyOf M n Γ tail (.construct c ty args) = some T) :
    ∃ ts, tysOf M n Γ args = some ts ∧ ctorTy M c ty ts = some T := by
  simp only [tyOf] at h
  split at h
  · rename_i ts hts
    exact ⟨ts, hts, h⟩
  · simp at h

theorem tyOf_match_inv {s : Expr} {arms : Arms} {T : Ty}
    (h : tyOf M n Γ tail (.match_ s arms) = some T) :
    ∃ Ts, tyOf M n Γ false s = some Ts ∧
      ((Ts = .int ∧ arms.firstLit = true ∧ tyIntArms M n Γ tail arms = some T) ∨
       (Ts = .bool ∧ tyBoolArms M n Γ tail arms = some T) ∨
       (∃ t, Ts = .option t ∧ tyOptArms M n Γ tail t arms = some T) ∨
       (∃ t e, Ts = .result t e ∧ tyResArms M n Γ tail t e arms = some T) ∨
       (∃ tid, Ts = .sum tid ∧ sumOk M tid = true ∧ varExhaustive M tid arms = true ∧
          1 ≤ arms.length ∧ tyVarArms M n Γ tail tid arms = some T) ∨
       (Ts = .string ∧ tyStrArms M n Γ tail arms = some T) ∨
       (∃ tid, Ts = .record tid ∧ tyTupArms M n Γ tail tid arms = some T) ∨
       (∃ t, Ts = .list t ∧ tyListArms M n Γ tail t arms = some T)) := by
  simp only [tyOf] at h
  split at h
  · rename_i hs
    split at h
    · rename_i hfl
      exact ⟨_, hs, Or.inl ⟨rfl, hfl, h⟩⟩
    · cases h
  · rename_i hs
    exact ⟨_, hs, Or.inr (Or.inl ⟨rfl, h⟩)⟩
  · rename_i t hs
    exact ⟨_, hs, Or.inr (Or.inr (Or.inl ⟨t, rfl, h⟩))⟩
  · rename_i t e hs
    exact ⟨_, hs, Or.inr (Or.inr (Or.inr (Or.inl ⟨t, e, rfl, h⟩)))⟩
  · rename_i tid hs
    split at h
    · rename_i hc
      obtain ⟨h1, h2, h3⟩ := hc
      exact ⟨_, hs, Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨tid, rfl, h1, h2, h3, h⟩))))⟩
    · cases h
  · rename_i hs
    exact ⟨_, hs, Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨rfl, h⟩)))))⟩
  · rename_i tid hs
    exact ⟨_, hs, Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl ⟨tid, rfl, h⟩))))))⟩
  · rename_i t hs
    exact ⟨_, hs, Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr ⟨t, rfl, h⟩))))))⟩
  · cases h

end TypingInv

theorem litInt?_some {e : Expr} {k : Int} (h : litInt? e = some k) : e = .literal (.int k) := by
  unfold litInt? at h
  split at h <;> simp_all

theorem slot?_some {e : Expr} {i : Nat} (h : slot? e = some i) : e = .local i := by
  unfold slot? at h
  split at h <;> simp_all

/-! ## Match shapes: first-match meaning of the admitted arm shapes -/

theorem lowerIntArms_firstLit (M : MCtx) (X : LCtx) (Γ : Nat → Option Ty) (tail : Bool)
    (sc : List BI) (bt : Option Ty) {arms : Arms} (h : arms.firstLit = true) :
    ∃ ys, lowerIntArms M X Γ tail sc bt arms = sc ++ ys := by
  cases arms with
  | nil => simp [Arms.firstLit] at h
  | cons p b rest =>
      cases p <;> simp [Arms.firstLit] at h
      exact ⟨_, rfl⟩

theorem ctorFields_lt {M : MCtx} {tid c : Nat} {fts : List Ty}
    (h : ctorFields M tid c = some fts) :
    ∃ cs, M.sumCtors tid = some cs ∧ c < cs.length := by
  unfold ctorFields at h
  cases hs : M.sumCtors tid with
  | none => simp [hs] at h
  | some cs =>
      refine ⟨cs, rfl, ?_⟩
      simp only [hs, Option.bind_some] at h
      rcases Nat.lt_or_ge c cs.length with hc | hc
      · exact hc
      · rw [List.getElem?_eq_none hc] at h; cases h

/-- `sumOk` makes the constructor struct indices of one sum pairwise
    distinct, so the interpreter's exact `ref.test` separates them. -/
theorem sumOk_inj {M : MCtx} {tid a b : Nat} {fa fb : List Ty} (hok : sumOk M tid = true)
    (ha : ctorFields M tid a = some fa) (hb : ctorFields M tid b = some fb)
    (h : M.ctorStruct tid a = M.ctorStruct tid b) : a = b := by
  obtain ⟨cs, hcs, hal⟩ := ctorFields_lt ha
  obtain ⟨cs', hcs', hbl⟩ := ctorFields_lt hb
  rw [hcs] at hcs'
  cases hcs'
  unfold sumOk at hok
  rw [hcs] at hok
  simp only [List.all_eq_true, List.mem_range] at hok
  have := hok a hal b hbl
  simpa [h] using this

theorem varExhaustive_covers {M : MCtx} {tid c : Nat} {arms : Arms} {fts : List Ty}
    (hex : varExhaustive M tid arms = true) (hc : ctorFields M tid c = some fts) :
    coversB c arms = true := by
  obtain ⟨cs, hcs, hcl⟩ := ctorFields_lt hc
  unfold varExhaustive at hex
  rw [hcs] at hex
  simp only [List.all_eq_true, List.mem_range] at hex
  exact hex c hcl

theorem optPick_spec {p1 p2 : Pat} {swap : Bool} {sb : Nat}
    (h : optPick p1 p2 = some (swap, sb)) :
    (swap = false ∧ p1 = .ctor .some [sb] ∧ (p2 = .ctor .none [] ∨ p2 = .wild)) ∨
    (swap = true ∧ p1 = .ctor .none [] ∧
      (p2 = .ctor .some [sb] ∨ (p2 = .wild ∧ sb = noSlot))) := by
  unfold optPick at h
  split at h <;> simp_all

theorem resPick_spec {p1 p2 : Pat} {swap : Bool} {ob eb : Nat}
    (h : resPick p1 p2 = some (swap, ob, eb)) :
    (swap = false ∧ p1 = .ctor .ok [ob] ∧
      (p2 = .ctor .err [eb] ∨ (p2 = .wild ∧ eb = noSlot))) ∨
    (swap = true ∧ p1 = .ctor .err [eb] ∧
      (p2 = .ctor .ok [ob] ∨ (p2 = .wild ∧ ob = noSlot))) := by
  unfold resPick at h
  split at h <;> simp_all

theorem listPick_spec {p1 p2 : Pat} {swap : Bool} {hd tl : Nat}
    (h : listPick p1 p2 = some (swap, hd, tl)) :
    (swap = false ∧ p1 = .emptyList ∧
      (p2 = .cons hd tl ∨ (p2 = .wild ∧ hd = noSlot ∧ tl = noSlot))) ∨
    (swap = true ∧ p1 = .cons hd tl ∧ (p2 = .emptyList ∨ p2 = .wild)) := by
  cases p1 <;> cases p2 <;> simp [listPick] at h <;> obtain ⟨rfl, rfl, rfl⟩ := h <;> simp

/-- The typing of a List match fixes its shape: two arms, a `listPick`
    shape, fresh head and tail binders, and one type for both bodies. -/
theorem tyListArms_shape {M : MCtx} {n : Nat} {Γ : Nat → Option Ty} {tail : Bool} {t : Ty}
    {arms : Arms} {T : Ty} (h : tyListArms M n Γ tail t arms = some T) :
    ∃ p1 b1 p2 b2 swap hd tl Γc, arms = .cons p1 b1 (.cons p2 b2 .nil) ∧
      listPick p1 p2 = some (swap, hd, tl) ∧
      bindTys n Γ [hd, tl] [t, .list t] = some Γc ∧
      tyOf M n Γ tail (if swap then b2 else b1) = some T ∧
      tyOf M n Γc tail (if swap then b1 else b2) = some T := by
  match arms, h with
  | .nil, h => simp [tyListArms] at h
  | .cons _ _ .nil, h => simp [tyListArms] at h
  | .cons _ _ (.cons _ _ (.cons _ _ _)), h => simp [tyListArms] at h
  | .cons p1 b1 (.cons p2 b2 .nil), h =>
      simp only [tyListArms] at h
      cases hpk : listPick p1 p2 with
      | none => simp [hpk] at h
      | some pr =>
          obtain ⟨swap, hd, tl⟩ := pr
          simp only [hpk] at h
          cases hb : bindTys n Γ [hd, tl] [t, .list t] with
          | none => simp [hb] at h
          | some Γc =>
              simp only [hb] at h
              cases swap with
              | false =>
                  simp only at h
                  cases h1 : tyOf M n Γ tail b1 with
                  | none => simp [h1] at h
                  | some a =>
                      cases h2 : tyOf M n Γc tail b2 with
                      | none => simp [h1, h2] at h
                      | some c =>
                          simp only [h1, h2] at h
                          by_cases hac : a = c
                          · subst hac
                            simp only [↓reduceIte, Option.some.injEq] at h
                            subst h
                            exact ⟨p1, b1, p2, b2, false, hd, tl, Γc, rfl, hpk, hb,
                              by simpa using h1, by simpa using h2⟩
                          · simp [hac] at h
              | true =>
                  simp only at h
                  cases h1 : tyOf M n Γc tail b1 with
                  | none => simp [h1] at h
                  | some a =>
                      cases h2 : tyOf M n Γ tail b2 with
                      | none => simp [h1, h2] at h
                      | some c =>
                          simp only [h1, h2] at h
                          by_cases hac : a = c
                          · subst hac
                            simp only [↓reduceIte, Option.some.injEq] at h
                            subst h
                            exact ⟨p1, b1, p2, b2, true, hd, tl, Γc, rfl, hpk, hb,
                              by simpa using h2, by simpa using h1⟩
                          · simp [hac] at h

section ShapeEval
variable (F : Nat → List SVal → Option SVal) (env : Nat → Option SVal)

/-- The List shapes pick the `[]` arm for the empty list. -/
theorem evalList_nil {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {hd tl : Nat} {t : Ty}
    (h : listPick p1 p2 = some (swap, hd, tl)) :
    evalArms F env (.nil t) (.cons p1 b1 (.cons p2 b2 .nil)) =
      eval F env (if swap then b2 else b1) := by
  rcases listPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | rfl⟩ <;>
    simp [evalArms, patMatch, bindVals]

/-- The List shapes pick the cons arm for a cons cell, binding head and tail. -/
theorem evalList_cons {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {hd tl : Nat} {t : Ty}
    {x r : SVal} (h : listPick p1 p2 = some (swap, hd, tl)) :
    evalArms F env (.cons t x r) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [hd, tl] [x, r] with
      | some env' => eval F env' (if swap then b1 else b2)
      | none => none := by
  rcases listPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | rfl⟩ <;>
    simp [evalArms, patMatch, bindVals, noSlot] <;> rfl

/-- The Option shapes pick the `Some` arm for a `Some` value, binding `sb`. -/
theorem evalOpt_some {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {sb : Nat} {t : Ty}
    {x : SVal} (h : optPick p1 p2 = some (swap, sb)) :
    evalArms F env (.some t x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [sb] [x] with
      | some env' => eval F env' (if swap then b2 else b1)
      | none => none := by
  rcases optPick_spec h with ⟨rfl, rfl, rfl | rfl⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [evalArms, patMatch, bindVals, noSlot] <;> rfl

theorem evalOpt_none {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {sb : Nat} {t : Ty}
    (h : optPick p1 p2 = some (swap, sb)) :
    evalArms F env (.none t) (.cons p1 b1 (.cons p2 b2 .nil)) =
      eval F env (if swap then b1 else b2) := by
  rcases optPick_spec h with ⟨rfl, rfl, rfl | rfl⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [evalArms, patMatch, bindVals]

theorem evalRes_ok {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {ob eb : Nat} {t e : Ty}
    {x : SVal} (h : resPick p1 p2 = some (swap, ob, eb)) :
    evalArms F env (.ok t e x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [ob] [x] with
      | some env' => eval F env' (if swap then b2 else b1)
      | none => none := by
  rcases resPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [evalArms, patMatch, bindVals, noSlot] <;> rfl

theorem evalRes_err {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {ob eb : Nat} {t e : Ty}
    {x : SVal} (h : resPick p1 p2 = some (swap, ob, eb)) :
    evalArms F env (.err t e x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [eb] [x] with
      | some env' => eval F env' (if swap then b1 else b2)
      | none => none := by
  rcases resPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [evalArms, patMatch, bindVals, noSlot] <;> rfl

/-! The same arm picks for the early return of the arm that runs. -/

theorem escvList_nil {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {hd tl : Nat} {t : Ty}
    (h : listPick p1 p2 = some (swap, hd, tl)) :
    escvArms F env (.nil t) (.cons p1 b1 (.cons p2 b2 .nil)) =
      escv F env (if swap then b2 else b1) := by
  rcases listPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | rfl⟩ <;>
    simp [escvArms, patMatch, bindVals]

theorem escvList_cons {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {hd tl : Nat} {t : Ty}
    {x r : SVal} (h : listPick p1 p2 = some (swap, hd, tl)) :
    escvArms F env (.cons t x r) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [hd, tl] [x, r] with
      | some env' => escv F env' (if swap then b1 else b2)
      | none => none := by
  rcases listPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | rfl⟩ <;>
    simp [escvArms, patMatch, bindVals, noSlot] <;> rfl

theorem escvOpt_some {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {sb : Nat} {t : Ty}
    {x : SVal} (h : optPick p1 p2 = some (swap, sb)) :
    escvArms F env (.some t x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [sb] [x] with
      | some env' => escv F env' (if swap then b2 else b1)
      | none => none := by
  rcases optPick_spec h with ⟨rfl, rfl, rfl | rfl⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [escvArms, patMatch, bindVals, noSlot] <;> rfl

theorem escvOpt_none {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {sb : Nat} {t : Ty}
    (h : optPick p1 p2 = some (swap, sb)) :
    escvArms F env (.none t) (.cons p1 b1 (.cons p2 b2 .nil)) =
      escv F env (if swap then b1 else b2) := by
  rcases optPick_spec h with ⟨rfl, rfl, rfl | rfl⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [escvArms, patMatch, bindVals]

theorem escvRes_ok {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {ob eb : Nat} {t e : Ty}
    {x : SVal} (h : resPick p1 p2 = some (swap, ob, eb)) :
    escvArms F env (.ok t e x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [ob] [x] with
      | some env' => escv F env' (if swap then b2 else b1)
      | none => none := by
  rcases resPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [escvArms, patMatch, bindVals, noSlot] <;> rfl

theorem escvRes_err {p1 p2 : Pat} {b1 b2 : Expr} {swap : Bool} {ob eb : Nat} {t e : Ty}
    {x : SVal} (h : resPick p1 p2 = some (swap, ob, eb)) :
    escvArms F env (.err t e x) (.cons p1 b1 (.cons p2 b2 .nil)) =
      match bindVals env [eb] [x] with
      | some env' => escv F env' (if swap then b1 else b2)
      | none => none := by
  rcases resPick_spec h with ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ | ⟨rfl, rfl, rfl | ⟨rfl, rfl⟩⟩ <;>
    simp [escvArms, patMatch, bindVals, noSlot] <;> rfl

/-- The `try_` nodes of a two-arm match are those of its two bodies. -/
theorem bareTriesA_two (p1 p2 : Pat) (b1 b2 : Expr) (R : Ty) :
    R ∈ bareTriesA (.cons p1 b1 (.cons p2 b2 .nil)) ↔ R ∈ bareTries b1 ∨ R ∈ bareTries b2 := by
  simp [bareTriesA]

end ShapeEval

theorem run_test (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (ss ty t : Nat) (fs : List WVal) (ys : List WInstr) (wl st : List WVal)
    (h : wl[ss]? = some (.structv t fs)) :
    wRunF host ar callee (.localGet ss :: .refTest ty :: ys) wl st =
      wRunF host ar callee ys wl (b32 (t = ty) :: st) := by
  simp [wRunF, h]

theorem run_localSet (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (j : Nat) (w : WVal) (ys : List WInstr) (wl st : List WVal) :
    wRunF host ar callee (.localSet j :: ys) wl (w :: st) =
      wRunF host ar callee ys (wl.set j w) st := by
  simp [wRunF]

/-- `ref.is_null` on a stashed List subject: `[]` is `null`, a cons cell a
    struct. -/
theorem run_nullTest_null (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (ss : Nat) (ys : List WInstr) (wl st : List WVal) (h : wl[ss]? = some .null) :
    wRunF host ar callee (.localGet ss :: .refIsNull :: ys) wl st =
      wRunF host ar callee ys wl (b32 true :: st) := by
  simp [wRunF, h]

theorem run_nullTest_struct (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
    (ss ty : Nat) (fs : List WVal) (ys : List WInstr) (wl st : List WVal)
    (h : wl[ss]? = some (.structv ty fs)) :
    wRunF host ar callee (.localGet ss :: .refIsNull :: ys) wl st =
      wRunF host ar callee ys wl (b32 false :: st) := by
  simp [wRunF, h]

theorem lowerOptArms_head {M : MCtx} {X : LCtx} {Γ : Nat → Option Ty} {tail : Bool}
    {bt : Option Ty} {t : Ty} {arms : Arms} {T : Ty}
    (h : tyOptArms M X.n Γ tail t arms = some T) :
    ∃ ys, eraseL (lowerOptArms M X Γ tail bt t arms) = .localGet X.subj :: ys := by
  match arms, h with
  | .nil, h => simp [tyOptArms] at h
  | .cons _ _ .nil, h => simp [tyOptArms] at h
  | .cons _ _ (.cons _ _ (.cons _ _ _)), h => simp [tyOptArms] at h
  | .cons p1 b1 (.cons p2 b2 .nil), h =>
      simp only [tyOptArms] at h
      cases hpk : optPick p1 p2 with
      | none => simp [hpk] at h
      | some pr =>
          obtain ⟨swap, sb⟩ := pr
          cases swap <;> simp [lowerOptArms, hpk, tagTestB, eraseL, eraseI]

theorem lowerResArms_head {M : MCtx} {X : LCtx} {Γ : Nat → Option Ty} {tail : Bool}
    {bt : Option Ty} {t e : Ty} {arms : Arms} {T : Ty}
    (h : tyResArms M X.n Γ tail t e arms = some T) :
    ∃ ys, eraseL (lowerResArms M X Γ tail bt t e arms) = .localGet X.subj :: ys := by
  match arms, h with
  | .nil, h => simp [tyResArms] at h
  | .cons _ _ .nil, h => simp [tyResArms] at h
  | .cons _ _ (.cons _ _ (.cons _ _ _)), h => simp [tyResArms] at h
  | .cons p1 b1 (.cons p2 b2 .nil), h =>
      simp only [tyResArms] at h
      cases hpk : resPick p1 p2 with
      | none => simp [hpk] at h
      | some pr =>
          obtain ⟨swap, ob, eb⟩ := pr
          cases swap <;> simp [lowerResArms, hpk, tagTestB, eraseL, eraseI]

theorem lowerVarArms_head {M : MCtx} {X : LCtx} {Γ : Nat → Option Ty} {tail : Bool}
    {bt : Option Ty} {tid : Nat} {arms : Arms} {T : Ty}
    (h : tyVarArms M X.n Γ tail tid arms = some T) (hlen : 1 ≤ arms.length) :
    ∃ ys, eraseL (lowerVarArms M X Γ tail bt tid arms) = .localGet X.subj :: ys := by
  match arms, h, hlen with
  | .nil, _, hlen => simp [Arms.length] at hlen
  | .cons p b .nil, h, _ =>
      simp [lowerVarArms, eraseL, eraseI]
  | .cons p b (.cons p' b' r), h, _ =>
      simp only [tyVarArms] at h
      cases p with
      | ctor cc bs =>
          cases cc with
          | user tid' c => simp [lowerVarArms, eraseL, eraseI]
          | _ => simp [Pat.isWild, varArmΓ] at h
      | _ => simp [Pat.isWild, varArmΓ] at h

/-! ## S-3: the exact `ref.test` on constructor structs is the wasm test

`declaredFinal` / `inRecGroup` read the pinned rec-group entries through the
binary format (`subtype ::= 0x4f vec(typeidx) comptype` is `sub final`).
`GcTestSpec` states the two wasm GC facts the argument uses: subtyping is
reflexive, and a type declared final has no subtype in its own rec group
other than itself (validation rejects a `sub` naming a final type, and
distinct positions of one rec group are distinct types under iso-recursive
equivalence). Under `S3Pin`, the interpreter's `t = ty` and the wasm
`t <: ty` agree on every pair of constructor structs of one sum, which are
the only pairs a typed cascade tests. -/

def declaredFinal (entries : List (List Nat)) (idx : Nat) : Prop :=
  ∃ e, entries[idx]? = some e ∧ e.head? = some 0x4f

def inRecGroup (entries : List (List Nat)) (idx : Nat) : Prop :=
  idx < entries.length

structure GcTestSpec (entries : List (List Nat)) (sub : Nat → Nat → Prop) : Prop where
  refl : ∀ t, sub t t
  final_sub : ∀ t ty, inRecGroup entries t → inRecGroup entries ty →
    declaredFinal entries ty → sub t ty → t = ty

theorem s3Pin_facts {M : MCtx} {tid ncs : Nat} {entries : List (List Nat)}
    (h : S3Pin M tid ncs entries = true) {c : Nat} (hc : c < ncs) :
    declaredFinal entries (M.ctorStruct tid c) ∧ inRecGroup entries (M.ctorStruct tid c) := by
  unfold S3Pin at h
  simp only [List.all_eq_true, List.mem_range] at h
  have hc' := h c hc
  split at hc'
  · rename_i e hd he hh
    refine ⟨⟨e, he, ?_⟩, ?_⟩
    · unfold ctorEntryHeader at hh
      cases hu : uleb32 (M.sumRoot tid) with
      | none => simp [hu] at hh
      | some u =>
          simp only [hu, Option.map_some, Option.some.injEq] at hh
          subst hh
          cases e with
          | nil => simp [List.isPrefixOf] at hc'
          | cons x xs =>
              simp only [List.cons_append, List.isPrefixOf, Bool.and_eq_true, beq_iff_eq] at hc'
              simp [hc'.1]
    · rcases Nat.lt_or_ge (M.ctorStruct tid c) entries.length with hl | hl
      · exact hl
      · rw [List.getElem?_eq_none hl] at he; cases he
  · cases hc'

/-- Under the pin, the interpreter's exact `ref.test` on two constructors of
    one sum is the wasm subtype test. -/
theorem ctor_refTest_exact {M : MCtx} {tid ncs : Nat} {entries : List (List Nat)}
    {sub : Nat → Nat → Prop} (hspec : GcTestSpec entries sub)
    (hpin : S3Pin M tid ncs entries = true) {a b : Nat} (ha : a < ncs) (hb : b < ncs) :
    M.ctorStruct tid a = M.ctorStruct tid b ↔ sub (M.ctorStruct tid a) (M.ctorStruct tid b) := by
  obtain ⟨_, hga⟩ := s3Pin_facts hpin ha
  obtain ⟨hfb, hgb⟩ := s3Pin_facts hpin hb
  exact ⟨fun h => h ▸ hspec.refl _, hspec.final_sub _ _ hga hgb hfb⟩


/-! ## Euclidean division: the intrinsic and the fused guarded form -/

/-- The zero test of the divisor on its carrier word (`$magf` null and
    `$small == 0`) is exactly `y = 0` on any represented word: a Small word
    carries its value, and a limb-carrying word is never zero. -/
theorem divZeroTest_run {C : Nat} {S : CarrierSpec C} (host : HostTbl)
    (ar : Nat → Option Nat) (callee : Callee) (j : Nat) (y : Int) (wb : WVal)
    (hb : S.Repr y wb) (ys : List WInstr) (wl st : List WVal) (hj : wl[j]? = some wb) :
    wRunF host ar callee (.localGet j :: .structGet C 1 :: .refIsNull :: .localGet j ::
        .structGet C 0 :: .i64Eqz :: .i32And :: ys) wl st =
      wRunF host ar callee ys wl (b32 (decide (y = 0)) :: st) := by
  rcases S.car y wb hb with ⟨s, sg, rfl⟩ | ⟨s, lty, les, sg, rfl⟩
  · have := S.smallElim y s sg hb
    subst this
    by_cases h0 : s = 0 <;> simp [wRunF, hj, b32, h0]
  · have hne := (S.bigElim y s lty les sg hb).2
    by_cases h0 : s = 0 <;> simp [wRunF, hj, b32, hne, h0]

/-- The fused guarded division after its three operands: the default when
    the divisor is zero, else the helper's Euclidean quotient / remainder. -/
theorem divOr_run {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
    (hCarrier : M.carrier = C) (R : XHost S M host)
    (ar : Nat → Option Nat) (callee : Callee) (X : LCtx) (isMod : Bool)
    (x y k : Int) (wa wb wd : WVal) (ha : CanonRepr S x wa) (hb : CanonRepr S y wb)
    (hd : CanonRepr S k wd) (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (divOrB M X isMod)) wl (wd :: wb :: wa :: st) =
      some out) :
    ∃ w, out = .ok (((wl.set (X.cmp + 3) wd).set (X.cmp + 2) wb).set (X.cmp + 1) wa)
        (w :: st) ∧
      CanonRepr S (if y = 0 then k else if isMod then x % y else x / y) w := by
  obtain ⟨g, hg, hgc⟩ := R.divmod
  subst hCarrier
  simp only [divOrB, eraseL, eraseI] at hrun
  rw [run_localSet, run_localSet, run_localSet] at hrun
  generalize hwl' : ((wl.set (X.cmp + 3) wd).set (X.cmp + 2) wb).set (X.cmp + 1) wa = wl' at hrun
  by_cases h2 : X.cmp + 2 < wl.length
  · have g2 : wl'[X.cmp + 2]? = some wb := by
      subst hwl'; simp [List.getElem?_set, h2]
    have g1 : wl'[X.cmp + 1]? = some wa := by
      subst hwl'; simp [List.getElem?_set]; omega
    rw [divZeroTest_run host ar callee (X.cmp + 2) y wb hb.1 _ wl' st g2] at hrun
    simp only [b32] at hrun
    by_cases hy : y = 0
    · simp only [hy, decide_true, ↓reduceIte] at hrun
      rw_if at hrun
      simp only [Int.one_ne_zero, ↓reduceIte] at hrun
      by_cases h3 : X.cmp + 3 < wl.length
      · have g3 : wl'[X.cmp + 3]? = some wd := by
          subst hwl'; simp [List.getElem?_set, h3]
        simp [wRunF, g3] at hrun
        subst hrun
        exact ⟨wd, rfl, by simpa [hy] using hd⟩
      · have g3 : wl'[X.cmp + 3]? = none := by
          subst hwl'; simp [List.getElem?_set]; omega
        simp [wRunF, g3] at hrun
    · simp only [hy, decide_false, Bool.false_eq_true, ↓reduceIte] at hrun
      rw_if at hrun
      rw [ite_eq_left rfl] at hrun
      cases hr : g [wa, wb, .i32v (if isMod then 1 else 0)] with
      | none => simp [wRunF, g1, g2, hg, popArgs_three, hr] at hrun
      | some r =>
          simp [wRunF, g1, g2, hg, popArgs_three, hr] at hrun
          subst hrun
          have hc := hgc x y wa wb _ r ha hb hy (by cases isMod <;> simp) hr
          refine ⟨r, rfl, ?_⟩
          cases isMod <;> simpa [hy] using hc
  · have g2 : wl'[X.cmp + 2]? = none := by
      subst hwl'; simp [List.getElem?_set]; omega
    simp [wRunF, g2] at hrun

/-- A Euclidean intrinsic after its two operands. -/
theorem intrinsic_run {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
    (R : XHost S M host) (ar : Nat → Option Nat) (callee : Callee) (ie : Intrinsic)
    (x y : Int) (hy : y ≠ 0) (wa wb : WVal) (ha : CanonRepr S x wa) (hb : CanonRepr S y wb)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee [.i32Const ie.flag, .call M.divmod] wl (wb :: wa :: st) =
      some out) :
    ∃ w sv, intrinsicEval ie [.i x, .i y] = some sv ∧ out = .ok wl (w :: st) ∧
      SRepr S M sv w := by
  obtain ⟨g, hg, hgc⟩ := R.divmod
  cases hr : g [wa, wb, .i32v ie.flag] with
  | none => simp [wRunF, hg, popArgs_three, hr] at hrun
  | some r =>
      simp [wRunF, hg, popArgs_three, hr] at hrun
      subst hrun
      have hc := hgc x y wa wb _ r ha hb hy (by cases ie <;> simp [Intrinsic.flag]) hr
      cases ie
      · exact ⟨r, .i (x / y), by simp [intrinsicEval, hy], rfl, by
          simpa [SRepr, Intrinsic.flag] using hc⟩
      · exact ⟨r, .i (x % y), by simp [intrinsicEval, hy], rfl, by
          simpa [SRepr, Intrinsic.flag] using hc⟩

/-- `Bits.and` / `Bits.or` / `Bits.xor` after its two operands. -/
theorem bitwise_run {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
    (R : XHost S M host) (ar : Nat → Option Nat) (callee : Callee) (bb : BitwiseBuiltin)
    (x y : Int) (wa wb : WVal) (ha : CanonRepr S x wa) (hb : CanonRepr S y wb)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee [.i32Const bb.flag, .call M.bitwise] wl (wb :: wa :: st) =
      some out) :
    ∃ w, out = .ok wl (w :: st) ∧ SRepr S M (.i (bb.z x y)) w := by
  obtain ⟨g, hg, hgc⟩ := R.bitwise
  cases hr : g [wa, wb, .i32v bb.flag] with
  | none => simp [wRunF, hg, popArgs_three, hr] at hrun
  | some r =>
      simp [wRunF, hg, popArgs_three, hr] at hrun
      subst hrun
      exact ⟨r, rfl, by simpa [SRepr] using hgc bb x y wa wb r ha hb hr⟩

/-! ## The agreement theorem

ONE statement, by induction on the size of the grammar term (jointly with
the nested argument lists and the arm shapes). The context fixes: the carrier specification and the named
host contracts at their indices, an arbitrary opaque `callee`, and a
`Contract` for every callee the typing admits. -/

/-! ## List literals

A non-empty literal pushes its items, `ref.null`, and calls the cons helper
once per item; the stack then holds the items in reverse, so the calls fold
them into cons cells from the last one in. The helper is known only through
its `Contract` and the model fact that its meaning is `List.prepend`. -/

section ListLit
variable {C : Nat} {S : CarrierSpec C} {M : MCtx}

theorem eraseL_replicate (k : Nat) (i : WInstr) :
    eraseL (List.replicate k (BI.op i)) = List.replicate k i := by
  induction k with
  | zero => simp [eraseL]
  | succ k ih => simp [List.replicate_succ, eraseL, eraseI, ih]

theorem consAll_foldl (t : Ty) (vs : List SVal) :
    consAll t vs = vs.reverse.foldl (fun a v => SVal.cons t v a) (.nil t) := by
  rw [List.foldl_reverse]
  induction vs with
  | nil => simp [consAll]
  | cons v vs ih => simp [consAll, ih]

theorem sreprL_append : ∀ {vs1 : List SVal} {ws1 : List WVal} {vs2 : List SVal}
    {ws2 : List WVal}, SReprL S M vs1 ws1 → SReprL S M vs2 ws2 →
      SReprL S M (vs1 ++ vs2) (ws1 ++ ws2)
  | [], [], _, _, _, h2 => by simpa using h2
  | _ :: _, _ :: _, _, _, h1, h2 => ⟨h1.1, sreprL_append h1.2 h2⟩
  | [], _ :: _, _, _, h1, _ => by simp [SReprL] at h1
  | _ :: _, [], _, _, h1, _ => by simp [SReprL] at h1

theorem sreprL_reverse : ∀ {vs : List SVal} {ws : List WVal},
    SReprL S M vs ws → SReprL S M vs.reverse ws.reverse
  | [], [], _ => by simp [SReprL]
  | _ :: _, _ :: _, h => by
      simp only [List.reverse_cons]
      exact sreprL_append (sreprL_reverse h.2) ⟨h.1, trivial⟩
  | [], _ :: _, h => by simp [SReprL] at h
  | _ :: _, [], h => by simp [SReprL] at h

theorem hasTyL_mem {t : Ty} : ∀ {svs : List SVal} {ts : List Ty},
    HasTyL M svs ts → (∀ x ∈ ts, x = t) → ∀ v ∈ svs, HasTy M v t
  | [], _, _, _, v, hv => by simp at hv
  | _ :: _, [], h, _, _, _ => by simp [HasTyL] at h
  | a :: svs, x :: ts, h, hall, v, hv => by
      rcases List.mem_cons.mp hv with rfl | hv
      · have hx := hall x (by simp)
        subst hx
        exact h.1
      · exact hasTyL_mem h.2 (fun y hy => hall y (by simp [hy])) v hv

/-- `rs.length` calls of the cons helper over `acc :: wrs ++ st`, where `acc`
    represents `tl` and `wrs` the items `rs` (last item first), fold them
    into `tl` and leave one represented list on `st`. -/
theorem consCalls_run {host : HostTbl} {ar : Nat → Option Nat} {callee : Callee}
    {f : Nat} {t : Ty} {model : List SVal → Option SVal}
    (hC : Contract S M host ar callee f (consSig t) model)
    (hm : ∀ h tl sv, HasTy M tl (.list t) → model [h, tl] = some sv → sv = .cons t h tl) :
    ∀ (rs : List SVal) (wrs : List WVal) (tl : SVal) (acc : WVal) (wl st : List WVal)
      (out : Out),
      SReprL S M rs wrs → (∀ v ∈ rs, HasTy M v t) → SRepr S M tl acc →
      HasTy M tl (.list t) →
      wRunF host ar callee (List.replicate rs.length (.call f)) wl (acc :: (wrs ++ st)) =
        some out →
      ∃ w, out = .ok wl (w :: st) ∧
        SRepr S M (rs.foldl (fun a v => SVal.cons t v a) tl) w ∧
        HasTy M (rs.foldl (fun a v => SVal.cons t v a) tl) (.list t)
  | [], [], tl, acc, wl, st, out, _, _, hacc, htl, hrun => by
      simp only [List.length_nil, List.replicate_zero, List.nil_append, wRunF,
        Option.some.injEq] at hrun
      subst hrun
      exact ⟨acc, rfl, hacc, htl⟩
  | [], _ :: _, _, _, _, _, _, hr, _, _, _, _ => by simp [SReprL] at hr
  | _ :: _, [], _, _, _, _, _, hr, _, _, _, _ => by simp [SReprL] at hr
  | r :: rs, w :: wrs, tl, acc, wl, st, out, hr, hall, hacc, htl, hrun => by
      have har2 : ar f = some 2 := by simpa [consSig] using hC.2.1
      have hpop : popArgs 2 (acc :: w :: (wrs ++ st)) = some ([w, acc], wrs ++ st) :=
        popArgs_two w acc _
      simp only [List.length_cons, List.replicate_succ, List.cons_append] at hrun
      cases hc : callee f [w, acc] with
      | none => simp [wRunF, hC.1, har2, hpop, hc] at hrun
      | some r1 =>
          simp only [wRunF, hC.1, har2, hpop, hc] at hrun
          obtain ⟨sv, hmv, hsv, hT⟩ := hC.2.2 [r, tl] [w, acc] r1
            ⟨hall r (by simp), htl, trivial⟩ ⟨hr.1, hacc, trivial⟩ hc
          have hsv' := hm r tl sv htl hmv
          subst hsv'
          exact consCalls_run hC hm rs wrs (.cons t r tl) r1 wl st out hr.2
            (fun v hv => hall v (by simp [hv])) hsv hT hrun

end ListLit

/-! ## List helper calls

A `List.len` / `reverse` / `concat` / `take` / `drop` / `contains` call
pushes its arguments and calls the declared helper, which the caller knows
only through `ListSpec` (what `ListHelpers` proves the helper's template
computes); `List.len` then boxes the helper's `i64`, and a `take` / `drop`
count first goes through `__aint_to_i64_sat`. -/

section ListCalls
variable {C : Nat} {S : CarrierSpec C} {M : MCtx}
open AverCert.ListHelpers (wList satOk)

theorem srepr_consAll (t : Ty) : ∀ (vs : List SVal) (w : WVal),
    SRepr S M (consAll t vs) w ↔ ∃ ws, w = wList (M.listStruct t) ws ∧ SReprL S M vs ws
  | [], w => by
      simp only [consAll, SRepr]
      constructor
      · rintro rfl
        exact ⟨[], rfl, trivial⟩
      · rintro ⟨ws, rfl, h⟩
        cases ws with
        | nil => rfl
        | cons _ _ => simp [SReprL] at h
  | v :: vs, w => by
      simp only [consAll, SRepr]
      constructor
      · rintro ⟨x, y, rfl, hx, hy⟩
        obtain ⟨ws, rfl, hws⟩ := (srepr_consAll t vs y).1 hy
        exact ⟨x :: ws, rfl, hx, hws⟩
      · rintro ⟨ws, rfl, hws⟩
        cases ws with
        | nil => simp [SReprL] at hws
        | cons x ws =>
            exact ⟨x, wList _ ws, rfl, hws.1, (srepr_consAll t vs _).2 ⟨ws, rfl, hws.2⟩⟩

theorem hasTyAll_iff : ∀ {vs : List SVal} {t : Ty}, HasTyAll M vs t ↔ ∀ v ∈ vs, HasTy M v t
  | [], _ => by simp [HasTyAll]
  | v :: vs, t => by simp [HasTyAll, hasTyAll_iff (vs := vs)]

theorem hasTy_consAll {t : Ty} : ∀ {vs : List SVal}, HasTyAll M vs t →
    HasTy M (consAll t vs) (.list t)
  | [], _ => by simp [consAll, HasTy]
  | _ :: _, h => ⟨rfl, h.1, hasTy_consAll h.2⟩

theorem hasTy_list_consAll {t : Ty} : ∀ {v : SVal}, HasTy M v (.list t) →
    ∃ vs, v = consAll t vs ∧ HasTyAll M vs t
  | .nil t', h => by
      simp only [HasTy] at h
      subst h
      exact ⟨[], rfl, trivial⟩
  | .cons t' x r, h => by
      obtain ⟨rfl, hx, hr⟩ := h
      obtain ⟨vs, rfl, hvs⟩ := hasTy_list_consAll hr
      exact ⟨x :: vs, rfl, hx, hvs⟩
  | .i _, h | .b _, h | .record _ _, h | .variant _ _ _, h | .none _, h | .some _ _, h
  | .ok _ _ _, h | .err _ _ _, h | .f _, h | .s _, h | .vec _ _, h | .w _, h => by
      simp [HasTy] at h

theorem listOf_consAll (t : Ty) : ∀ vs : List SVal, listOf? (consAll t vs) = some (t, vs)
  | [] => rfl
  | v :: vs => by simp [consAll, listOf?, listOf_consAll t vs]

theorem sreprL_take : ∀ (n : Nat) {vs : List SVal} {ws : List WVal},
    SReprL S M vs ws → SReprL S M (vs.take n) (ws.take n)
  | 0, _, _, _ => by simp [SReprL]
  | _ + 1, [], [], _ => by simp [SReprL]
  | n + 1, _ :: _, _ :: _, h => ⟨h.1, sreprL_take n h.2⟩
  | _ + 1, [], _ :: _, h => by simp [SReprL] at h
  | _ + 1, _ :: _, [], h => by simp [SReprL] at h

theorem sreprL_drop : ∀ (n : Nat) {vs : List SVal} {ws : List WVal},
    SReprL S M vs ws → SReprL S M (vs.drop n) (ws.drop n)
  | 0, _, _, h => by simpa using h
  | _ + 1, [], [], _ => by simp [SReprL]
  | n + 1, _ :: _, _ :: _, h => by simpa using sreprL_drop n h.2
  | _ + 1, [], _ :: _, h => by simp [SReprL] at h
  | _ + 1, _ :: _, [], h => by simp [SReprL] at h

theorem take_sat {ws : List WVal} {n c : Int} (hs : satOk n c)
    (hl : ws.length < 9223372036854775808) : ws.take c.toNat = ws.take n.toNat := by
  rw [← AverCert.ListHelpers.take_min_length ws c.toNat,
    ← AverCert.ListHelpers.take_min_length ws n.toNat, hs _ hl]

theorem drop_sat {ws : List WVal} {n c : Int} (hs : satOk n c)
    (hl : ws.length < 9223372036854775808) : ws.drop c.toNat = ws.drop n.toNat := by
  rw [← AverCert.ListHelpers.drop_min_length ws c.toNat,
    ← AverCert.ListHelpers.drop_min_length ws n.toNat, hs _ hl]

end ListCalls

section ListStep
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
open AverCert.ListHelpers (wList satOk)

/-- A represented, typed List argument: its elements and their words. -/
theorem list_arg {t : Ty} {v : SVal} {w : WVal} (hv : HasTy M v (.list t))
    (hw : SRepr S M v w) :
    ∃ vs wsl, v = consAll t vs ∧ HasTyAll M vs t ∧ w = wList (M.listStruct t) wsl ∧
      SReprL S M vs wsl := by
  obtain ⟨vs, rfl, hvs⟩ := hasTy_list_consAll hv
  obtain ⟨wsl, rfl, hr⟩ := (srepr_consAll t vs w).1 hw
  exact ⟨vs, wsl, rfl, hvs, rfl, hr⟩

theorem hasTyL_one {svs : List SVal} {t : Ty} (h : HasTyL M svs [t]) :
    ∃ v, svs = [v] ∧ HasTy M v t := by
  obtain ⟨v, svs1, rfl, hv, h1⟩ := hasTyL_cons_inv h
  exact ⟨v, by rw [hasTyL_nil_inv h1], hv⟩

theorem hasTyL_two {svs : List SVal} {t t' : Ty} (h : HasTyL M svs [t, t']) :
    ∃ v v', svs = [v, v'] ∧ HasTy M v t ∧ HasTy M v' t' := by
  obtain ⟨v, svs1, rfl, hv, h1⟩ := hasTyL_cons_inv h
  obtain ⟨v', svs2, rfl, hv', h2⟩ := hasTyL_cons_inv h1
  exact ⟨v, v', by rw [hasTyL_nil_inv h2], hv, hv'⟩

theorem sreprL_one {v : SVal} {ws : List WVal} (h : SReprL S M [v] ws) :
    ∃ w, ws = [w] ∧ SRepr S M v w := by
  obtain ⟨w, ws1, rfl, hw, h1⟩ := sreprL_cons_inv h
  exact ⟨w, by rw [sreprL_nil_inv h1], hw⟩

theorem sreprL_two {v v' : SVal} {ws : List WVal} (h : SReprL S M [v, v'] ws) :
    ∃ w w', ws = [w, w'] ∧ SRepr S M v w ∧ SRepr S M v' w' := by
  obtain ⟨w, ws1, rfl, hw, h1⟩ := sreprL_cons_inv h
  obtain ⟨w', ws2, rfl, hw', h2⟩ := sreprL_cons_inv h1
  exact ⟨w, w', by rw [sreprL_nil_inv h2], hw, hw'⟩

theorem hasTyAll_sub {vs vs' : List SVal} {t : Ty} (h : HasTyAll M vs t)
    (hs : ∀ v ∈ vs', v ∈ vs) : HasTyAll M vs' t :=
  hasTyAll_iff.2 fun v hv => hasTyAll_iff.1 h v (hs v hv)

/-- A List builtin's tail after its arguments: the helper call (and the box,
    the saturated count) computes the builtin's meaning. -/
theorem listBuiltin_step (R : XHost S M host)
    (box : List WVal → Option WVal) (hBox : host M.box = some (1, box))
    (hBoxC : ∀ n w, -(2 ^ 63 : Int) ≤ n → n < 2 ^ 63 → box [.i64v n] = some w →
      CanonRepr S n w)
    (ar : Nat → Option Nat) (callee : Callee)
    (bi : Builtin) (r : ListRole) (hbi : bi.listRole = some r)
    (ts : List Ty) (T : Ty) (hty : builtinTy M bi ts = some T)
    (svs : List SVal) (ws : List WVal) (hT : HasTyL M svs ts) (hr : SReprL S M svs ws)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (builtinTail M bi (some ts))) wl (ws.reverse ++ st) =
      some out) :
    ∃ sv w, builtinEval bi svs = some sv ∧ HasTy M sv T ∧ SRepr S M sv w ∧
      out = .ok wl (w :: st) := by
  have h63 : (2 : Int) ^ 63 = 9223372036854775808 := by decide
  cases bi <;> simp [Builtin.listRole] at hbi <;> subst hbi
  · -- `List.len`
    obtain ⟨t, f, rfl, rfl, hf⟩ := AverCert.ListHelpers.builtinTy_listLen hty
    obtain ⟨xs, rfl, hxs⟩ := hasTyL_one hT
    obtain ⟨w0, rfl, hw0⟩ := sreprL_one hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨g, hg, hspec⟩ := R.listHelper .len t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [wList (M.listStruct t) wsl] with
    | none => simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
    | some v =>
        obtain ⟨rfl, hb⟩ := hspec wsl v hgr
        cases hbr : box [.i64v wsl.length] with
        | none => simp [wRunF, hg, popArgs_one, popArgs_two, hgr, hBox, hbr] at hrun
        | some w =>
            simp [wRunF, hg, popArgs_one, popArgs_two, hgr, hBox, hbr] at hrun
            subst hrun
            have hc := hBoxC _ _ (by omega) (by rw [h63]; omega) hbr
            have hlen : wsl.length = vs.length := (sreprL_length hrep).symm
            refine ⟨.i vs.length, w, ?_, trivial, ?_, rfl⟩
            · simp [builtinEval, listOf_consAll]
            · simpa [SRepr, hlen] using hc
  · -- `List.reverse`
    obtain ⟨t, f, rfl, rfl, hf⟩ := AverCert.ListHelpers.builtinTy_listReverse hty
    obtain ⟨xs, rfl, hxs⟩ := hasTyL_one hT
    obtain ⟨w0, rfl, hw0⟩ := sreprL_one hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨g, hg, hspec⟩ := R.listHelper .reverse t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [wList (M.listStruct t) wsl] with
    | none => simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
    | some v =>
        have hv := hspec wsl v hgr
        subst hv
        simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
        subst hrun
        refine ⟨consAll t vs.reverse, _, ?_, ?_, ?_, rfl⟩
        · simp [builtinEval, listOf_consAll]
        · exact hasTy_consAll (hasTyAll_sub hvs fun v hv => List.mem_reverse.1 hv)
        · exact (srepr_consAll t _ _).2 ⟨_, rfl, sreprL_reverse hrep⟩
  · -- `List.concat`
    obtain ⟨t, f, rfl, rfl, hf⟩ := AverCert.ListHelpers.builtinTy_listConcat hty
    obtain ⟨xs, ys, rfl, hxs, hys⟩ := hasTyL_two hT
    obtain ⟨w0, w1, rfl, hw0, hw1⟩ := sreprL_two hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨vs', wsl', rfl, hvs', rfl, hrep'⟩ := list_arg hys hw1
    obtain ⟨g, hg, hspec⟩ := R.listHelper .concat t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [wList (M.listStruct t) wsl, wList (M.listStruct t) wsl'] with
    | none => simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
    | some v =>
        have hv := hspec wsl wsl' v hgr
        subst hv
        simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
        subst hrun
        refine ⟨consAll t (vs ++ vs'), _, ?_, ?_, ?_, rfl⟩
        · simp [builtinEval, listOf_consAll]
        · exact hasTy_consAll (hasTyAll_iff.2 fun v hv => by
            rcases List.mem_append.1 hv with h | h
            · exact hasTyAll_iff.1 hvs v h
            · exact hasTyAll_iff.1 hvs' v h)
        · exact (srepr_consAll t _ _).2 ⟨_, rfl, sreprL_append hrep hrep'⟩
  · -- `List.take`
    obtain ⟨t, f, rfl, rfl, hf⟩ := AverCert.ListHelpers.builtinTy_listTake hty
    obtain ⟨xs, xn, rfl, hxs, hxn⟩ := hasTyL_two hT
    obtain ⟨w0, wn, rfl, hw0, hwn⟩ := sreprL_two hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨n, rfl⟩ := hasTy_int hxn
    obtain ⟨gs, hgs, hsat⟩ := R.toI64Sat
    obtain ⟨g, hg, hspec⟩ := R.listHelper .take t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hsr : gs [wn] with
    | none => simp [wRunF, hgs, popArgs_one, popArgs_two, hsr] at hrun
    | some vc =>
        obtain ⟨c, rfl, hc⟩ := hsat n wn _ hwn hsr
        cases hgr : g [wList (M.listStruct t) wsl, .i64v c] with
        | none => simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
        | some v =>
            obtain ⟨rfl, hl⟩ := hspec wsl c v hgr
            simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
            subst hrun
            rw [take_sat hc hl]
            refine ⟨consAll t (vs.take n.toNat), _, ?_, ?_, ?_, rfl⟩
            · simp [builtinEval, listOf_consAll]
            · exact hasTy_consAll (hasTyAll_sub hvs fun v hv => List.mem_of_mem_take hv)
            · exact (srepr_consAll t _ _).2 ⟨_, rfl, sreprL_take _ hrep⟩
  · -- `List.drop`
    obtain ⟨t, f, rfl, rfl, hf⟩ := AverCert.ListHelpers.builtinTy_listDrop hty
    obtain ⟨xs, xn, rfl, hxs, hxn⟩ := hasTyL_two hT
    obtain ⟨w0, wn, rfl, hw0, hwn⟩ := sreprL_two hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨n, rfl⟩ := hasTy_int hxn
    obtain ⟨gs, hgs, hsat⟩ := R.toI64Sat
    obtain ⟨g, hg, hspec⟩ := R.listHelper .drop t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hsr : gs [wn] with
    | none => simp [wRunF, hgs, popArgs_one, popArgs_two, hsr] at hrun
    | some vc =>
        obtain ⟨c, rfl, hc⟩ := hsat n wn _ hwn hsr
        cases hgr : g [wList (M.listStruct t) wsl, .i64v c] with
        | none => simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
        | some v =>
            obtain ⟨rfl, hl⟩ := hspec wsl c v hgr
            simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
            subst hrun
            rw [drop_sat hc hl]
            refine ⟨consAll t (vs.drop n.toNat), _, ?_, ?_, ?_, rfl⟩
            · simp [builtinEval, listOf_consAll]
            · exact hasTy_consAll (hasTyAll_sub hvs fun v hv => List.mem_of_mem_drop hv)
            · exact (srepr_consAll t _ _).2 ⟨_, rfl, sreprL_drop _ hrep⟩
  · -- `List.contains`
    obtain ⟨t, f, rfl, rfl, _, hf⟩ := AverCert.ListHelpers.builtinTy_listContains hty
    obtain ⟨xs, x, rfl, hxs, hx⟩ := hasTyL_two hT
    obtain ⟨w0, wx, rfl, hw0, hwx⟩ := sreprL_two hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨g, hg, hspec⟩ := R.listHelper .contains t f hf
    simp only [ListSpec] at hspec
    simp only [ListRole.arity] at hg
    simp only [builtinTail, helperCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [wList (M.listStruct t) wsl, wx] with
    | none => simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
    | some v =>
        have hv := hspec vs wsl x wx v hvs hx hrep hwx hgr
        subst hv
        simp [wRunF, hg, popArgs_one, popArgs_two, hgr] at hrun
        subst hrun
        refine ⟨.b (vs.any fun y => svEq y x), _, ?_, trivial, rfl, rfl⟩
        simp [builtinEval, listOf_consAll]

end ListStep

section BytesStep
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {host : HostTbl}
open AverCert.ListHelpers (wList satOk)
open AverCert.BytesHelpers (bytesW smallW RelI)

theorem hasTy_bytes {v : SVal} (h : HasTy M v .bytes) : ∃ bs, v = .bytes bs ∧ ∀ b ∈ bs, b < 256 := by
  cases v <;> simp only [HasTy] at h
  exact ⟨_, rfl, h⟩

/-- A represented, typed `Bytes` argument: its octets and their packed array. -/
theorem bytes_arg {v : SVal} {w : WVal} (hv : HasTy M v .bytes) (hw : SRepr S M v w) :
    ∃ bs, v = .bytes bs ∧ (∀ b ∈ bs, b < 256) ∧ bs.length < 2147483648 ∧
      w = bytesW M.bytesArr bs := by
  obtain ⟨bs, rfl, hb⟩ := hasTy_bytes hv
  obtain ⟨hl, rfl⟩ := hw
  exact ⟨bs, rfl, hb, hl, rfl⟩

/-- Typed Ints as Ints, related to their words. -/
theorem ints_rel : ∀ {vs : List SVal} {ws : List WVal}, HasTyAll M vs .int → SReprL S M vs ws →
    ∃ ns, vs = ns.map .i ∧ RelI S.Repr ns ws
  | [], [], _, _ => ⟨[], rfl, trivial⟩
  | v :: vs, w :: ws, ht, hr => by
      obtain ⟨n, rfl⟩ := hasTy_int ht.1
      obtain ⟨ns, rfl, hns⟩ := ints_rel ht.2 hr.2
      exact ⟨n :: ns, rfl, hr.1.1, hns⟩
  | [], _ :: _, _, hr => by simp [SReprL] at hr
  | _ :: _, [], _, hr => by simp [SReprL] at hr

theorem intsOf_map : ∀ ns : List Int, intsOf (ns.map .i) = some ns
  | [] => rfl
  | n :: ns => by simp [intsOf, intsOf_map ns]

theorem byteOf_lt' (n : Int) : byteOf n < 256 := by unfold byteOf; omega

theorem bytesW_eq (B : Nat) (bs : List Nat) :
    bytesW B bs = .arr B (bs.map fun (b : Nat) => .i32v (b : Int)) := rfl

/-- The boxed bytes `unpack` returns represent the bytes as Ints. -/
theorem sreprL_small (hC : M.carrier = C) : ∀ bs : List Nat, (∀ b ∈ bs, b < 256) →
    SReprL S M (bs.map fun (b : Nat) => SVal.i (b : Int)) (smallW M.carrier bs)
  | [], _ => trivial
  | b :: bs, hb => by
      refine ⟨⟨?_, ?_⟩, sreprL_small hC bs fun x hx => hb x (List.mem_cons_of_mem _ hx)⟩
      · rw [hC]; exact S.smallIntro _
      · rw [hC]
        have := hb b List.mem_cons_self
        exact (S.canonSmall _).2 ⟨by omega, by omega⟩

theorem nat_take_sat {bs : List Nat} {n c : Int} (hs : satOk n c)
    (hl : bs.length < 9223372036854775808) : bs.take c.toNat = bs.take n.toNat := by
  have h := hs bs.length hl
  rcases Nat.le_total c.toNat bs.length with h1 | h1 <;>
    rcases Nat.le_total n.toNat bs.length with h2 | h2
  · rw [Nat.min_eq_left h1, Nat.min_eq_left h2] at h; rw [h]
  · rw [Nat.min_eq_left h1, Nat.min_eq_right h2] at h
    rw [h, List.take_of_length_le (Nat.le_refl _), List.take_of_length_le h2]
  · rw [Nat.min_eq_right h1, Nat.min_eq_left h2] at h
    rw [← h, List.take_of_length_le h1, List.take_of_length_le (Nat.le_refl _)]
  · rw [List.take_of_length_le h1, List.take_of_length_le h2]

theorem nat_drop_sat {bs : List Nat} {n c : Int} (hs : satOk n c)
    (hl : bs.length < 9223372036854775808) : bs.drop c.toNat = bs.drop n.toNat := by
  have h := hs bs.length hl
  rcases Nat.le_total c.toNat bs.length with h1 | h1 <;>
    rcases Nat.le_total n.toNat bs.length with h2 | h2
  · rw [Nat.min_eq_left h1, Nat.min_eq_left h2] at h; rw [h]
  · rw [Nat.min_eq_left h1, Nat.min_eq_right h2] at h
    rw [h, List.drop_of_length_le (Nat.le_refl _), List.drop_of_length_le h2]
  · rw [Nat.min_eq_right h1, Nat.min_eq_left h2] at h
    rw [← h, List.drop_of_length_le h1, List.drop_of_length_le (Nat.le_refl _)]
  · rw [List.drop_of_length_le h1, List.drop_of_length_le h2]

/-- A `Bytes` builtin's tail after its arguments: the helper call (the
    saturated count first, for `take` / `drop`), or `bytesLen`'s inline
    `array.len` and box, computes the builtin's meaning. -/
theorem bytesBuiltin_step (R : XHost S M host) (hC : M.carrier = C)
    (box : List WVal → Option WVal) (hBox : host M.box = some (1, box))
    (hBoxC : ∀ n w, -(2 ^ 63 : Int) ≤ n → n < 2 ^ 63 → box [.i64v n] = some w →
      CanonRepr S n w)
    (ar : Nat → Option Nat) (callee : Callee)
    (bi : Builtin) (hbi : bi.isBytes = true)
    (ts : List Ty) (T : Ty) (hty : builtinTy M bi ts = some T)
    (svs : List SVal) (ws : List WVal) (hT : HasTyL M svs ts) (hr : SReprL S M svs ws)
    (wl st : List WVal) (out : Out)
    (hrun : wRunF host ar callee (eraseL (builtinTail M bi (some ts))) wl (ws.reverse ++ st) =
      some out) :
    ∃ sv w, builtinEval bi svs = some sv ∧ HasTy M sv T ∧ SRepr S M sv w ∧
      out = .ok wl (w :: st) := by
  have h63 : (2 : Int) ^ 63 = 9223372036854775808 := by decide
  cases bi <;> simp [Builtin.isBytes] at hbi
  · -- `Bytes(values = xs)`
    obtain ⟨f, rfl, rfl, hf⟩ := AverCert.BytesHelpers.builtinTy_bytesOfList hty
    obtain ⟨xs, rfl, hxs⟩ := hasTyL_one hT
    obtain ⟨w0, rfl, hw0⟩ := sreprL_one hr
    obtain ⟨vs, wsl, rfl, hvs, rfl, hrep⟩ := list_arg hxs hw0
    obtain ⟨ns, rfl, hns⟩ := ints_rel hvs hrep
    obtain ⟨g, hg, hspec⟩ := R.bytesHelper .pack f hf
    simp only [BytesSpec] at hspec
    simp only [BytesRole.arity] at hg
    simp only [builtinTail, bytesCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [wList (M.listStruct .int) wsl] with
    | none => simp [wRunF, hg, popArgs_one, hgr] at hrun
    | some v =>
        obtain ⟨rfl, hl⟩ := hspec ns wsl v hns hgr
        simp [wRunF, hg, popArgs_one, hgr] at hrun
        subst hrun
        refine ⟨.bytes (ns.map byteOf), _, ?_, ?_, ⟨by simpa using hl, rfl⟩, rfl⟩
        · simp [builtinEval, listOf_consAll, intsOf_map]
        · intro b hb
          obtain ⟨n, _, rfl⟩ := List.mem_map.1 hb
          exact byteOf_lt' n
  · -- `bytes.values`
    obtain ⟨f, rfl, rfl, hf⟩ := AverCert.BytesHelpers.builtinTy_bytesValues hty
    obtain ⟨xs, rfl, hxs⟩ := hasTyL_one hT
    obtain ⟨w0, rfl, hw0⟩ := sreprL_one hr
    obtain ⟨bs, rfl, hbs, hl, rfl⟩ := bytes_arg hxs hw0
    obtain ⟨g, hg, hspec⟩ := R.bytesHelper .unpack f hf
    simp only [BytesSpec] at hspec
    simp only [BytesRole.arity] at hg
    simp only [builtinTail, bytesCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [bytesW M.bytesArr bs] with
    | none => simp [wRunF, hg, popArgs_one, hgr] at hrun
    | some v =>
        have hv := hspec bs v hbs hl hgr
        subst hv
        simp [wRunF, hg, popArgs_one, hgr] at hrun
        subst hrun
        refine ⟨consAll .int (bs.map fun (b : Nat) => .i (b : Int)), _, ?_, ?_, ?_, rfl⟩
        · simp [builtinEval]
        · exact hasTy_consAll (hasTyAll_iff.2 fun v hv => by
            obtain ⟨b, _, rfl⟩ := List.mem_map.1 hv
            trivial)
        · exact (srepr_consAll .int _ _).2 ⟨_, rfl, sreprL_small hC bs hbs⟩
  · -- `List.len(bytes.values)`
    obtain ⟨rfl, rfl⟩ := AverCert.BytesHelpers.builtinTy_bytesLen hty
    obtain ⟨xs, rfl, hxs⟩ := hasTyL_one hT
    obtain ⟨w0, rfl, hw0⟩ := sreprL_one hr
    obtain ⟨bs, rfl, hbs, hl, rfl⟩ := bytes_arg hxs hw0
    have hw : i32Word (bs.length : Int) = true := AverCert.BytesHelpers.i32Word_of (by omega) (by omega)
    have hu : toU32 (bs.length : Int) = bs.length := AverCert.BytesHelpers.toU32_of_nonneg (by omega)
    simp only [builtinTail, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append, bytesW] at hrun
    cases hbr : box [.i64v (bs.length : Int)] with
    | none => simp [wRunF, hw, hu, hBox, popArgs_one, hbr] at hrun
    | some w =>
        simp [wRunF, hw, hu, hBox, popArgs_one, hbr] at hrun
        subst hrun
        have hc := hBoxC _ _ (by omega) (by rw [h63]; omega) hbr
        exact ⟨.i bs.length, w, by simp [builtinEval], trivial, hc, rfl⟩
  · -- `Bytes(values = List.concat(a.values, b.values))`
    obtain ⟨f, rfl, rfl, hf⟩ := AverCert.BytesHelpers.builtinTy_bytesConcat hty
    obtain ⟨xs, ys, rfl, hxs, hys⟩ := hasTyL_two hT
    obtain ⟨w0, w1, rfl, hw0, hw1⟩ := sreprL_two hr
    obtain ⟨a, rfl, ha, hla, rfl⟩ := bytes_arg hxs hw0
    obtain ⟨b, rfl, hb, hlb, rfl⟩ := bytes_arg hys hw1
    obtain ⟨g, hg, hspec⟩ := R.bytesHelper .concat f hf
    simp only [BytesSpec] at hspec
    simp only [BytesRole.arity] at hg
    simp only [builtinTail, bytesCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hgr : g [bytesW M.bytesArr a, bytesW M.bytesArr b] with
    | none => simp [wRunF, hg, popArgs_two, hgr] at hrun
    | some v =>
        obtain ⟨rfl, hl⟩ := hspec a b v hgr
        simp [wRunF, hg, popArgs_two, hgr] at hrun
        subst hrun
        refine ⟨.bytes (a ++ b), _, by simp [builtinEval], ?_, ⟨by simpa using hl, rfl⟩, rfl⟩
        intro x hx
        rcases List.mem_append.1 hx with h | h
        · exact ha x h
        · exact hb x h
  · -- `Bytes(values = List.take(bytes.values, n))`
    obtain ⟨f, rfl, rfl, hf⟩ := AverCert.BytesHelpers.builtinTy_bytesTake hty
    obtain ⟨xs, xn, rfl, hxs, hxn⟩ := hasTyL_two hT
    obtain ⟨w0, wn, rfl, hw0, hwn⟩ := sreprL_two hr
    obtain ⟨a, rfl, ha, hla, rfl⟩ := bytes_arg hxs hw0
    obtain ⟨n, rfl⟩ := hasTy_int hxn
    obtain ⟨gs, hgs, hsat⟩ := R.toI64Sat
    obtain ⟨g, hg, hspec⟩ := R.bytesHelper .take f hf
    simp only [BytesSpec] at hspec
    simp only [BytesRole.arity] at hg
    simp only [builtinTail, bytesCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hsr : gs [wn] with
    | none => simp [wRunF, hgs, popArgs_one, popArgs_two, hsr] at hrun
    | some vc =>
        obtain ⟨c, rfl, hc⟩ := hsat n wn _ hwn hsr
        cases hgr : g [bytesW M.bytesArr a, .i64v c] with
        | none => simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
        | some v =>
            have hv := hspec a c v hla hgr
            subst hv
            simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
            subst hrun
            rw [nat_take_sat hc (by omega)]
            refine ⟨.bytes (a.take n.toNat), _, by simp [builtinEval], ?_, ⟨?_, rfl⟩, rfl⟩
            · exact fun x hx => ha x (List.mem_of_mem_take hx)
            · simp; omega
  · -- `Bytes(values = List.drop(bytes.values, n))`
    obtain ⟨f, rfl, rfl, hf⟩ := AverCert.BytesHelpers.builtinTy_bytesDrop hty
    obtain ⟨xs, xn, rfl, hxs, hxn⟩ := hasTyL_two hT
    obtain ⟨w0, wn, rfl, hw0, hwn⟩ := sreprL_two hr
    obtain ⟨a, rfl, ha, hla, rfl⟩ := bytes_arg hxs hw0
    obtain ⟨n, rfl⟩ := hasTy_int hxn
    obtain ⟨gs, hgs, hsat⟩ := R.toI64Sat
    obtain ⟨g, hg, hspec⟩ := R.bytesHelper .drop f hf
    simp only [BytesSpec] at hspec
    simp only [BytesRole.arity] at hg
    simp only [builtinTail, bytesCall, hf, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
      List.nil_append, List.cons_append, List.singleton_append] at hrun
    cases hsr : gs [wn] with
    | none => simp [wRunF, hgs, popArgs_one, popArgs_two, hsr] at hrun
    | some vc =>
        obtain ⟨c, rfl, hc⟩ := hsat n wn _ hwn hsr
        cases hgr : g [bytesW M.bytesArr a, .i64v c] with
        | none => simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
        | some v =>
            have hv := hspec a c v hla hgr
            subst hv
            simp [wRunF, hgs, hg, popArgs_one, popArgs_two, hsr, hgr] at hrun
            subst hrun
            rw [nat_drop_sat hc (by omega)]
            refine ⟨.bytes (a.drop n.toNat), _, by simp [builtinEval], ?_, ⟨?_, rfl⟩, rfl⟩
            · exact fun x hx => ha x (List.mem_of_mem_drop hx)
            · simp; omega

open AverCert.BytesHelpers in
/-- What the wall's run of each `Bytes` helper template computes, as the
    grammar's simulation theorem consumes it: the `BytesHelpers` theorems. -/
theorem bytesSem_spec {C : Nat} (S : CarrierSpec C) (M : MCtx) (hC : M.carrier = C)
    (r : BytesRole) : BytesSpec S M r (bytesSem M r) := by
  subst hC
  cases r
  · intro ns ws v hr hv
    exact packSem_spec S _ _ _ ns ws hr v hv
  · intro bs v hbs hl hv
    rw [bytesSem, unpackSem_eq _ _ _ _ bs hbs hl] at hv
    exact (Option.some.inj hv).symm
  · intro a b v hv
    obtain ⟨rfl, hl⟩ := catSemB_spec _ _ _ v hv
    exact ⟨by simp [bytesW], by simpa using hl⟩
  · intro a c v hl hv
    have := takeSemB_spec _ _ c (by simpa using hl) v hv
    rw [this]; simp [bytesW, List.map_take]
  · intro a c v hl hv
    have := dropSemB_spec _ _ c (by simpa using hl) v hv
    rw [this]; simp [bytesW, List.map_drop]

end BytesStep

/-! ## The `Int` tree on the machine word -/

/-- The exact value of an arithmetic node. -/
def arithZ : BinOp → Int → Int → Int
  | .add, x, y => x + y
  | .sub, x, y => x - y
  | _, x, y => x * y

theorem in64_iff (x : Int) :
    in64 x = true ↔ -9223372036854775808 ≤ x ∧ x < 9223372036854775808 := by
  cases x <;> simp only [in64, Nat.blt_eq, Int.ofNat_eq_natCast, Int.negSucc_eq] <;> omega

theorem xor64_neg (a b : Int) : xor64 a b < 0 ↔ (a < 0 ↔ ¬ b < 0) := by
  cases a <;> cases b <;> simp only [xor64, Int.ofNat_eq_natCast, Int.negSucc_eq] <;> omega

theorem and64_neg (a b : Int) : and64 a b < 0 ↔ (a < 0 ∧ b < 0) := by
  cases a <;> cases b <;> simp only [and64, Int.ofNat_eq_natCast, Int.negSucc_eq] <;> omega

theorem gtU64_one (a : Int) (ha : in64 a = true) :
    gtU64 (wrap64 (a + 1)) 1 = true ↔ (a ≠ -1 ∧ a ≠ 0) := by
  rw [in64_iff] at ha
  unfold wrap64
  generalize hq : (a + 1 + 9223372036854775808) % 18446744073709551616 - 9223372036854775808 = q
  have : q = a + 1 ∨ q = a + 1 - 18446744073709551616 := by omega
  show gtU64 q (Int.ofNat 1) = true ↔ _
  cases q <;> simp only [gtU64, Nat.blt_eq, Int.ofNat_eq_natCast, Int.negSucc_eq] at this ⊢ <;> rcases this with h | h <;> constructor <;> intro <;> (first | trivial | omega)


theorem wrap64_id (v : Int) (h1 : -9223372036854775808 ≤ v) (h2 : v < 9223372036854775808) :
    wrap64 v = v := by
  unfold wrap64; omega

theorem add_noov (x y : Int) (hx : in64 x = true) (hy : in64 y = true)
    (h : 0 ≤ and64 (xor64 (wrap64 (x + y)) x) (xor64 (wrap64 (x + y)) y)) :
    -9223372036854775808 ≤ x + y ∧ x + y < 9223372036854775808 := by
  rw [in64_iff] at hx hy
  have h' := (not_congr (and64_neg _ _)).mp (Int.not_lt.mpr h)
  rw [xor64_neg, xor64_neg] at h'
  unfold wrap64 at h'
  omega

theorem sub_noov (x y : Int) (hx : in64 x = true) (hy : in64 y = true)
    (h : 0 ≤ and64 (xor64 (wrap64 (x - y)) x) (xor64 x y)) :
    -9223372036854775808 ≤ x - y ∧ x - y < 9223372036854775808 := by
  rw [in64_iff] at hx hy
  have h' := (not_congr (and64_neg _ _)).mp (Int.not_lt.mpr h)
  rw [xor64_neg, xor64_neg] at h'
  unfold wrap64 at h'
  omega

theorem mul_noov (x y : Int) (hx : in64 x = true) (hy : in64 y = true)
    (hne : x ≠ -1 ∧ x ≠ 0) (h : (wrap64 (x * y)).tdiv x = y) :
    -9223372036854775808 ≤ x * y ∧ x * y < 9223372036854775808 := by
  rw [in64_iff] at hx hy
  have hd := Int.mul_tdiv_add_tmod (wrap64 (x * y)) x
  rw [h] at hd
  have hr : -(if 0 < x then x else -x) < (wrap64 (x * y)).tmod x ∧
      (wrap64 (x * y)).tmod x < (if 0 < x then x else -x) := by
    by_cases hp : 0 < x
    · simp only [hp, ↓reduceIte]
      exact ⟨Int.lt_tmod_of_pos _ hp, Int.tmod_lt_of_pos _ hp⟩
    · simp only [hp, ↓reduceIte]
      rw [← Int.tmod_neg]
      exact ⟨by have := Int.lt_tmod_of_pos (wrap64 (x * y)) (show 0 < -x by omega); omega,
        Int.tmod_lt_of_pos _ (by omega)⟩
  generalize (wrap64 (x * y)).tmod x = r at hd hr
  have hw : wrap64 (x * y) = (x * y + 9223372036854775808) % 18446744073709551616 -
      9223372036854775808 := rfl
  generalize wrap64 (x * y) = p at hd hw
  split at hr <;> omega

theorem mul_tail (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (t0 t1 t2 : Nat)
    (x y : Int) (hx : in64 x = true) (hy : in64 y = true) (L st : List WVal)
    (rest : List WInstr) (out : Out)
    (hL0 : L[t0]? = some (.i64v x)) (hL1 : L[t1]? = some (.i64v y))
    (h : wRunF host ar callee
      (.i64DivS :: .localGet t1 :: .i64Ne :: .localGet t0 :: .i64Const (-1) :: .i64Eq ::
        .localGet t1 :: .i64Const (-9223372036854775808) :: .i64Eq :: .i32And ::
        .localGet t0 :: .i64Const 1 :: .i64Add :: .i64Const 1 :: .i64GtU :: .select :: .brIf 0 ::
        .localGet t2 :: rest) L
      ((if gtU64 (wrap64 (x + 1)) 1 = false then WVal.i64v 1 else WVal.i64v x) ::
        .i64v (wrap64 (x * y)) :: st) = some out) :
    out = .br 0 L st ∨
      (-9223372036854775808 ≤ x * y ∧ x * y < 9223372036854775808 ∧
        wRunF host ar callee (.localGet t2 :: rest) L st = some out) := by
  have hx' := (in64_iff x).mp hx
  have hy' := (in64_iff y).mp hy
  rcases (show x = -1 ∨ x = 0 ∨ (x ≠ -1 ∧ x ≠ 0) by omega) with rfl | rfl | hne
  · have hg : gtU64 (wrap64 (-1 + 1)) 1 = false := by decide
    have hw : wrap64 (-1 * y) = if y = -9223372036854775808 then y else -y := by
      unfold wrap64; split <;> omega
    simp only [hg, ↓reduceIte] at h
    simp [wRunF, b32, hL0, hL1, hw, Int.tdiv_one] at h
    have hg0 : gtU64 (wrap64 0) 1 = false := by decide
    simp only [hg0, ↓reduceIte] at h
    obtain ⟨-, -, -, h⟩ := h
    by_cases hy0 : y = -9223372036854775808
    · simp [hy0, wRunF] at h; exact Or.inl h.symm
    · simp [hy0, wRunF] at h; exact Or.inr ⟨by omega, by omega, by simpa [wRunF] using h⟩
  · have hg : gtU64 (wrap64 (0 + 1)) 1 = false := by decide
    simp only [hg, ↓reduceIte] at h
    simp [wRunF, b32, hL0, hL1, wrap64, Int.tdiv_one] at h
    have hg0 : gtU64 1 1 = false := by decide
    simp only [hg0, ↓reduceIte] at h
    obtain ⟨-, -, h⟩ := h
    simp [wRunF] at h
    exact Or.inr ⟨by omega, by omega, by simpa [wRunF] using h⟩
  · have hg := (gtU64_one x hx).mpr hne
    simp only [hg, ↓reduceIte] at h
    simp [wRunF, b32, hL0, hL1, hne] at h
    simp only [hg, Bool.true_eq_false, ↓reduceIte] at h
    obtain ⟨-, -, -, h⟩ := h
    by_cases hq : (wrap64 (x * y)).tdiv x = y
    · have hv := mul_noov x y hx hy hne hq
      simp [hq, wRunF] at h; exact Or.inr ⟨hv.1, hv.2, by simpa [wRunF] using h⟩
    · simp [hq, wRunF] at h; exact Or.inl h.symm

/-- A run that changed no local but the words `w`, `w + 1`, `w + 2`. -/
def WordsOnly (w : Nat) (wl wl' : List WVal) : Prop :=
  wl'.length = wl.length ∧ ∀ j, (j < w ∨ w + 3 ≤ j) → wl'[j]? = wl[j]?

theorem WordsOnly.refl (w : Nat) (wl : List WVal) : WordsOnly w wl wl :=
  ⟨rfl, fun _ _ => rfl⟩

theorem WordsOnly.trans {w : Nat} {a b c : List WVal} (h1 : WordsOnly w a b)
    (h2 : WordsOnly w b c) : WordsOnly w a c :=
  ⟨h2.1.trans h1.1, fun j hj => (h2.2 j hj).trans (h1.2 j hj)⟩

/-- What the machine operation of a tree node does: it branches out with
    only the words changed, or leaves the exact value in the `i64` range. -/
def TreeOpOk (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat)
    (wl st : List WVal) (rest : List WInstr) (out : Out) (v : Int) : Prop :=
  ∃ wl', WordsOnly w wl wl' ∧
    (out = .br 0 wl' st ∨
      (-9223372036854775808 ≤ v ∧ v < 9223372036854775808 ∧
        wRunF host ar callee rest wl' (.i64v v :: st) = some out))

theorem treeOp_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat)
    (op : BinOp) (hop : op.isArith = true)
    (x y : Int) (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (treeOpW w op ++ rest) wl (.i64v y :: .i64v x :: st) = some out) :
    TreeOpOk host ar callee w wl st rest out (arithZ op x y) := by
  by_cases h3 : w + 1 < wl.length
  rotate_left
  · exfalso
    cases op <;> simp [BinOp.isArith] at hop <;>
      simp [treeOpW, wRunF, List.getElem?_set, h3, b32] at h <;>
      (repeat' split at h) <;> simp_all
  by_cases hlen : w + 2 < wl.length
  rotate_left
  · have h2 : w < wl.length := by omega
    have agree : ∀ (a b c : WVal) j, (j < w ∨ w + 3 ≤ j) →
        (((wl.set (w + 1) a).set w b).set (w + 2) c)[j]? = wl[j]? := by
      intro a b c j hj
      simp only [List.getElem?_set]
      rw [if_neg (by omega), if_neg (by omega), if_neg (by omega)]
    cases op <;> simp [BinOp.isArith] at hop
    · simp [treeOpW, wRunF, List.getElem?_set, h2, h3, hlen, b32] at h
    · simp [treeOpW, wRunF, List.getElem?_set, h2, h3, hlen, b32] at h
      exact ⟨((wl.set (w + 1) (.i64v y)).set w (.i64v x)).set (w + 2) (.i64v (wrap64 (x - y))),
        ⟨by simp, agree _ _ _⟩, Or.inl h.2.2.2.2.2.symm⟩
    · simp [treeOpW, wRunF, List.getElem?_set, h2, h3, hlen, b32] at h
      obtain ⟨⟨hx, hy⟩, -, -, h⟩ := h
      refine ⟨((wl.set (w + 1) (.i64v y)).set w (.i64v x)).set (w + 2) (.i64v (wrap64 (x * y))),
        ⟨by simp, agree _ _ _⟩, ?_⟩
      rcases mul_tail host ar callee w (w + 1) (w + 2) x y hx hy _ st rest out
          (by simp [List.getElem?_set, h2]) (by simp [List.getElem?_set, h3]) h with h | ⟨-, -, h⟩
      · exact Or.inl h
      · simp [wRunF, List.getElem?_set, hlen] at h
  have h2 : w < wl.length := by omega
  have agree : ∀ (a b c : WVal) j, (j < w ∨ w + 3 ≤ j) →
      (((wl.set (w + 1) a).set w b).set (w + 2) c)[j]? = wl[j]? := by
    intro a b c j hj
    simp only [List.getElem?_set]
    rw [if_neg (by omega), if_neg (by omega), if_neg (by omega)]
  cases op <;> simp [BinOp.isArith] at hop
  · simp [treeOpW, wRunF, h2, h3, hlen, b32] at h
    obtain ⟨⟨hx, hy⟩, -, -, -, h⟩ := h
    refine ⟨((wl.set (w + 1) (.i64v y)).set w (.i64v x)).set (w + 2) (.i64v (wrap64 (x + y))),
      ⟨by simp, agree _ _ _⟩, ?_⟩
    split at h
    · right
      have hv := add_noov x y hx hy (by assumption)
      refine ⟨hv.1, hv.2, ?_⟩
      rw [wrap64_id _ hv.1 hv.2] at h ⊢
      exact h
    · left; injection h with h; exact h.symm
  · simp [treeOpW, wRunF, h2, h3, hlen, b32] at h
    obtain ⟨⟨hx, hy⟩, -, -, -, h⟩ := h
    refine ⟨((wl.set (w + 1) (.i64v y)).set w (.i64v x)).set (w + 2) (.i64v (wrap64 (x - y))),
      ⟨by simp, agree _ _ _⟩, ?_⟩
    split at h
    · right
      have hv := sub_noov x y hx hy (by assumption)
      refine ⟨hv.1, hv.2, ?_⟩
      rw [wrap64_id _ hv.1 hv.2] at h ⊢
      exact h
    · left; injection h with h; exact h.symm
  · simp [treeOpW, wRunF, h2, h3, hlen, b32] at h
    obtain ⟨⟨hx, hy⟩, -, -, h⟩ := h
    refine ⟨((wl.set (w + 1) (.i64v y)).set w (.i64v x)).set (w + 2) (.i64v (wrap64 (x * y))),
      ⟨by simp, agree _ _ _⟩, ?_⟩
    rcases mul_tail host ar callee w (w + 1) (w + 2) x y hx hy _ st rest out
        (by simp [List.getElem?_set, h2]) (by simp [List.getElem?_set, h3]) h with h | ⟨r1, r2, h⟩
    · exact Or.inl h
    · refine Or.inr ⟨r1, r2, ?_⟩
      simp [wRunF, List.getElem?_set, hlen, wrap64_id _ r1 r2] at h
      simpa [arithZ, wrap64_id _ r1 r2] using h

theorem intBin_arith {op : BinOp} (h : op.isArith = true) (x y : Int) :
    intBin op x y = .i (arithZ op x y) := by
  cases op <;> simp_all [intBin, arithZ, BinOp.isArith]

/-- A tree whose operations are all `+`, `-`, `*`, `Int.min` and `Int.max`,
    and whose literals lie in the i64 band. -/
def WTree.arith : WTree → Bool
  | .leaf _ => true
  | .op o a b => o.isArith && a.arith && b.arith
  | .lit k => inI64Band k
  | .pick _ a b => a.arith && b.arith
  | .mulLit k _ a => inI64Band k && a.arith
  | .divLit k a => divLitOk k && a.arith
  | .modLit k a => modLitOk k && a.arith

theorem WTree.arith_of_ok {M : MCtx} {n : Nat} {Γ : Nat → Option Ty} :
    ∀ {t : WTree}, t.ok M n Γ = true → t.arith = true
  | .leaf _, _ => rfl
  | .op _ a b, h => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.arith, h.1.1.1, WTree.arith_of_ok h.1.2, WTree.arith_of_ok h.2,
        Bool.and_self]
  | .lit _, h => by simpa [WTree.ok, WTree.arith] using h
  | .pick _ a b, h => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.arith, WTree.arith_of_ok h.1, WTree.arith_of_ok h.2, Bool.and_self]
  | .mulLit _ _ a, h => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.arith, h.1, WTree.arith_of_ok h.2, Bool.and_self]
  | .divLit _ a, h => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.arith, h.1, WTree.arith_of_ok h.2, Bool.and_self]
  | .modLit _ a, h => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.arith, h.1, WTree.arith_of_ok h.2, Bool.and_self]

/-- `Int.min` / `Int.max` of two words: the words changed, the picked one
    pushed. -/
theorem pickOp_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat)
    (p : PickBuiltin) (x y : Int) (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (pickOpW w p ++ rest) wl (.i64v y :: .i64v x :: st) = some out) :
    ∃ wl', WordsOnly w wl wl' ∧ wRunF host ar callee rest wl' (.i64v (p.z x y) :: st) = some out := by
  have agree : ∀ j, (j < w ∨ w + 3 ≤ j) →
      ((wl.set (w + 1) (.i64v y)).set w (.i64v x))[j]? = wl[j]? := by
    intro j hj
    simp only [List.getElem?_set]
    rw [if_neg (by omega), if_neg (by omega)]
  refine ⟨(wl.set (w + 1) (.i64v y)).set w (.i64v x), ⟨by simp, agree⟩, ?_⟩
  by_cases h1 : w + 1 < wl.length
  · have h0 : w < wl.length := by omega
    cases p <;> simp [pickOpW, wRunF, List.getElem?_set, h0, h1, b32] at h <;>
      simp only [PickBuiltin.z, Int.min_def, Int.max_def] <;> split at h <;> split <;>
      (first
        | exact h
        | (exfalso; omega)
        | (obtain rfl : x = y := by omega
           exact h))
  · simp [pickOpW, wRunF, List.getElem?_set, h1, b32] at h
    by_cases h0 : w < wl.length <;> simp_all

/-- What a leaf's local holds for the `Int` `x`: a word record's `i64` (in
    the i64 band), or any other leaf's canonical carrier. -/
def WLeaf.holds {C : Nat} (S : CarrierSpec C) : WLeaf → Int → WVal → Prop
  | .word _ _ _, x, wv => wv = .i64v x ∧ -9223372036854775808 ≤ x ∧ x < 9223372036854775808
  | .local _, x, wv => CanonRepr S x wv
  | .field _ _ _ _, x, wv => CanonRepr S x wv

/-- A tree's leaves are held: each leaf's local lies outside the words, and
    holds, when it is a local at all, what the leaf's value is held as
    (`WLeaf.holds`). -/

def LeavesHeld {C : Nat} (S : CarrierSpec C) (w : Nat) (env : Nat → Option SVal)
    (wl : List WVal) (t : WTree) : Prop :=
  ∀ l ∈ t.leaves, (l.loc < w ∨ w + 3 ≤ l.loc) ∧
    ∃ x, l.val env = some (.i x) ∧ ∀ wv, wl[l.loc]? = some wv → l.holds S x wv

theorem LeavesHeld.after {C : Nat} {S : CarrierSpec C} {w : Nat} {env : Nat → Option SVal}
    {wl wl' : List WVal} {t : WTree} (h : LeavesHeld S w env wl t) (hw : WordsOnly w wl wl') :
    LeavesHeld S w env wl' t := by
  intro l hl
  obtain ⟨hout, x, hv, hc⟩ := h l hl
  exact ⟨hout, x, hv, fun wv hwv => hc wv (by rw [← hw.2 _ hout]; exact hwv)⟩

/-! ### A product by a literal on the machine word

The emitter tests the operand against the range in which the product fits
(`guardW` over `mulRange`) and multiplies only then; outside it the `i64`
path branches to the exact path. -/

theorem gtU64_iff (x y : Int) (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (hy : -9223372036854775808 ≤ y ∧ y < 9223372036854775808) :
    gtU64 x y = true ↔ (if 0 ≤ x then x else x + 18446744073709551616) >
      (if 0 ≤ y then y else y + 18446744073709551616) := by
  cases x <;> cases y <;> simp only [gtU64, Nat.blt_eq, Int.ofNat_eq_natCast, Int.negSucc_eq] at * <;>
    split <;> split <;> simp only [Bool.false_eq_true, false_iff, true_iff, Int.not_lt, gt_iff_lt] at * <;> omega

theorem gtU64_wrap (a b : Int) :
    gtU64 (wrap64 a) (wrap64 b) = true ↔ a % 18446744073709551616 > b % 18446744073709551616 := by
  rw [gtU64_iff _ _ (by unfold wrap64; omega) (by unfold wrap64; omega)]
  unfold wrap64
  omega

theorem mulRange_sound (k x : Int) (h1 : (mulRange k).1 ≤ x) (h2 : x ≤ (mulRange k).2) :
    -9223372036854775808 ≤ x * k ∧ x * k < 9223372036854775808 := by
  unfold mulRange at h1 h2
  by_cases hk0 : k = 0
  · subst hk0; simp
  simp only [hk0, ↓reduceIte] at h1 h2
  by_cases hkp : 0 < k
  · have hs : k.sign = 1 := Int.sign_eq_one_of_pos hkp
    have hn : ((k.natAbs : Nat) : Int) = k := Int.natAbs_of_nonneg (by omega)
    simp only [show ¬ k < 0 by omega, ↓reduceIte, hs, Int.mul_one, hn] at h1 h2
    have a2 := (Int.le_ediv_iff_mul_le hkp).mp h2
    have a1 := (Int.le_ediv_iff_mul_le hkp).mp (show -x ≤ Int.ediv (- -9223372036854775808) k by omega)
    rw [Int.neg_mul] at a1
    constructor <;> omega
  · have hkn : k < 0 := by omega
    have hs : k.sign = -1 := Int.sign_eq_neg_one_of_neg hkn
    have hn : ((k.natAbs : Nat) : Int) = -k := by omega
    have hm : 0 < -k := by omega
    simp only [hkn, ↓reduceIte, hs, hn] at h1 h2
    simp only [Int.mul_neg, Int.mul_one] at h1 h2
    have a2 := (Int.le_ediv_iff_mul_le hm).mp (show x ≤ Int.ediv 9223372036854775808 (-k) by simpa using h2)
    have a1 := (Int.le_ediv_iff_mul_le hm).mp (show -x ≤ Int.ediv 9223372036854775807 (-k) by
      simp at h1; omega)
    rw [Int.mul_neg] at a2
    rw [Int.neg_mul, Int.mul_neg, Int.neg_neg] at a1
    constructor <;> omega

theorem mulLit_tail (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (hr : (mulRange k).1 ≤ x ∧ x ≤ (mulRange k).2)
    (L st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (.localGet w :: .i64Const k :: .i64Mul :: rest) L st = some out)
    (hL : L[w]? = some (.i64v x)) :
    -9223372036854775808 ≤ x * k ∧ x * k < 9223372036854775808 ∧
      wRunF host ar callee rest L (.i64v (x * k) :: st) = some out := by
  have hb := mulRange_sound k x hr.1 hr.2
  have hx' : in64 x = true := (in64_iff x).mpr hx
  have hk' : in64 k = true := (in64_iff k).mpr hk
  simp [wRunF, hL, hx', hk', wrap64_id _ hb.1 hb.2] at h
  exact ⟨hb.1, hb.2, h⟩

theorem in64_wrap64' (v : Int) : in64 (wrap64 v) = true := by
  rw [in64_iff]; unfold wrap64; omega

theorem guardMul_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (guardW (mulRange k).1 (mulRange k).2 w ++
      (.localGet w :: .i64Const k :: .i64Mul :: rest)) wl (.i64v x :: st) = some out) :
    ∃ L, WordsOnly w wl L ∧ (out = .br 0 L st ∨
      (-9223372036854775808 ≤ x * k ∧ x * k < 9223372036854775808 ∧
        wRunF host ar callee rest L (.i64v (x * k) :: st) = some out)) := by
  refine ⟨wl.set w (.i64v x), ⟨by simp, fun j hj => by
    rw [List.getElem?_set_ne (by omega)]⟩, ?_⟩
  have hx' : in64 x = true := (in64_iff x).mpr hx
  generalize hlo0 : (mulRange k).1 = lo0 at h
  generalize hhi0 : (mulRange k).2 = hi0 at h
  unfold guardW at h
  simp only at h
  split at h
  · simp [wRunF] at h; exact Or.inl h.symm
  by_cases hw : w < wl.length
  rotate_left
  · exfalso
    have hn : (wl.set w (WVal.i64v x))[w]? = none := List.getElem?_eq_none (by simp; omega)
    split at h <;> simp [wRunF, hn] at h
  have hset : (wl.set w (.i64v x))[w]? = some (.i64v x) := by simp [hw]
  split at h
  · have hlo : in64 (max lo0 (-9223372036854775808)) = true := by
      rw [in64_iff]; omega
    simp only [List.cons_append, wRunF, hset, hx', hlo, in64_wrap64', Bool.and_self, ↓reduceIte,
      b32] at h
    split at h
    · simp at h; exact Or.inl h.symm
    · rename_i hg
      have hg' := (not_congr (gtU64_wrap _ _)).mp (by simpa using hg)
      have hin : lo0 ≤ x ∧ x ≤ hi0 := by omega
      right
      exact mulLit_tail host ar callee w k x hk hx (by rw [hlo0, hhi0]; exact hin) _ st rest out
        (by simpa [wRunF, hset] using h) hset
  · simp only [List.cons_append, List.nil_append, wRunF] at h
    right
    exact mulLit_tail host ar callee w k x hk hx (by rw [hlo0, hhi0]; omega) _ st rest out
      (by simpa [wRunF, hset] using h) hset

/-! ### Quotient and remainder by a literal on the machine word

The truncated `i64.div_s` / `i64.rem_s` give the Euclidean quotient and
remainder once corrected by the sign of the truncated remainder. -/

theorem tmod_bounds (x k : Int) (hk : 0 < k) : -k < x.tmod k ∧ x.tmod k < k :=
  ⟨Int.lt_tmod_of_pos x hk, Int.tmod_lt_of_pos x hk⟩

/-- Euclidean quotient and remainder from the truncated ones, for a positive divisor. -/
theorem ediv_emod_of_t_pos (x k : Int) (hk : 0 < k) :
    x / k = x.tdiv k + (if x.tmod k < 0 then -1 else 0) ∧
      x % k = x.tmod k + (if x.tmod k < 0 then k else 0) := by
  have hd := Int.tmod_def x k
  have hb := tmod_bounds x k hk
  have := (Int.ediv_emod_unique (a := x) (b := k)
    (q := x.tdiv k + (if x.tmod k < 0 then -1 else 0))
    (r := x.tmod k + (if x.tmod k < 0 then k else 0)) hk).mpr
  apply this
  split
  · refine ⟨?_, by omega, by omega⟩
    rw [Int.mul_add]; simp; omega
  · refine ⟨?_, by omega, by omega⟩
    simp; omega

theorem ediv_emod_of_t (x k : Int) (hk : k ≠ 0) :
    x / k = x.tdiv k + (if x.tmod k < 0 then (if 0 < k then -1 else 1) else 0) ∧
      x % k = x.tmod k + (if x.tmod k < 0 then (if 0 < k then k else -k) else 0) := by
  rcases Int.lt_or_gt_of_ne hk with hn | hp
  · have h := ediv_emod_of_t_pos x (-k) (by omega)
    rw [Int.ediv_neg, Int.emod_neg, Int.tdiv_neg, Int.tmod_neg] at h
    simp only [show ¬ (0 < k) by omega, ↓reduceIte]
    constructor
    · have := h.1; split at this <;> simp_all <;> omega
    · exact h.2
  · have h := ediv_emod_of_t_pos x k hp
    simp only [hp, ↓reduceIte]
    exact h
theorem shr63 (r : Int) (h1 : -9223372036854775808 ≤ r) (h2 : r < 9223372036854775808) :
    r >>> ((63 : Int) % 64).toNat = if r < 0 then -1 else 0 := by
  rw [show ((63 : Int) % 64).toNat = 63 by decide, Int.shiftRight_eq_div_pow]
  split
  · exact ((Int.ediv_emod_unique (a := r) (b := 2 ^ 63) (q := -1) (r := r + 2 ^ 63)
      (by decide)).mpr ⟨by omega, by omega, by omega⟩).1
  · exact ((Int.ediv_emod_unique (a := r) (b := 2 ^ 63) (q := 0) (r := r)
      (by decide)).mpr ⟨by omega, by omega, by omega⟩).1

theorem and64_sign (r m : Int) (hm : 0 ≤ m) :
    and64 (if r < 0 then -1 else 0) m = if r < 0 then m else 0 := by
  obtain ⟨n, rfl⟩ := Int.eq_ofNat_of_zero_le hm
  split
  · show and64 (Int.negSucc 0) (Int.ofNat n) = _
    simp [and64]
  · show and64 (Int.ofNat 0) (Int.ofNat n) = _
    simp [and64]
theorem tmod_abs_bounds (x k : Int) (hk : k ≠ 0) :
    -(k.natAbs : Int) < x.tmod k ∧ x.tmod k < k.natAbs := by
  rcases Int.lt_or_gt_of_ne hk with hn | hp
  · have h := tmod_bounds x (-k) (by omega)
    rw [Int.tmod_neg] at h
    omega
  · have h := tmod_bounds x k hp
    omega

theorem modGen_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808) (hk0 : k ≠ 0)
    (habs : (k.natAbs : Int) < 9223372036854775808)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (modGenW w k ++ rest) wl (.i64v x :: st) = some out) :
    ∃ L, WordsOnly w wl L ∧ -9223372036854775808 ≤ x % k ∧ x % k < 9223372036854775808 ∧
      wRunF host ar callee rest L (.i64v (x % k) :: st) = some out := by
  have hb := tmod_abs_bounds x k hk0
  generalize hr : x.tmod k = r at hb
  have hx' : in64 x = true := (in64_iff x).mpr hx
  have hk' : in64 k = true := (in64_iff k).mpr hk
  have hr' : in64 r = true := (in64_iff r).mpr (by omega)
  have ha' : in64 (k.natAbs : Int) = true := (in64_iff _).mpr (by omega)
  have h63 : in64 63 = true := by decide
  have hs := shr63 r (by omega) (by omega)
  have hand := and64_sign r (k.natAbs : Int) (by omega)
  have hsg : in64 (if r < 0 then -1 else 0) = true := by split <;> decide
  have hadj : in64 (if r < 0 then (k.natAbs : Int) else 0) = true := by
    split
    · exact ha'
    · decide
  have hed := (ediv_emod_of_t x k hk0).2
  rw [hr] at hed
  have hsum : x % k = r + (if r < 0 then (k.natAbs : Int) else 0) := by
    rw [hed]
    by_cases hneg : r < 0
    · by_cases hkp : 0 < k
      · simp [hneg, hkp]; omega
      · simp [hneg, hkp]; omega
    · simp [hneg]
  have hband : -9223372036854775808 ≤ x % k ∧ x % k < 9223372036854775808 := by
    rw [hsum]; split <;> omega
  refine ⟨wl.set w (.i64v r), ⟨by simp, fun j hj => by
    rw [List.getElem?_set_ne (by omega)]⟩, hband.1, hband.2, ?_⟩
  by_cases hw : w < wl.length
  rotate_left
  · have hn : (wl.set w (WVal.i64v r))[w]? = none := List.getElem?_eq_none (by simp; omega)
    simp [modGenW, wRunF, hx', hk', hk0, hr, hn] at h
  have hset : (wl.set w (.i64v r))[w]? = some (.i64v r) := by simp [hw]
  have hkne : (k != 0) = true := by simpa using hk0
  simp only [modGenW, hkne, List.cons_append, List.nil_append, wRunF, hx', hk', hk0, hr, hset, hr', h63,
    hs, ha', hand, hsg, hadj, Bool.and_self, bne_iff_ne, ne_eq, not_false_eq_true,
    decide_true, ↓reduceIte] at h
  rw [hsum, ← wrap64_id (r + (if r < 0 then (k.natAbs : Int) else 0)) (by rw [← hsum]; exact hband.1)
    (by rw [← hsum]; exact hband.2)]
  exact h
theorem tdiv_band (x k : Int) (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (hk2 : 2 ≤ k.natAbs) : -4611686018427387904 ≤ x.tdiv k ∧ x.tdiv k ≤ 4611686018427387904 := by
  have h1 := Int.natAbs_tdiv x k
  have h2 : x.natAbs.div k.natAbs ≤ x.natAbs / 2 := Nat.div_le_div_left hk2 (by decide)
  have h3 : x.natAbs ≤ 9223372036854775808 := by omega
  have h4 : (x.tdiv k).natAbs ≤ 4611686018427387904 := by
    rw [h1]; exact Nat.le_trans h2 (by omega)
  omega

theorem divGen_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808) (hk0 : k ≠ 0) (hkm : k ≠ -1)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (divGenW w k ++ rest) wl (.i64v x :: st) = some out) :
    ∃ L, WordsOnly w wl L ∧ -9223372036854775808 ≤ x / k ∧ x / k < 9223372036854775808 ∧
      wRunF host ar callee rest L (.i64v (x / k) :: st) = some out := by
  have hb := tmod_abs_bounds x k hk0
  have hed := (ediv_emod_of_t x k hk0).1
  generalize hr : x.tmod k = r at hb hed
  generalize hq : x.tdiv k = q at hed
  have hx' : in64 x = true := (in64_iff x).mpr hx
  have hk' : in64 k = true := (in64_iff k).mpr hk
  have hqb : -9223372036854775808 ≤ q ∧ q ≤ 9223372036854775807 := by
    by_cases h1 : k = 1
    · subst h1; rw [Int.tdiv_one] at hq; omega
    · have := tdiv_band x k hx (by omega); rw [hq] at this; omega
  have hq' : in64 q = true := (in64_iff q).mpr (by omega)
  have hr' : in64 r = true := (in64_iff r).mpr (by omega)
  have h63 : in64 63 = true := by decide
  have hs := shr63 r (by omega) (by omega)
  have hsg : in64 (if r < 0 then -1 else 0) = true := by split <;> decide
  have hres : x / k = (if 0 < k then q + (if r < 0 then -1 else 0) else q - (if r < 0 then -1 else 0)) := by
    rw [hed]
    by_cases hneg : r < 0
    · by_cases hkp : 0 < k
      · simp [hneg, hkp]; (try omega)
      · simp [hneg, hkp]; (try omega)
    · by_cases hkp : 0 < k <;> simp [hneg, hkp]
  have hband : -9223372036854775808 ≤ x / k ∧ x / k < 9223372036854775808 := by
    by_cases h1 : k = 1
    · subst h1; simp only [Int.ediv_one]; omega
    · have := tdiv_band x k hx (by omega)
      rw [hq] at this
      rw [hres]; split <;> split <;> omega
  refine ⟨wl.set w (.i64v x), ⟨by simp, fun j hj => by
    rw [List.getElem?_set_ne (by omega)]⟩, hband.1, hband.2, ?_⟩
  by_cases hw : w < wl.length
  rotate_left
  · have hn : (wl.set w (WVal.i64v x))[w]? = none := List.getElem?_eq_none (by simp; omega)
    simp [divGenW, wRunF, hx', hk', hn] at h
  have hset : (wl.set w (.i64v x))[w]? = some (.i64v x) := by simp [hw]
  have hkne : (k != 0) = true := by simpa using hk0
  have hnm : ¬ (x == -9223372036854775808 && k == -1) = true := by simp [hkm]
  simp only [divGenW, hkne, List.cons_append, List.nil_append, wRunF, hx', hk', hq, hr, hset, hr',
    h63, hs, hsg, hq', Bool.and_self, Bool.true_and, hnm, Bool.not_eq_true', ↓reduceIte] at h
  rw [hres]
  by_cases hkp : 0 < k
  · simp only [hkp, ↓reduceIte, wRunF, hq', hsg, Bool.and_self] at h ⊢
    rwa [wrap64_id _ (by rw [hres] at hband; simpa [hkp] using hband.1)
      (by rw [hres] at hband; simpa [hkp] using hband.2)] at h
  · simp only [hkp, ↓reduceIte, wRunF, hq', hsg, Bool.and_self] at h ⊢
    rwa [wrap64_id _ (by rw [hres] at hband; simpa [hkp] using hband.1)
      (by rw [hres] at hband; simpa [hkp] using hband.2)] at h

/-! ### Quotient and remainder by a power of two

By a positive `2^s` the Euclidean quotient is the arithmetic shift by `s`;
by `±2^n` the Euclidean remainder is the low `n` bits. -/

theorem xor_mask (n r : Nat) (h : r < 2 ^ n) : (2 ^ n - 1) ^^^ r = 2 ^ n - (r + 1) := by
  apply Nat.eq_of_testBit_eq; intro i
  rw [Nat.testBit_xor, Nat.testBit_two_pow_sub_one, Nat.testBit_two_pow_sub_succ h]
  by_cases hi : i < n
  · simp [hi]
  · have : r.testBit i = false :=
      Nat.testBit_lt_two_pow (Nat.lt_of_lt_of_le h (Nat.pow_le_pow_right (by decide) (by omega)))
    simp [hi, this]

theorem and64_mask (x : Int) (n : Nat) :
    and64 x ((2 ^ n - 1 : Nat) : Int) = x % ((2 ^ n : Nat) : Int) := by
  have hp : 0 < 2 ^ n := Nat.two_pow_pos n
  cases x with
  | ofNat a =>
      show Int.ofNat (a &&& (2 ^ n - 1)) = _
      rw [Nat.and_two_pow_sub_one_eq_mod]; rfl
  | negSucc a =>
      show Int.ofNat ((2 ^ n - 1) ^^^ (a &&& (2 ^ n - 1))) = _
      rw [Nat.and_two_pow_sub_one_eq_mod, xor_mask n _ (Nat.mod_lt _ hp)]
      have hm := Nat.mod_lt a hp
      show _ = Int.subNatNat (2 ^ n) (a % 2 ^ n).succ
      rw [Int.subNatNat_of_le (by omega)]
      rfl

theorem pow2_natAbs {k : Int} (hp : isPow2 k.natAbs = true) :
    (k.natAbs : Int) = ((2 ^ k.natAbs.log2 : Nat) : Int) := by
  simp only [isPow2, Bool.and_eq_true, bne_iff_ne, ne_eq, beq_iff_eq] at hp
  rw [hp.2]

theorem log2_lt63 {k : Int} (hp : isPow2 k.natAbs = true)
    (hk : (k.natAbs : Int) < 9223372036854775808) : k.natAbs.log2 < 63 := by
  have h := pow2_natAbs hp
  have h2 : 2 ^ k.natAbs.log2 < 2 ^ 63 := by
    have : ((2 ^ k.natAbs.log2 : Nat) : Int) < ((2 ^ 63 : Nat) : Int) := by
      rw [← h]; simpa using hk
    exact_mod_cast this
  exact (Nat.pow_lt_pow_iff_right (by decide)).mp h2

theorem divPow2_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (k x : Int)
    (hk : 0 < k) (hp : isPow2 k.natAbs = true) (hkb : k < 9223372036854775808)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee ([.i64Const (k.natAbs.log2 : Int), .i64ShrS] ++ rest) wl
      (.i64v x :: st) = some out) :
    -9223372036854775808 ≤ x / k ∧ x / k < 9223372036854775808 ∧
      wRunF host ar callee rest wl (.i64v (x / k) :: st) = some out := by
  have hn := log2_lt63 hp (by omega)
  have hkk : k = ((2 ^ k.natAbs.log2 : Nat) : Int) := by
    rw [← pow2_natAbs hp]; omega
  have hx' : in64 x = true := (in64_iff x).mpr hx
  have hn' : in64 (k.natAbs.log2 : Int) = true := (in64_iff _).mpr (by omega)
  have hmod : ((k.natAbs.log2 : Int) % 64).toNat = k.natAbs.log2 := by omega
  have hsh : x >>> ((k.natAbs.log2 : Int) % 64).toNat = x / k := by
    rw [hmod, Int.shiftRight_eq_div_pow, hkk]; simp
  have hlo : -9223372036854775808 ≤ x / k :=
    Int.le_ediv_of_mul_le hk (by omega)
  have hhi : x / k < 9223372036854775808 := by
    by_cases h0 : 0 ≤ x
    · have := Int.ediv_le_self k h0; omega
    · have := Int.ediv_le_ediv hk (show x ≤ 0 by omega); simp at this; omega
  refine ⟨hlo, hhi, ?_⟩
  simpa [wRunF, hx', hn', hsh] using h

theorem modPow2_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (k x : Int)
    (hk0 : k ≠ 0) (hp : isPow2 k.natAbs = true)
    (hkb : -9223372036854775808 ≤ k ∧ k < 9223372036854775808)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee ([.i64Const ((k.natAbs - 1 : Nat) : Int), .i64And] ++ rest) wl
      (.i64v x :: st) = some out) :
    -9223372036854775808 ≤ x % k ∧ x % k < 9223372036854775808 ∧
      wRunF host ar callee rest wl (.i64v (x % k) :: st) = some out := by
  have hpk := pow2_natAbs hp
  have hnk : 2 ^ k.natAbs.log2 = k.natAbs := by exact_mod_cast hpk.symm
  have hx' : in64 x = true := (in64_iff x).mpr hx
  have hm' : in64 ((k.natAbs - 1 : Nat) : Int) = true := (in64_iff _).mpr (by omega)
  have hand : and64 x ((k.natAbs - 1 : Nat) : Int) = x % k := by
    have := and64_mask x k.natAbs.log2
    rw [hnk] at this
    rw [this]
    rcases Int.lt_or_gt_of_ne hk0 with hn | hpos
    · rw [Int.ofNat_natAbs_of_nonpos (by omega), Int.emod_neg]
    · rw [Int.natAbs_of_nonneg (by omega)]
  have hb1 : 0 ≤ x % k := Int.emod_nonneg x hk0
  have hb2 : x % k < (k.natAbs : Int) := by
    have := Int.emod_lt x hk0; omega
  refine ⟨by omega, by omega, ?_⟩
  simpa [wRunF, hx', hm', hand] using h

theorem divOp_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808) (hk0 : k ≠ 0) (hkm : k ≠ -1)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (divOpW w k ++ rest) wl (.i64v x :: st) = some out) :
    ∃ L, WordsOnly w wl L ∧ -9223372036854775808 ≤ x / k ∧ x / k < 9223372036854775808 ∧
      wRunF host ar callee rest L (.i64v (x / k) :: st) = some out := by
  unfold divOpW at h
  split at h
  · rename_i hp
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hp
    obtain ⟨b1, b2, h⟩ := divPow2_run host ar callee k x hp.1 hp.2 hk.2 hx wl st rest out h
    exact ⟨wl, WordsOnly.refl w wl, b1, b2, h⟩
  · exact divGen_run host ar callee w k x hk hk0 hkm hx wl st rest out h

theorem modOp_run (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (w : Nat) (k x : Int)
    (hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808) (hk0 : k ≠ 0)
    (hx : -9223372036854775808 ≤ x ∧ x < 9223372036854775808)
    (wl st : List WVal) (rest : List WInstr) (out : Out)
    (h : wRunF host ar callee (modOpW w k ++ rest) wl (.i64v x :: st) = some out) :
    ∃ L, WordsOnly w wl L ∧ -9223372036854775808 ≤ x % k ∧ x % k < 9223372036854775808 ∧
      wRunF host ar callee rest L (.i64v (x % k) :: st) = some out := by
  unfold modOpW at h
  split at h
  · rename_i hp
    obtain ⟨b1, b2, h⟩ := modPow2_run host ar callee k x hk0 hp hk hx wl st rest out h
    exact ⟨wl, WordsOnly.refl w wl, b1, b2, h⟩
  · rename_i hp
    have habs : (k.natAbs : Int) < 9223372036854775808 := by
      rcases Nat.lt_or_ge k.natAbs 9223372036854775808 with hl | hl
      · omega
      · exfalso
        have : k.natAbs = 9223372036854775808 := by omega
        rw [this] at hp; exact hp (by decide)
    exact modGen_run host ar callee w k x hk hk0 habs hx wl st rest out h

/-- A carrier leaf's `$small`: a Big carrier branches out, a Small one
    pushes its word, in the i64 band. -/
theorem smallLeaf_run {C : Nat} (S : CarrierSpec C) (host : HostTbl) (ar : Nat → Option Nat)
    (callee : Callee) (j : Nat) (x : Int) (wl st : List WVal) (rest : List WInstr) (out : Out)
    (hc : ∀ wv, wl[j]? = some wv → CanonRepr S x wv)
    (h : wRunF host ar callee (smallReadW C j ++ rest) wl st = some out) :
    (∃ S', out = .br 0 wl S') ∨
      (-9223372036854775808 ≤ x ∧ x < 9223372036854775808 ∧
        wRunF host ar callee rest wl (.i64v x :: st) = some out) := by
  cases hwl : wl[j]? with
  | none => simp [smallReadW, wRunF, hwl] at h
  | some wv =>
      have hx := hc wv hwl
      rcases S.car x wv hx.1 with ⟨s, sg, rfl⟩ | ⟨s, lty, les, sg, rfl⟩
      · have hs := S.smallElim x s sg hx.1
        subst hs
        have hb := S.canonSmallBand s s sg hx.1 hx.2
        have hb' : -9223372036854775808 ≤ s ∧ s < 9223372036854775808 := by
          simpa using hb
        simp [smallReadW, wRunF, hwl, b32] at h
        exact Or.inr ⟨hb'.1, hb'.2, h⟩
      · simp [smallReadW, wRunF, hwl, b32] at h
        exact Or.inl ⟨st, h.symm⟩

/-- The `i64` path of a tree: it branches out (`br 0`) with only the words
    changed, or pushes the tree's exact value, in the `i64` range. One
    induction over the tree covers every depth. -/
theorem fastW_run {C : Nat} (S : CarrierSpec C) (host : HostTbl) (ar : Nat → Option Nat)
    (callee : Callee) (w : Nat) (env : Nat → Option SVal) :
    ∀ (t : WTree) (wl st : List WVal) (rest : List WInstr) (out : Out),
      t.arith = true → LeavesHeld S w env wl t →
      wRunF host ar callee (fastW C w t ++ rest) wl st = some out →
      ∃ L, WordsOnly w wl L ∧
        ((∃ S', out = .br 0 L S') ∨
          ∃ v, t.val env = some (.i v) ∧ -9223372036854775808 ≤ v ∧ v < 9223372036854775808 ∧
            wRunF host ar callee rest L (.i64v v :: st) = some out)
  | .leaf (.word tid base s), wl, st, rest, out, _, hh, h => by
      obtain ⟨_, x, hv, hc⟩ := hh (.word tid base s) (by simp [WTree.leaves])
      simp only [fastW, WLeaf.fastW] at h
      cases hwl : wl[s]? with
      | none => simp [wRunF, hwl] at h
      | some wv =>
          obtain ⟨rfl, b1, b2⟩ := hc wv (by simpa [WLeaf.loc] using hwl)
          simp only [List.cons_append, List.nil_append, wRunF, hwl] at h
          exact ⟨wl, WordsOnly.refl w wl, Or.inr ⟨x, by simpa [WTree.val] using hv, b1, b2, h⟩⟩
  | .leaf (.local i), wl, st, rest, out, _, hh, h => by
      obtain ⟨_, x, hv, hc⟩ := hh (.local i) (by simp [WTree.leaves])
      simp only [fastW, WLeaf.fastW, WLeaf.loc] at h
      rcases smallLeaf_run S host ar callee i x wl st rest out hc h with ⟨S', rfl⟩ | ⟨b1, b2, h⟩
      · exact ⟨wl, WordsOnly.refl w wl, Or.inl ⟨S', rfl⟩⟩
      · exact ⟨wl, WordsOnly.refl w wl, Or.inr ⟨x, by simpa [WTree.val] using hv, b1, b2, h⟩⟩
  | .leaf (.field tid k base i), wl, st, rest, out, _, hh, h => by
      obtain ⟨_, x, hv, hc⟩ := hh (.field tid k base i) (by simp [WTree.leaves])
      simp only [fastW, WLeaf.fastW, WLeaf.loc] at h
      rcases smallLeaf_run S host ar callee i x wl st rest out hc h with ⟨S', rfl⟩ | ⟨b1, b2, h⟩
      · exact ⟨wl, WordsOnly.refl w wl, Or.inl ⟨S', rfl⟩⟩
      · exact ⟨wl, WordsOnly.refl w wl, Or.inr ⟨x, by simpa [WTree.val] using hv, b1, b2, h⟩⟩
  | .op o a b, wl, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨⟨ho, ha⟩, hb⟩ := ht
      have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simp [WTree.leaves, hl])
      have hhb : LeavesHeld S w env wl b := fun l hl => hh l (by simp [WTree.leaves, hl])
      simp only [fastW, List.append_assoc] at h
      obtain ⟨L1, h1, hr1⟩ := fastW_run S host ar callee w env a wl st _ out ha hha h
      rcases hr1 with ⟨S', rfl⟩ | ⟨va, hva, -, -, h⟩
      · exact ⟨L1, h1, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L2, h2, hr2⟩ :=
        fastW_run S host ar callee w env b L1 (.i64v va :: st) _ out hb (hhb.after h1) h
      rcases hr2 with ⟨S', rfl⟩ | ⟨vb, hvb, -, -, h⟩
      · exact ⟨L2, h1.trans h2, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L3, h3, hr3⟩ := treeOp_run host ar callee w o ho va vb L2 st rest out h
      refine ⟨L3, (h1.trans h2).trans h3, ?_⟩
      rcases hr3 with rfl | ⟨r1, r2, hr⟩
      · exact Or.inl ⟨st, rfl⟩
      · exact Or.inr ⟨arithZ o va vb, by simp [WTree.val, hva, hvb, intBin_arith ho], r1, r2, hr⟩
  | .lit k, wl, st, rest, out, ht, _, h => by
      have hb : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
        simpa [WTree.arith, inI64Band, Bool.and_eq_true, decide_eq_true_eq] using ht
      simp [fastW, wRunF] at h
      exact ⟨wl, WordsOnly.refl w wl, Or.inr ⟨k, by simp [WTree.val], by omega, by omega, h⟩⟩
  | .pick p a b, wl, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨ha, hb⟩ := ht
      have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simp [WTree.leaves, hl])
      have hhb : LeavesHeld S w env wl b := fun l hl => hh l (by simp [WTree.leaves, hl])
      simp only [fastW, List.append_assoc] at h
      obtain ⟨L1, h1, hr1⟩ := fastW_run S host ar callee w env a wl st _ out ha hha h
      rcases hr1 with ⟨S', rfl⟩ | ⟨va, hva, ra1, ra2, h⟩
      · exact ⟨L1, h1, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L2, h2, hr2⟩ :=
        fastW_run S host ar callee w env b L1 (.i64v va :: st) _ out hb (hhb.after h1) h
      rcases hr2 with ⟨S', rfl⟩ | ⟨vb, hvb, rb1, rb2, h⟩
      · exact ⟨L2, h1.trans h2, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L3, h3, hr⟩ := pickOp_run host ar callee w p va vb L2 st rest out h
      refine ⟨L3, (h1.trans h2).trans h3, Or.inr ⟨p.z va vb, by simp [WTree.val, hva, hvb], ?_, ?_, hr⟩⟩ <;>
        cases p <;> simp only [PickBuiltin.z] <;> omega

  | .mulLit k lf a, wl, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      have hk : -9223372036854775808 ≤ k ∧ k < 9223372036854775808 := by
        simpa [inI64Band, Bool.and_eq_true, decide_eq_true_eq] using hkb
      have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simpa [WTree.leaves] using hl)
      simp only [fastW, List.append_assoc, List.cons_append, List.nil_append] at h
      obtain ⟨L1, h1, hr1⟩ := fastW_run S host ar callee w env a wl st _ out ha hha h
      rcases hr1 with ⟨S', rfl⟩ | ⟨va, hva, va1, va2, h⟩
      · exact ⟨L1, h1, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L2, h2, hr2⟩ := guardMul_run host ar callee w k va hk ⟨va1, va2⟩ L1 st rest out h
      rcases hr2 with rfl | ⟨b1, b2, h⟩
      · exact ⟨L2, h1.trans h2, Or.inl ⟨st, rfl⟩⟩
      · exact ⟨L2, h1.trans h2, Or.inr ⟨va * k, by simp [WTree.val, hva], b1, b2, h⟩⟩
  | .divLit k a, wl, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      simp only [divLitOk, inI64Band, Bool.and_eq_true, decide_eq_true_eq, bne_iff_ne, ne_eq,
        Bool.not_eq_true'] at hkb
      have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simpa [WTree.leaves] using hl)
      simp only [fastW, List.append_assoc] at h
      obtain ⟨L1, h1, hr1⟩ := fastW_run S host ar callee w env a wl st _ out ha hha h
      rcases hr1 with ⟨S', rfl⟩ | ⟨va, hva, va1, va2, h⟩
      · exact ⟨L1, h1, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L2, h2, b1, b2, h⟩ := divOp_run host ar callee w k va ⟨hkb.1.1.1, hkb.1.1.2⟩
        hkb.1.2 hkb.2 ⟨va1, va2⟩ L1 st rest out h
      exact ⟨L2, h1.trans h2, Or.inr ⟨va / k, by simp [WTree.val, hva], b1, b2, h⟩⟩
  | .modLit k a, wl, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      simp only [modLitOk, inI64Band, Bool.and_eq_true, decide_eq_true_eq, bne_iff_ne, ne_eq,
        Bool.not_eq_true'] at hkb
      have hk0 : k ≠ 0 := hkb.2
      have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simpa [WTree.leaves] using hl)
      simp only [fastW, List.append_assoc] at h
      obtain ⟨L1, h1, hr1⟩ := fastW_run S host ar callee w env a wl st _ out ha hha h
      rcases hr1 with ⟨S', rfl⟩ | ⟨va, hva, va1, va2, h⟩
      · exact ⟨L1, h1, Or.inl ⟨S', rfl⟩⟩
      obtain ⟨L2, h2, b1, b2, h⟩ := modOp_run host ar callee w k va ⟨hkb.1.1, hkb.1.2⟩ hk0
        ⟨va1, va2⟩ L1 st rest out h
      exact ⟨L2, h1.trans h2, Or.inr ⟨va % k, by simp [WTree.val, hva], b1, b2, h⟩⟩

/-- The `i64` path of a tree's block: it leaves for the exact path (`br 0`),
    with only the words changed, or ends at `$done` with the boxed value. -/
theorem fast_run {C : Nat} (S : CarrierSpec C) (box : List WVal → Option WVal)
    (hBoxC : ∀ n w, -(2 ^ 63 : Int) ≤ n → n < 2 ^ 63 → box [.i64v n] = some w → CanonRepr S n w)
    (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (M : MCtx)
    (hC : M.carrier = C) (hBox : host M.box = some (1, box))
    (w : Nat) (env : Nat → Option SVal) (t : WTree) (ht : t.arith = true)
    (wl st : List WVal) (o : Out) (hh : LeavesHeld S w env wl t)
    (h : wRunF host ar callee (fastW M.carrier w t ++ [WInstr.call M.box, WInstr.br 1]) wl st =
      some o) :
    (∃ L S', WordsOnly w wl L ∧ o = .br 0 L S') ∨
      (∃ L v wv, WordsOnly w wl L ∧ t.val env = some (.i v) ∧ CanonRepr S v wv ∧
        o = .br 1 L (wv :: st)) := by
  rw [hC] at h
  obtain ⟨L, hL, hr⟩ := fastW_run S host ar callee w env t wl st _ o ht hh h
  rcases hr with ⟨S', rfl⟩ | ⟨v, hv, r1, r2, hr⟩
  · exact Or.inl ⟨L, S', hL, rfl⟩
  · cases hbx : box [.i64v v] with
    | none => simp [wRunF, hBox, popArgs, hbx] at hr
    | some wv =>
        simp [wRunF, hBox, popArgs, hbx] at hr
        exact Or.inr ⟨L, v, wv, hL, hv, hBoxC _ wv r1 r2 hbx, hr.symm⟩

theorem run_block (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (A : Nat)
    (body rest : List WInstr) (l st : List WVal) :
    wRunF host ar callee (.block A body :: rest) l st =
      match wRunF host ar callee body l st with
      | some (.ok l' s') => wRunF host ar callee rest l' s'
      | some (.br 0 l' s') =>
          if s'.length < A then none else wRunF host ar callee rest l' (s'.take A ++ st)
      | some (.br (d + 1) l' s') => some (.br d l' s')
      | some (.ret v) => some (.ret v)
      | none => none := by
  conv => lhs; unfold wRunF
  rfl

section WordStep
variable {C : Nat} {S : CarrierSpec C} {M : MCtx} {X : LCtx}
  (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee)
/-- The exact path of a tree: the calls on its leaves' carriers push the
    canonical carrier of the tree's value, the locals unchanged. -/
theorem exactW_run (S : CarrierSpec C) (box add sub mul cmp eq : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq)
    (hBox : host M.box = some (1, box))
    (hAdd : host M.add = some (2, add)) (hSub : host M.sub = some (2, sub))
    (hMul : host M.mul = some (2, mul))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (hDiv : DivmodSpec S M host)
    (env : Nat → Option SVal) :
    ∀ (t : WTree) (L st : List WVal) (rest : List WInstr) (out : Out),
      t.arith = true →
      (∀ l ∈ t.leaves, ∃ x, l.val env = some (.i x) ∧
        ∀ wv, L[l.loc]? = some wv → l.holds S x wv) →
      wRunF host ar callee (exactW M t ++ rest) L st = some out →
      ∃ v wv, t.val env = some (.i v) ∧ CanonRepr S v wv ∧
        wRunF host ar callee rest L (wv :: st) = some out
  | .leaf (.word tid base s), L, st, rest, out, _, hh, h => by
      obtain ⟨x, hv, hc⟩ := hh (.word tid base s) (by simp [WTree.leaves])
      cases hl : L[s]? with
      | none => simp [exactW_leaf, WLeaf.exactW, wRunF, hl] at h
      | some wv =>
          obtain ⟨rfl, b1, b2⟩ := hc wv (by simpa [WLeaf.loc] using hl)
          cases hbx : box [.i64v x] with
          | none => simp [exactW_leaf, WLeaf.exactW, wRunF, hl, hBox, popArgs, hbx] at h
          | some wk =>
              simp [exactW_leaf, WLeaf.exactW, wRunF, hl, hBox, popArgs, hbx] at h
              exact ⟨x, wk, by simpa [WTree.val] using hv, Ctr.hBox x wk b1 b2 hbx, h⟩
  | .leaf (.local i), L, st, rest, out, _, hh, h => by
      obtain ⟨x, hv, hc⟩ := hh (.local i) (by simp [WTree.leaves])
      cases hl : L[i]? with
      | none => simp [exactW_leaf, WLeaf.exactW, WLeaf.loc, wRunF, hl] at h
      | some wv =>
          simp [exactW_leaf, WLeaf.exactW, WLeaf.loc, wRunF, hl] at h
          exact ⟨x, wv, by simpa [WTree.val] using hv, hc wv hl, h⟩
  | .leaf (.field tid k base i), L, st, rest, out, _, hh, h => by
      obtain ⟨x, hv, hc⟩ := hh (.field tid k base i) (by simp [WTree.leaves])
      cases hl : L[i]? with
      | none => simp [exactW_leaf, WLeaf.exactW, WLeaf.loc, wRunF, hl] at h
      | some wv =>
          simp [exactW_leaf, WLeaf.exactW, WLeaf.loc, wRunF, hl] at h
          exact ⟨x, wv, by simpa [WTree.val] using hv, hc wv hl, h⟩
  | .lit k, L, st, rest, out, ht, _, h => by
      have hb : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
        simpa [WTree.arith, inI64Band, Bool.and_eq_true, decide_eq_true_eq] using ht
      cases hbx : box [.i64v k] with
      | none => simp [exactW_lit, wRunF, hBox, popArgs, hbx] at h
      | some wv =>
          simp [exactW_lit, wRunF, hBox, popArgs, hbx] at h
          exact ⟨k, wv, by simp [WTree.val], Ctr.hBox k wv hb.1 hb.2 hbx, h⟩
  | .pick p a b, L, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨ha, hb⟩ := ht
      have hha : ∀ l ∈ a.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, L[l.loc]? = some wv → l.holds S x wv :=
        fun l hl => hh l (by simp [WTree.leaves, hl])
      have hhb : ∀ l ∈ b.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, L[l.loc]? = some wv → l.holds S x wv :=
        fun l hl => hh l (by simp [WTree.leaves, hl])
      simp only [exactW_pick, List.append_assoc] at h
      obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env a L st _ out ha hha h
      obtain ⟨vb, wb, hvb, hcb, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env b L (wa :: st) _ out hb hhb h
      obtain ⟨o1, h1, hseq⟩ := run_split h
      have hop : p.op.isArith = false := by cases p <;> rfl
      have hc := intCmpTail_step S box add sub mul cmp eq Ctr host ar callee M hCmp hEq p.op hop
        va vb wa wb hca hcb L st o1 h1
      subst hc
      simp only [seqOut, List.cons_append, List.nil_append] at hseq
      obtain ⟨o2, h2, hseq2⟩ := run_split (xs := [WInstr.ifElse (exactW M a) (exactW M b)])
        (ys := rest) (by simpa using hseq)
      simp only [b32] at h2
      rw [wRunF_ifElse_single _ _ _ _ _ _ _ _ (escFree_exactW M a 0) (escFree_exactW M b 0)] at h2
      have pickz : ∀ (q : PickBuiltin), q.z va vb =
          (if cmpDen q.op va vb then va else vb) := by
        intro q
        cases q <;> simp only [PickBuiltin.z, PickBuiltin.op, cmpDen] <;>
          by_cases hxy : va ≤ vb <;> simp [hxy, Int.min_def, Int.max_def] <;> omega
      cases hcd : cmpDen p.op va vb
      · simp only [hcd, Bool.false_eq_true, ↓reduceIte] at h2
        obtain ⟨vb', wb', hvb', hcb', h2⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub
          hMul hCmp hEq hDiv env b L st [] o2 hb hhb (by simpa using h2)
        rw [hvb] at hvb'
        cases hvb'
        simp [wRunF] at h2
        subst h2
        refine ⟨vb, wb', by simp [WTree.val, hva, hvb, pickz, hcd], hcb', ?_⟩
        simpa [seqOut] using hseq2
      · simp only [hcd, ↓reduceIte] at h2
        obtain ⟨va', wa', hva', hca', h2⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub
          hMul hCmp hEq hDiv env a L st [] o2 ha hha (by simpa using h2)
        rw [hva] at hva'
        cases hva'
        simp [wRunF] at h2
        subst h2
        refine ⟨va, wa', by simp [WTree.val, hva, hvb, pickz, hcd], hca', ?_⟩
        simpa [seqOut] using hseq2
  | .op o a b, L, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨⟨ho, ha⟩, hb⟩ := ht
      simp only [exactW_op, List.append_assoc] at h
      obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env a L st _ out ha (fun l hl => hh l (by simp [WTree.leaves, hl])) h
      obtain ⟨vb, wb, hvb, hcb, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env b L (wa :: st) _ out hb (fun l hl => hh l (by simp [WTree.leaves, hl])) h
      obtain ⟨o1, h1, hseq⟩ := run_split h
      obtain ⟨r, rfl, hr, _⟩ := arith_step S box add sub mul cmp eq Ctr host ar callee M hAdd hSub
        hMul o ho va vb wa wb hca hcb L st o1 h1
      rw [intBin_arith ho] at hr
      exact ⟨arithZ o va vb, r, by simp [WTree.val, hva, hvb, intBin_arith ho], hr,
        by simpa [seqOut] using hseq⟩
  | .mulLit k lf a, L, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      have hk : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
        simpa [inI64Band, Bool.and_eq_true, decide_eq_true_eq] using hkb
      have hha : ∀ l ∈ a.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, L[l.loc]? = some wv → l.holds S x wv :=
        fun l hl => hh l (by simpa [WTree.leaves] using hl)
      rw [exactW_mulLit] at h
      cases lf
      · simp only [Bool.false_eq_true, ↓reduceIte, List.append_assoc, List.cons_append,
          List.nil_append] at h
        obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
          hCmp hEq hDiv env a L st _ out ha hha h
        cases hbx : box [.i64v k] with
        | none => simp [wRunF, hBox, popArgs, hbx] at h
        | some wk =>
            have hck := Ctr.hBox k wk hk.1 hk.2 hbx
            have h' : wRunF host ar callee (.call M.mul :: rest) L (wk :: wa :: st) = some out := by
              simpa [wRunF, hBox, popArgs, hbx] using h
            cases hm : mul [wa, wk] with
            | none => simp [wRunF, hMul, popArgs_two, hm] at h'
            | some r =>
                simp only [wRunF, hMul, popArgs_two, hm] at h'
                exact ⟨va * k, r, by simp [WTree.val, hva], Ctr.hMul va k wa wk r hca.1 hck.1 hm, h'⟩
      · simp only [↓reduceIte, List.append_assoc, List.cons_append, List.nil_append] at h
        cases hbx : box [.i64v k] with
        | none => simp [wRunF, hBox, popArgs, hbx] at h
        | some wk =>
            have hck := Ctr.hBox k wk hk.1 hk.2 hbx
            have h' : wRunF host ar callee (exactW M a ++ WInstr.call M.mul :: rest) L (wk :: st) =
                some out := by
              simpa [wRunF, hBox, popArgs, hbx] using h
            obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub
              hMul hCmp hEq hDiv env a L (wk :: st) _ out ha hha h'
            cases hm : mul [wk, wa] with
            | none => simp [wRunF, hMul, popArgs_two, hm] at h
            | some r =>
                simp only [wRunF, hMul, popArgs_two, hm] at h
                refine ⟨va * k, r, by simp [WTree.val, hva], ?_, h⟩
                rw [Int.mul_comm]
                exact Ctr.hMul k va wk wa r hck.1 hca.1 hm
  | .divLit k a, L, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      simp only [divLitOk, inI64Band, Bool.and_eq_true, decide_eq_true_eq, bne_iff_ne, ne_eq,
        Bool.not_eq_true'] at hkb
      have hk1 : -(2 ^ 63 : Int) ≤ k := hkb.1.1.1
      have hk2 : k < 2 ^ 63 := hkb.1.1.2
      have hk0 : k ≠ 0 := hkb.1.2
      have hha : ∀ l ∈ a.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, L[l.loc]? = some wv → l.holds S x wv :=
        fun l hl => hh l (by simpa [WTree.leaves] using hl)
      rw [exactW_divLit] at h
      simp only [List.append_assoc, List.cons_append, List.nil_append] at h
      obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env a L st _ out ha hha h
      cases hbx : box [.i64v k] with
      | none => simp [wRunF, hBox, popArgs, hbx] at h
      | some wk =>
          have hck := Ctr.hBox k wk hk1 hk2 hbx
          obtain ⟨g, hg, hgc⟩ := hDiv
          have h' : wRunF host ar callee (.call M.divmod :: rest) L (.i32v 0 :: wk :: wa :: st) =
              some out := by simpa [wRunF, hBox, popArgs, hbx] using h
          cases hr : g [wa, wk, .i32v 0] with
          | none => simp [wRunF, hg, popArgs_three, hr] at h'
          | some r =>
              simp only [wRunF, hg, popArgs_three, hr] at h'
              have hc := hgc va k wa wk 0 r hca hck hk0 (by decide) hr
              exact ⟨va / k, r, by simp [WTree.val, hva], by simpa using hc, h'⟩
  | .modLit k a, L, st, rest, out, ht, hh, h => by
      simp only [WTree.arith, Bool.and_eq_true] at ht
      obtain ⟨hkb, ha⟩ := ht
      simp only [modLitOk, inI64Band, Bool.and_eq_true, decide_eq_true_eq, bne_iff_ne, ne_eq,
        Bool.not_eq_true'] at hkb
      have hk1 : -(2 ^ 63 : Int) ≤ k := hkb.1.1
      have hk2 : k < 2 ^ 63 := hkb.1.2
      have hk0 : k ≠ 0 := hkb.2
      have hha : ∀ l ∈ a.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, L[l.loc]? = some wv → l.holds S x wv :=
        fun l hl => hh l (by simpa [WTree.leaves] using hl)
      rw [exactW_modLit] at h
      simp only [List.append_assoc, List.cons_append, List.nil_append] at h
      obtain ⟨va, wa, hva, hca, h⟩ := exactW_run S box add sub mul cmp eq Ctr hBox hAdd hSub hMul
        hCmp hEq hDiv env a L st _ out ha hha h
      cases hbx : box [.i64v k] with
      | none => simp [wRunF, hBox, popArgs, hbx] at h
      | some wk =>
          have hck := Ctr.hBox k wk hk1 hk2 hbx
          obtain ⟨g, hg, hgc⟩ := hDiv
          have h' : wRunF host ar callee (.call M.divmod :: rest) L (.i32v 1 :: wk :: wa :: st) =
              some out := by simpa [wRunF, hBox, popArgs, hbx] using h
          cases hr : g [wa, wk, .i32v 1] with
          | none => simp [wRunF, hg, popArgs_three, hr] at h'
          | some r =>
              simp only [wRunF, hg, popArgs_three, hr] at h'
              have hc := hgc va k wa wk 1 r hca hck hk0 (by decide) hr
              exact ⟨va % k, r, by simp [WTree.val, hva], by simpa using hc, h'⟩


theorem eraseI_wordBlock (M : MCtx) (t : WTree) (w : Nat) :
    eraseI (wordBlock M t w) = .block 1 (.block 0 (fastW M.carrier w t ++
      [WInstr.call M.box, WInstr.br 1]) :: exactW M t) := by
  simp only [wordBlock, eraseI, eraseL, eraseL_ops, Option.isSome]
  rfl

/-- A tree's block: the boxed exact value, the locals changed only in the
    words. -/
theorem word_run (S : CarrierSpec C) (box add sub mul cmp eq : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq) (hC : M.carrier = C)
    (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
    (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (hDiv : DivmodSpec S M host)
    (env : Nat → Option SVal) (t : WTree) (w : Nat) (ht : t.arith = true)
    (wl st : List WVal) (out : Out) (hh : LeavesHeld S w env wl t)
    (h : wRunF host ar callee [eraseI (wordBlock M t w)] wl st = some out) :
    ∃ wl' v wv, out = .ok wl' (wv :: st) ∧ t.val env = some (.i v) ∧ CanonRepr S v wv ∧
      WordsOnly w wl wl' := by
  rw [eraseI_wordBlock, run_block, run_block] at h
  cases hi : wRunF host ar callee (fastW M.carrier w t ++ [WInstr.call M.box, WInstr.br 1]) wl st with
  | none => simp only [hi] at h; simp at h
  | some o =>
    rcases fast_run S box Ctr.hBox host ar callee M hC hBox w env t ht wl st o hh hi with
        ⟨L, S', hL, rfl⟩ | ⟨L, v, wv, hL, hv, hc, rfl⟩ <;> simp only [hi] at h
    · simp only [Nat.not_lt_zero, ↓reduceIte, List.take_zero, List.nil_append] at h
      cases he : wRunF host ar callee (exactW M t) L st with
      | none => simp only [he] at h; simp at h
      | some oe =>
        simp only [he] at h
        have he' : wRunF host ar callee (exactW M t ++ []) L st = some oe := by simpa using he
        have hhL := hh.after hL
        obtain ⟨v, wv, hv, hc, hr⟩ := exactW_run host ar callee S box add sub mul cmp eq Ctr hBox
          hAdd hSub hMul hCmp hEq hDiv env t L st [] oe ht
          (fun l hl => let ⟨_, x, hx, hcx⟩ := hhL l hl; ⟨x, hx, hcx⟩) he'
        simp [wRunF] at hr
        subst hr
        simp [wRunF] at h
        exact ⟨L, v, wv, h.symm, hv, hc, hL⟩
    · simp [wRunF] at h
      exact ⟨L, v, wv, h.symm, hv, hc, hL⟩

theorem eraseI_cmpBlock (M : MCtx) (op : BinOp) (a b : WTree) (w : Nat) :
    eraseI (cmpBlock M op a b w) = .block 1 (.block 0 (fastW M.carrier w a ++
      fastW M.carrier w b ++ [smallCmpInstr op, WInstr.br 1]) ::
        (exactW M a ++ exactW M b ++ intCmpTail M op)) := by
  simp only [cmpBlock, eraseI, eraseL, eraseL_append, eraseL_ops, exactW, Option.isSome,
    ↓reduceIte, Bool.false_eq_true]

/-- The two words on the stack compared, then out to `$done`. -/
theorem smallCmp_br (op : BinOp) (hop : op.isArith = false) (x y : Int) (L st : List WVal) :
    wRunF host ar callee [smallCmpInstr op, .br 1] L (.i64v y :: .i64v x :: st) =
      some (.br 1 L (b32 (cmpDen op x y) :: st)) := by
  cases op <;> simp [BinOp.isArith] at hop <;> simp [smallCmpInstr, wRunF, cmpDen]

/-- A comparison's block: the comparison of the two trees' exact values, the
    locals changed only in the words. -/
theorem cmp_run (S : CarrierSpec C) (box add sub mul cmp eq : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq) (hC : M.carrier = C)
    (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
    (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (hDiv : DivmodSpec S M host)
    (env : Nat → Option SVal) (op : BinOp) (hop : op.isArith = false) (a b : WTree) (w : Nat)
    (ha : a.arith = true) (hb : b.arith = true)
    (wl st : List WVal) (out : Out) (hh : LeavesHeld S w env wl (.op .add a b))
    (h : wRunF host ar callee [eraseI (cmpBlock M op a b w)] wl st = some out) :
    ∃ wl' x y, out = .ok wl' (b32 (cmpDen op x y) :: st) ∧ a.val env = some (.i x) ∧
      b.val env = some (.i y) ∧ WordsOnly w wl wl' := by
  have hha : LeavesHeld S w env wl a := fun l hl => hh l (by simp [WTree.leaves, hl])
  have hhb : LeavesHeld S w env wl b := fun l hl => hh l (by simp [WTree.leaves, hl])
  -- The exact path, from the locals the `i64` path left.
  have hex : ∀ L, WordsOnly w wl L → ∀ oe,
      wRunF host ar callee (exactW M a ++ exactW M b ++ intCmpTail M op) L st = some oe →
      ∃ x y, oe = .ok L (b32 (cmpDen op x y) :: st) ∧ a.val env = some (.i x) ∧
        b.val env = some (.i y) := by
    intro L hL oe he
    have hhL := hh.after hL
    rw [List.append_assoc] at he
    obtain ⟨x, wa, hx, hca, he⟩ := exactW_run host ar callee S box add sub mul cmp eq Ctr hBox
      hAdd hSub hMul hCmp hEq hDiv env a L st _ oe ha
      (fun l hl => let ⟨_, x, hx, hcx⟩ := hhL l (by simp [WTree.leaves, hl]); ⟨x, hx, hcx⟩) he
    obtain ⟨y, wb, hy, hcb, he⟩ := exactW_run host ar callee S box add sub mul cmp eq Ctr hBox
      hAdd hSub hMul hCmp hEq hDiv env b L (wa :: st) _ oe hb
      (fun l hl => let ⟨_, x, hx, hcx⟩ := hhL l (by simp [WTree.leaves, hl]); ⟨x, hx, hcx⟩) he
    exact ⟨x, y, intCmpTail_step S box add sub mul cmp eq Ctr host ar callee M hCmp hEq op hop
      x y wa wb hca hcb L st oe he, hx, hy⟩
  rw [eraseI_cmpBlock, run_block, run_block] at h
  cases hi : wRunF host ar callee (fastW M.carrier w a ++ fastW M.carrier w b ++
      [smallCmpInstr op, WInstr.br 1]) wl st with
  | none => simp only [hi] at h; simp at h
  | some o =>
    simp only [hi] at h
    rw [hC, List.append_assoc] at hi
    have hbr : ∀ L S', WordsOnly w wl L → o = .br 0 L S' →
        ∃ wl' x y, out = .ok wl' (b32 (cmpDen op x y) :: st) ∧ a.val env = some (.i x) ∧
          b.val env = some (.i y) ∧ WordsOnly w wl wl' := by
      intro L S' hL ho
      subst ho
      simp only [Nat.not_lt_zero, ↓reduceIte, List.take_zero, List.nil_append] at h
      cases he : wRunF host ar callee (exactW M a ++ exactW M b ++ intCmpTail M op) L st with
      | none => simp only [he] at h; simp at h
      | some oe =>
        simp only [he] at h
        obtain ⟨x, y, rfl, hx, hy⟩ := hex L hL oe he
        simp [wRunF] at h
        exact ⟨L, x, y, h.symm, hx, hy, hL⟩
    obtain ⟨L1, hL1, hr1⟩ := fastW_run S host ar callee w env a wl st _ o ha hha hi
    rcases hr1 with ⟨S', rfl⟩ | ⟨x, hx, -, -, hi2⟩
    · exact hbr L1 S' hL1 rfl
    · obtain ⟨L2, hL2, hr2⟩ := fastW_run S host ar callee w env b L1 (.i64v x :: st) _ o hb
        (hhb.after hL1) hi2
      rcases hr2 with ⟨S', rfl⟩ | ⟨y, hy, -, -, hi3⟩
      · exact hbr L2 S' (hL1.trans hL2) rfl
      · rw [smallCmp_br host ar callee op hop] at hi3
        cases hi3
        simp [wRunF] at h
        exact ⟨L2, x, y, h.symm, hx, hy, hL1.trans hL2⟩

theorem lrel_agree {env : Nat → Option SVal} {wl wl' : List WVal} (hl : LRel S M X env wl)
    (hag : ∀ j, j < X.n → wl'[j]? = wl[j]?) (hlen : wl'.length = wl.length) :
    LRel S M X env wl' := by
  refine ⟨by rw [hlen]; exact hl.1, ?_⟩
  intro i v hv
  obtain ⟨hi, w, hw, hr⟩ := hl.2 i v hv
  exact ⟨hi, w, by rw [hag i hi]; exact hw, hr⟩

theorem distinct_append : ∀ {xs ys : List Nat}, distinct (xs ++ ys) = true →
    distinct xs = true ∧ distinct ys = true ∧ ∀ x ∈ xs, x ∉ ys
  | [], ys, h => by simpa [distinct] using h
  | x :: xs, ys, h => by
      simp only [List.cons_append, distinct, Bool.and_eq_true, Bool.not_eq_true'] at h
      obtain ⟨hx, h⟩ := h
      obtain ⟨h1, h2, h3⟩ := distinct_append h
      have hx' : x ∉ xs ++ ys := by simpa using hx
      refine ⟨?_, h2, ?_⟩
      · simp only [distinct, Bool.and_eq_true, Bool.not_eq_true', h1, and_true]
        simpa using fun h => hx' (List.mem_append_left _ h)
      · intro z hz
        rcases List.mem_cons.mp hz with rfl | hz
        · exact fun h => hx' (List.mem_append_right _ h)
        · exact h3 z hz

/-- A leaf of a tree is a local, or a leaf read ahead into one of the tree's
    slots. -/
theorem WTree.leaf_cases : ∀ {t : WTree} {l : WLeaf}, l ∈ t.leaves →
    l.loc ∈ t.slots ∨ (∃ i, l = .local i)
  | .leaf (.local i), l, h => by
      simp [WTree.leaves] at h; exact Or.inr ⟨i, h⟩
  | .leaf (.field tid k base s), l, h => by
      simp [WTree.leaves] at h; subst h; exact Or.inl (by simp [WTree.slots, WLeaf.loc])
  | .leaf (.word tid base s), l, h => by
      simp [WTree.leaves] at h; subst h; exact Or.inl (by simp [WTree.slots, WLeaf.loc])
  | .op _ a b, l, h | .pick _ a b, l, h => by
      simp only [WTree.leaves, List.mem_append] at h
      rcases h with h | h
      · rcases WTree.leaf_cases h with hs | ⟨i, rfl⟩
        · exact Or.inl (by simp [WTree.slots, hs])
        · exact Or.inr ⟨i, rfl⟩
      · rcases WTree.leaf_cases h with hs | ⟨i, rfl⟩
        · exact Or.inl (by simp [WTree.slots, hs])
        · exact Or.inr ⟨i, rfl⟩
  | .lit _, l, h => by simp [WTree.leaves] at h
  | .divLit _ a, l, h | .modLit _ a, l, h | .mulLit _ _ a, l, h => by
      simp only [WTree.leaves] at h
      rcases WTree.leaf_cases h with hs | ⟨i, rfl⟩
      · exact Or.inl (by simpa [WTree.slots] using hs)
      · exact Or.inr ⟨i, rfl⟩

/-- A typed tree's slots lie past the resolver slots. -/
theorem WTree.slots_ge {M : MCtx} {n : Nat} {Γ : Nat → Option Ty} :
    ∀ {t : WTree}, t.ok M n Γ = true → ∀ s ∈ t.slots, n ≤ s
  | .leaf (.local _), _, s, hs => by simp [WTree.slots] at hs
  | .leaf (.field _ _ _ s'), h, s, hs => by
      simp only [WTree.slots, List.mem_singleton] at hs
      subst hs
      simp only [WTree.ok, WLeaf.ok, Bool.and_eq_true, decide_eq_true_eq] at h
      exact h.1
  | .leaf (.word _ _ s'), h, s, hs => by
      simp only [WTree.slots, List.mem_singleton] at hs
      subst hs
      simp only [WTree.ok, WLeaf.ok, Bool.and_eq_true, decide_eq_true_eq] at h
      exact h.1.1
  | .op _ a b, h, s, hs => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.slots, List.mem_append] at hs
      rcases hs with hs | hs
      · exact WTree.slots_ge h.1.2 s hs
      · exact WTree.slots_ge h.2 s hs
  | .lit _, _, s, hs => by simp [WTree.slots] at hs
  | .divLit _ a, h, s, hs | .modLit _ a, h, s, hs => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.slots] at hs
      exact WTree.slots_ge h.2 s hs
  | .mulLit _ _ a, h, s, hs => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.slots] at hs
      exact WTree.slots_ge h.2 s hs
  | .pick _ a b, h, s, hs => by
      simp only [WTree.ok, Bool.and_eq_true] at h
      simp only [WTree.slots, List.mem_append] at hs
      rcases hs with hs | hs
      · exact WTree.slots_ge h.1 s hs
      · exact WTree.slots_ge h.2 s hs

/-- Reading the field leaves ahead stores each one's carrier in its slot:
    the locals relation holds, nothing but the slots changes, and every leaf
    is held. -/
theorem aheadW_run {Γ : Nat → Option Ty} {env : Nat → Option SVal} (henv : EnvTy M env Γ) :
    ∀ (t : WTree) (wl st : List WVal) (rest : List WInstr) (out : Out),
      t.ok M X.n Γ = true → distinct t.slots = true → LRel S M X env wl →
      wRunF host ar callee (aheadW M t ++ rest) wl st = some out →
      ∃ wl', LRel S M X env wl' ∧ wl'.length = wl.length ∧
        (∀ j, j ∉ t.slots → wl'[j]? = wl[j]?) ∧
        (∀ l ∈ t.leaves, ∃ x, l.val env = some (.i x) ∧
          ∀ wv, wl'[l.loc]? = some wv → l.holds S x wv) ∧
        wRunF host ar callee rest wl' st = some out
  | .leaf (.local i), wl, st, rest, out, hok, _, hl, h => by
      simp only [WTree.ok, WLeaf.ok, beq_iff_eq] at hok
      obtain ⟨v, hv, hTv⟩ := envTy_get henv hok
      obtain ⟨x, rfl⟩ := hasTy_int hTv
      obtain ⟨_, wv, hw, hr⟩ := hl.2 i _ hv
      refine ⟨wl, hl, rfl, fun _ _ => rfl, ?_, by simpa [aheadW] using h⟩
      intro l hl'
      simp only [WTree.leaves, List.mem_singleton] at hl'
      subst hl'
      exact ⟨x, by simp [WLeaf.val, hv], fun wv' hw' => by
        simp only [WLeaf.loc] at hw'; rw [hw] at hw'; cases hw'; exact hr⟩
  | .leaf (.field tid k base s), wl, st, rest, out, hok, _, hl, h => by
      simp only [WTree.ok, WLeaf.ok, Bool.and_eq_true, decide_eq_true_eq] at hok
      obtain ⟨hns, hm⟩ := hok
      split at hm
      · rename_i tid' fts hΓ hR
        simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hm
        obtain ⟨⟨rfl, h2⟩, hk⟩ := hm
        obtain ⟨v, hv, hTv⟩ := envTy_get henv hΓ
        obtain ⟨fs, fts', rfl, hR', hfs⟩ := hasTy_record hTv
        rw [hR] at hR'
        cases hR'
        obtain ⟨sv, hsv, hTsv⟩ := hasTyL_get hfs hk
        obtain ⟨x, rfl⟩ := hasTy_int hTsv
        obtain ⟨hb, wr, hwr, hrr⟩ := hl.2 base _ hv
        obtain ⟨ws, rfl, hws⟩ := (srepr_record hR h2 _ _).mp hrr
        obtain ⟨wv, hw, hwx⟩ := sreprL_get hws hsv
        simp [aheadW, wRunF, hwr, hw] at h
        refine ⟨wl.set s wv, lrel_agree hl (fun j hj => by
            simp only [List.getElem?_set]; rw [if_neg (by omega)]) (by simp),
          by simp, fun j hj => ?_, ?_, h⟩
        · simp only [WTree.slots, List.mem_singleton] at hj
          simp only [List.getElem?_set]; rw [if_neg (by omega)]
        · intro l hl'
          simp only [WTree.leaves, List.mem_singleton] at hl'
          subst hl'
          refine ⟨x, by simp [WLeaf.val, hv, hsv], fun wv' hw' => ?_⟩
          have : wv' = wv := by
            simp only [WLeaf.loc, List.getElem?_set] at hw'
            split at hw' <;> (try split at hw') <;> simp_all
          subst this
          exact hwx
      · cases hm
  | .leaf (.word tid base s), wl, st, rest, out, hok, _, hl, h => by
      simp only [WTree.ok, WLeaf.ok, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at hok
      obtain ⟨⟨hns, hΓ⟩, hw⟩ := hok
      obtain ⟨v, hv, hTv⟩ := envTy_get henv hΓ
      obtain ⟨fs, fts', rfl, hR', hfs⟩ := hasTy_record hTv
      obtain ⟨hb, wr, hwr, hrr⟩ := hl.2 base _ hv
      obtain ⟨x, rfl, rfl, b1, b2⟩ := (srepr_word hw fs wr).mp hrr
      simp [aheadW, wRunF, hwr] at h
      refine ⟨wl.set s (.i64v x), lrel_agree hl (fun j hj => by
          simp only [List.getElem?_set]; rw [if_neg (by omega)]) (by simp),
        by simp, fun j hj => ?_, ?_, h⟩
      · simp only [WTree.slots, List.mem_singleton] at hj
        simp only [List.getElem?_set]; rw [if_neg (by omega)]
      · intro l hl'
        simp only [WTree.leaves, List.mem_singleton] at hl'
        subst hl'
        refine ⟨x, by simp [WLeaf.val, hv], fun wv' hw' => ?_⟩
        have : wv' = .i64v x := by
          simp only [WLeaf.loc, List.getElem?_set] at hw'
          split at hw' <;> (try split at hw') <;> simp_all
        subst this
        exact ⟨rfl, by simpa using b1, by simpa using b2⟩
  | .op _ a b, wl, st, rest, out, hok, hd, hl, h => by
      simp only [WTree.ok, Bool.and_eq_true] at hok
      obtain ⟨⟨_, hoka⟩, hokb⟩ := hok
      simp only [WTree.slots] at hd
      obtain ⟨hda, hdb, hab⟩ := distinct_append hd
      simp only [aheadW, List.append_assoc] at h
      obtain ⟨wl1, hl1, hlen1, hkeep1, hheld1, h⟩ := aheadW_run henv a wl st _ out hoka hda hl h
      obtain ⟨wl2, hl2, hlen2, hkeep2, hheld2, h⟩ := aheadW_run henv b wl1 st _ out hokb hdb hl1 h
      refine ⟨wl2, hl2, hlen2.trans hlen1, fun j hj => ?_, ?_, h⟩
      · simp only [WTree.slots, List.mem_append, not_or] at hj
        rw [hkeep2 j hj.2, hkeep1 j hj.1]
      · intro l hl'
        simp only [WTree.leaves, List.mem_append] at hl'
        rcases hl' with hl' | hl'
        · obtain ⟨x, hv, hc⟩ := hheld1 l hl'
          refine ⟨x, hv, fun wv hw => hc wv ?_⟩
          have hnot : l.loc ∉ b.slots := by
            rcases WTree.leaf_cases hl' with hs | ⟨i, rfl⟩
            · exact hab _ hs
            · intro hin
              have hge := WTree.slots_ge hokb i hin
              have hlt := (hl.2 i _ (by simpa [WLeaf.val] using hv)).1
              omega
          rw [← hkeep2 _ hnot]; exact hw
        · exact hheld2 l hl'
  | .lit _, wl, st, rest, out, _, _, hl, h => by
      exact ⟨wl, hl, rfl, fun _ _ => rfl, by simp [WTree.leaves], by simpa [aheadW] using h⟩
  | .divLit _ a, wl, st, rest, out, hok, hd, hl, h
  | .modLit _ a, wl, st, rest, out, hok, hd, hl, h => by
      simp only [WTree.ok, Bool.and_eq_true] at hok
      simp only [WTree.slots] at hd
      simp only [aheadW] at h
      obtain ⟨wl1, hl1, hlen1, hkeep1, hheld1, h⟩ := aheadW_run henv a wl st _ out hok.2 hd hl h
      exact ⟨wl1, hl1, hlen1, fun j hj => hkeep1 j (by simpa [WTree.slots] using hj),
        fun l hl' => hheld1 l (by simpa [WTree.leaves] using hl'), h⟩
  | .mulLit _ _ a, wl, st, rest, out, hok, hd, hl, h => by
      simp only [WTree.ok, Bool.and_eq_true] at hok
      simp only [WTree.slots] at hd
      simp only [aheadW] at h
      obtain ⟨wl1, hl1, hlen1, hkeep1, hheld1, h⟩ := aheadW_run henv a wl st _ out hok.2 hd hl h
      exact ⟨wl1, hl1, hlen1, fun j hj => hkeep1 j (by simpa [WTree.slots] using hj),
        fun l hl' => hheld1 l (by simpa [WTree.leaves] using hl'), h⟩
  | .pick _ a b, wl, st, rest, out, hok, hd, hl, h => by
      simp only [WTree.ok, Bool.and_eq_true] at hok
      obtain ⟨hoka, hokb⟩ := hok
      simp only [WTree.slots] at hd
      obtain ⟨hda, hdb, hab⟩ := distinct_append hd
      simp only [aheadW, List.append_assoc] at h
      obtain ⟨wl1, hl1, hlen1, hkeep1, hheld1, h⟩ := aheadW_run henv a wl st _ out hoka hda hl h
      obtain ⟨wl2, hl2, hlen2, hkeep2, hheld2, h⟩ := aheadW_run henv b wl1 st _ out hokb hdb hl1 h
      refine ⟨wl2, hl2, hlen2.trans hlen1, fun j hj => ?_, ?_, h⟩
      · simp only [WTree.slots, List.mem_append, not_or] at hj
        rw [hkeep2 j hj.2, hkeep1 j hj.1]
      · intro l hl'
        simp only [WTree.leaves, List.mem_append] at hl'
        rcases hl' with hl' | hl'
        · obtain ⟨x, hv, hc⟩ := hheld1 l hl'
          refine ⟨x, hv, fun wv hw => hc wv ?_⟩
          have hnot : l.loc ∉ b.slots := by
            rcases WTree.leaf_cases hl' with hs | ⟨i, rfl⟩
            · exact hab _ hs
            · intro hin
              have hge := WTree.slots_ge hokb i hin
              have hlt := (hl.2 i _ (by simpa [WLeaf.val] using hv)).1
              omega
          rw [← hkeep2 _ hnot]; exact hw
        · exact hheld2 l hl'

/-- The `Int` tree node: its leaves read ahead, then its block, compute the
    tree's value, the locals relation kept. -/
theorem word_step (S : CarrierSpec C) (box add sub mul cmp eq : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq) (hC : M.carrier = C)
    (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
    (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (hDiv : DivmodSpec S M host)
    (F : Nat → List SVal → Option SVal) {Γ : Nat → Option Ty} {env : Nat → Option SVal}
    {wl st : List WVal} {out : Out} (t : WTree) (w : Nat)
    (hok : wordOk M X.n Γ t w = true) (henv : EnvTy M env Γ) (hl : LRel S M X env wl)
    (hrun : wRunF host ar callee (eraseL ((aheadW M t).map .op ++ [wordBlock M t w])) wl st =
      some out) :
    ∃ sv, eval F env (.intWord t w) = some sv ∧ HasTy M sv .int ∧
      Res S M X false env st sv out := by
  simp only [wordOk, Bool.and_eq_true, decide_eq_true_eq] at hok
  obtain ⟨⟨htok, hnw⟩, hd⟩ := hok
  obtain ⟨hds, -, hdis⟩ := distinct_append hd
  rw [eraseL_append, eraseL_ops] at hrun
  simp only [eraseL] at hrun
  obtain ⟨wl1, hl1, -, -, hheld, h⟩ := aheadW_run host ar callee henv t wl st _ out htok hds hl hrun
  have hh : LeavesHeld S w env wl1 t := by
    intro l hl'
    obtain ⟨x, hv, hc⟩ := hheld l hl'
    refine ⟨?_, x, hv, hc⟩
    rcases WTree.leaf_cases hl' with hs | ⟨i, rfl⟩
    · have := hdis _ hs
      simp only [List.mem_cons, List.mem_singleton, not_or, List.not_mem_nil] at this
      omega
    · have hlt := (hl1.2 i _ (by simpa [WLeaf.val] using hv)).1
      simp only [WLeaf.loc]
      omega
  obtain ⟨wl2, v, wv, rfl, hv, hc, hwo⟩ := word_run host ar callee S box add sub mul cmp eq Ctr hC
    hBox hAdd hSub hMul hCmp hEq hDiv env t w (WTree.arith_of_ok htok) wl1 st out hh h
  exact ⟨.i v, by simp [eval, hv], by simp [HasTy],
    res_ok (by simpa [SRepr] using hc)
      (lrel_agree hl1 (fun j hj => hwo.2 j (Or.inl (by omega))) hwo.1)⟩

/-- The comparison node: the leaves of both trees read ahead, then its block,
    compute the comparison of the trees' values, the locals relation kept. -/
theorem cmp_step (S : CarrierSpec C) (box add sub mul cmp eq : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq) (hC : M.carrier = C)
    (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
    (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (hDiv : DivmodSpec S M host)
    (F : Nat → List SVal → Option SVal) {Γ : Nat → Option Ty} {env : Nat → Option SVal}
    {wl st : List WVal} {out : Out} (op : BinOp) (a b : WTree) (w : Nat)
    (hok : cmpWordOk M X.n Γ op a b w = true) (henv : EnvTy M env Γ) (hl : LRel S M X env wl)
    (hrun : wRunF host ar callee
      (eraseL ((aheadW M a ++ aheadW M b).map .op ++ [cmpBlock M op a b w])) wl st =
      some out) :
    ∃ sv, eval F env (.intCmp op a b w) = some sv ∧ HasTy M sv .bool ∧
      Res S M X false env st sv out := by
  simp only [cmpWordOk, Bool.and_eq_true, Bool.not_eq_true'] at hok
  obtain ⟨hop, hok⟩ := hok
  simp only [wordOk, Bool.and_eq_true, decide_eq_true_eq] at hok
  obtain ⟨⟨htok, hnw⟩, hd⟩ := hok
  obtain ⟨hds, -, hdis⟩ := distinct_append hd
  rw [eraseL_append, eraseL_ops] at hrun
  simp only [eraseL] at hrun
  have hrun' : wRunF host ar callee (aheadW M (.op .add a b) ++ [eraseI (cmpBlock M op a b w)])
      wl st = some out := by simpa [aheadW] using hrun
  obtain ⟨wl1, hl1, -, -, hheld, h⟩ :=
    aheadW_run host ar callee henv (.op .add a b) wl st _ out htok hds hl hrun'
  have hh : LeavesHeld S w env wl1 (.op .add a b) := by
    intro l hl'
    obtain ⟨x, hv, hc⟩ := hheld l hl'
    refine ⟨?_, x, hv, hc⟩
    rcases WTree.leaf_cases hl' with hs | ⟨i, rfl⟩
    · have := hdis _ hs
      simp only [List.mem_cons, List.mem_singleton, not_or, List.not_mem_nil] at this
      omega
    · have hlt := (hl1.2 i _ (by simpa [WLeaf.val] using hv)).1
      simp only [WLeaf.loc]
      omega
  have harith := WTree.arith_of_ok htok
  simp only [WTree.arith, BinOp.isArith, Bool.true_and, Bool.and_eq_true] at harith
  obtain ⟨wl2, x, y, rfl, hx, hy, hwo⟩ := cmp_run host ar callee S box add sub mul cmp eq Ctr hC
    hBox hAdd hSub hMul hCmp hEq hDiv env op hop a b w harith.1 harith.2 wl1 st out hh h
  exact ⟨.b (cmpDen op x y), by simp [eval, WTree.val, hx, hy, intBin_cmp hop], by simp [HasTy],
    res_ok (by simp [SRepr])
      (lrel_agree hl1 (fun j hj => hwo.2 j (Or.inl (by omega))) hwo.1)⟩

end WordStep

section Agreement
variable {C : Nat} (S : CarrierSpec C)
  (box add sub mul cmp eq neg : List WVal → Option WVal)
  (Ctr : Contracts S box add sub mul cmp eq)
  (hNegC : ∀ x w r, CanonRepr S x w → neg [w] = some r →
    CanonRepr S (-x) r)
  (host : HostTbl) (ar : Nat → Option Nat) (callee : Callee) (M : MCtx)
  (hCarrier : M.carrier = C)
  (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
  (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
  (hNeg : host M.neg = some (1, neg))
  (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
  (R : XHost S M host)
  (F : Nat → List SVal → Option SVal)
  (hCallees : ∀ f sig, M.sigs f = some sig →
    Contract S M host ar callee f sig (F f))
  (hConsF : ∀ t f, M.listCons t = some f → ∀ h tl sv, HasTy M tl (.list t) →
    F f [h, tl] = some sv → sv = .cons t h tl)
  (X : LCtx)
include Ctr hNegC hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R hCallees hConsF

set_option hygiene false in
/-- The size side condition of a recursive call in the agreement proofs: the
    argument is a strict part of the one the enclosing case matched, whose
    bound the case's `hsz` states. -/
macro "agreement_size" : tactic =>
  `(tactic| first
    | omega
    | (simp at hsz ⊢; omega))

/-! The recursion of the agreement theorems is a strong induction on a size
bound: each theorem's cases form a non-recursive step over hypotheses that
answer every strictly smaller argument, and one induction on the bound joins
the steps. The theorems keep their statements. A step need not use every
hypothesis it is given. -/
set_option linter.unusedVariables false

section Steps
variable (n : Nat)
  (agreement :
    ∀ (e : Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out),
      tyOf M X.n Γ tail e = some T →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerW M X Γ tail e) wl st = some out →
      (_ : sizeOf e < n := by agreement_size) →
      (∃ sv, eval F env e = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (eval F env e) (escv F env e) (bareTries e) out)
  (agreementArgs :
    ∀ (es : List Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (Ts : List Ty)
      (wl st : List WVal) (out : Out),
      tysOf M X.n Γ es = some Ts →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerArgsW M X Γ es) wl st = some out →
      (_ : sizeOf es < n := by agreement_size) →
      (∃ svs ws wl', out = .ok wl' (ws.reverse ++ st) ∧
        evalArgs F env es = some svs ∧ HasTyL M svs Ts ∧
        SReprL S M svs ws ∧ LRel S M X env wl') ∨
        Esc S M (evalArgs F env es) (escvArgs F env es) (bareTriesL es) out)
  (agreementIntArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (sc : List BI) (bt : Option Ty) (x : Int),
      (∀ wl0 st0 out0, LRel S M X env wl0 →
        wRunF host ar callee (eraseL sc) wl0 st0 = some out0 →
        ∃ wl1 w, out0 = .ok wl1 (w :: st0) ∧ CanonRepr S x w ∧
          LRel S M X env wl1) →
      (∀ k, escFreeL k (eraseL sc) = true) →
      tyIntArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerIntArms M X Γ tail sc bt arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv, evalArms F env (.i x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.i x) arms) (escvArms F env (.i x) arms) (bareTriesA arms) out)
  (agreementBoolArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : Bool),
      tyBoolArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerBoolArms M X Γ tail bt arms)) wl (b32 x :: st) =
        some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv, evalArms F env (.b x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.b x) arms) (escvArms F env (.b x) arms) (bareTriesA arms) out)
  (agreementOptArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.option t) →
      tyOptArms M X.n Γ tail t arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerOptArms M X Γ tail bt t arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out)
  (agreementResArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t e : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.result t e) →
      tyResArms M X.n Γ tail t e arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerResArms M X Γ tail bt t e arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out)
  (agreementVarArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (tid cv : Nat) (fs : List SVal)
      (ws : List WVal) (fts : List Ty),
      wl[X.subj]? = some (.structv (M.ctorStruct tid cv) ws) →
      SReprL S M fs ws → ctorFields M tid cv = some fts → HasTyL M fs fts →
      coversB cv arms = true →
      (∀ c fc, ctorFields M tid c = some fc → M.ctorStruct tid c = M.ctorStruct tid cv →
        c = cv) →
      tyVarArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerVarArms M X Γ tail bt tid arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv, evalArms F env (.variant tid cv fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.variant tid cv fs) arms) (escvArms F env (.variant tid cv fs) arms) (bareTriesA arms) out)
  (agreementStrArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : List Nat),
      ((∃ k b r, arms = .cons (.litStr k) b r) → wl[X.subj]? = some (strW M x)) →
      tyStrArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerStrArms M X Γ tail bt arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv, evalArms F env (.s x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.s x) arms) (escvArms F env (.s x) arms) (bareTriesA arms) out)
  (agreementTupArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (tid : Nat) (fs : List SVal) (ws : List WVal)
      (fts : List Ty),
      wl[X.subj]? = some (.structv (M.structOf tid) ws) →
      SReprL S M fs ws → M.recFields tid = some fts → HasTyL M fs fts →
      tyTupArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerTupArms M X Γ tail tid arms)) wl st = some out →
      (_ : sizeOf arms < n := by agreement_size) →
      (∃ sv, evalArms F env (.record tid fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.record tid fs) arms) (escvArms F env (.record tid fs) arms) (bareTriesA arms) out)
include agreement agreementArgs agreementIntArms agreementBoolArms agreementOptArms agreementResArms agreementVarArms agreementStrArms agreementTupArms

theorem agreement_step :
    ∀ (e : Expr) (hsz : sizeOf e < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out),
      tyOf M X.n Γ tail e = some T →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerW M X Γ tail e) wl st = some out →
      (∃ sv, eval F env e = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (eval F env e) (escv F env e) (bareTries e) out
  | .literal (.int k), hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨hband, rfl⟩ := tyOf_litInt_inv hty
      have hk : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
        simpa [inI64Band, Bool.and_eq_true, decide_eq_true_eq] using hband
      cases hb : box [.i64v k] with
      | none => simp [lowerW, lowerB, eraseL, eraseI, wRunF, hBox, popArgs, hb] at hrun
      | some r =>
          simp [lowerW, lowerB, eraseL, eraseI, wRunF, hBox, popArgs, hb] at hrun
          subst hrun
          refine Or.inl ⟨.i k, by simp [eval], by simp [HasTy], res_ok ?_ hl⟩
          simp only [SRepr]
          exact Ctr.hBox k r hk.1 hk.2 hb
  | .literal (.bool v), hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      have hT := tyOf_litBool_inv hty
      subst hT
      simp [lowerW, lowerB, eraseL, eraseI, wRunF] at hrun
      subst hrun
      exact Or.inl ⟨.b v, by simp [eval], by simp [HasTy], res_ok (by simp [SRepr, b32]) hl⟩
  | .literal (.float bits), hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      have hT := tyOf_litFloat_inv hty
      subst hT
      simp [lowerW, lowerB, eraseL, eraseI, wRunF] at hrun
      subst hrun
      exact Or.inl ⟨.f bits, by simp [eval], by simp [HasTy], res_ok (by simp [SRepr]) hl⟩
  | .literal (.str bytes), hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      have hT := tyOf_litStr_inv hty
      subst hT
      simp [lowerW, lowerB, strLitB, eraseL, eraseI, wRunF] at hrun
      subst hrun
      refine Or.inl ⟨.s bytes, by simp [eval], by simp [HasTy], res_ok ?_ hl⟩
      simp [SRepr, strW, Function.comp_def]
  | .local i, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      simp only [tyOf] at hty
      obtain ⟨sv, hsv, hT⟩ := envTy_get henv hty
      obtain ⟨_, w, hw, hrep⟩ := hl.2 i sv hsv
      simp [lowerW, lowerB, eraseL, eraseI, wRunF, hw] at hrun
      subst hrun
      exact Or.inl ⟨sv, by simp [eval, hsv], hT, res_ok hrep hl⟩
  | .let_ b v body, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨hbn, hΓb, Tv, htv, htb⟩ := tyOf_let_inv hty
      simp only [lowerW, lowerB, htv, eraseL_append, List.append_assoc] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement v Γ env false Tv wl st o1 htv henv hl h1 with ⟨sv1, hev1, hT1, hres1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
      simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append, wRunF] at hseq
      have henv' : EnvTy M (upd env b sv1) (upd Γ b Tv) := envTy_upd henv hT1
      have hl' := lrel_bind hl1 hbn hw1
      rcases agreement body (upd Γ b Tv) (upd env b sv1) tail T (wl1.set b w1) st out htb henv' hl'
          hseq with ⟨sv, hev, hT, hres⟩ | hE
      rotate_left
      · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
          (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
          (fun R hR => by simp [bareTries, hR]))
      have hfree := envTy_free henv hΓb
      exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, res_of_upd hfree hres⟩
  | .call (.fn f) args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨sig, hsig, hts, rfl⟩ := tyOf_callFn_inv hty
      obtain ⟨hhost, har, hspec⟩ := hCallees f sig hsig
      simp only [lowerW, lowerB, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreementArgs args Γ env sig.params wl st o1 hts henv hl h1 with
        ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      have hlen : sig.params.length = ws.length := by
        rw [← hasTyL_length hTs, sreprL_length hrep]
      simp only [seqOut, eraseL, eraseI] at hseq
      cases hr : callee f ws with
      | none => simp [wRunF, hhost, har, hlen, popArgs_rev, hr] at hseq
      | some r =>
          simp [wRunF, hhost, har, hlen, popArgs_rev, hr] at hseq
          subst hseq
          obtain ⟨sv, hm, hsv, hT⟩ := hspec svs ws r hTs hrep hr
          exact Or.inl ⟨sv, by simp [eval, hevs, hm], hT, res_ok hsv hl1⟩
  | .call (.builtin bi) args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨ts, hts, hbt⟩ := tyOf_callBuiltin_inv hty
      simp only [lowerW, lowerB, eraseL_append, hts] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreementArgs args Γ env ts wl st o1 hts henv hl h1 with
        ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      simp only [seqOut] at hseq
      by_cases hvg : bi = .vecGet
      · subst hvg
        obtain ⟨t, rfl, hdt, rfl⟩ := builtinTy_vecGet_inv hbt
        obtain ⟨vv, svs1, rfl, hv, hT1⟩ := hasTyL_cons_inv hTs
        obtain ⟨vi, svs2, rfl, hi, hT2⟩ := hasTyL_cons_inv hT1
        have := hasTyL_nil_inv hT2; subst this
        obtain ⟨wv, ws1, rfl, hwv, hr1⟩ := sreprL_cons_inv hrep
        obtain ⟨wi, ws2, rfl, hwi, hr2⟩ := sreprL_cons_inv hr1
        have := sreprL_nil_inv hr2; subst this
        obtain ⟨vs, rfl, hvs⟩ := hasTy_vec hv
        obtain ⟨z, rfl⟩ := hasTy_int hi
        obtain ⟨sv, w, wl2, hbe, hT, hsw, rfl, hl2⟩ :=
          vecGet_step R X hdt hvs hwv hwi hl1 hseq
        exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl2⟩
      simp [builtinB, hvg] at hseq
      by_cases hmg : bi = .mapGet
      · subst hmg
        obtain ⟨k, v, f, rfl, _, _, hf, rfl⟩ := builtinTy_mapGet_inv hbt
        obtain ⟨m, svs1, rfl, hm, hT1⟩ := hasTyL_cons_inv hTs
        obtain ⟨key, svs2, rfl, hk, hT2⟩ := hasTyL_cons_inv hT1
        have := hasTyL_nil_inv hT2; subst this
        obtain ⟨wm, ws1, rfl, hwm, hr1⟩ := sreprL_cons_inv hrep
        obtain ⟨wk, ws2, rfl, hwk, hr2⟩ := sreprL_cons_inv hr1
        have := sreprL_nil_inv hr2; subst this
        obtain ⟨sv, w, hbe, hT, hsw, rfl⟩ :=
          mapGet_step R ar callee hf hm hk hwm hwk hseq
        exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl1⟩
      by_cases hfi : bi = .strFromInt
      · subst hfi
        obtain ⟨sv, w, hbe, hT, hsw, rfl⟩ :=
          fromInt_step R ar callee ts T hbt svs ws hTs hrep wl1 st out hseq
        exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl1⟩
      cases hlr : bi.listRole with
      | none =>
          cases hib : bi.isBytes with
          | false =>
              obtain ⟨sv, w, hbe, hT, hsw, rfl⟩ :=
                builtin_step host ar callee bi hlr hib hfi hvg hmg ts T hbt svs ws hTs hrep wl1 st out hseq
              exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl1⟩
          | true =>
              obtain ⟨sv, w, hbe, hT, hsw, rfl⟩ :=
                bytesBuiltin_step R hCarrier box hBox Ctr.hBox ar callee bi hib ts T hbt svs ws
                  hTs hrep wl1 st out hseq
              exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl1⟩
      | some r =>
          obtain ⟨sv, w, hbe, hT, hsw, rfl⟩ :=
            listBuiltin_step R box hBox Ctr.hBox ar callee bi r hlr ts T hbt svs ws hTs hrep
              wl1 st out hseq
          exact Or.inl ⟨sv, by simp [eval, hevs, hbe], hT, res_ok hsw hl1⟩
  | .call (.intrinsic ie) args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨a, k, rfl, hk0, hband, hta, rfl⟩ := tyOf_intrinsic_inv hty
      simp only [lowerW, lowerB, lowerArgsB, eraseL_append, List.append_nil,
        List.append_assoc] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement a Γ env false .int wl st o1 hta henv hl h1 with
        ⟨sva, heva, hTa, hresa⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, evalArgs, h])
          (fun x hx => by simp [escv, escvArgs, hx])
          (fun R hR => by simp [bareTries, bareTriesL, hR]))
      obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
      simp only [seqOut] at hseq
      obtain ⟨o2, h2, hseq2⟩ := run_split hseq
      rcases agreement (.literal (.int k)) Γ env false .int wl1
        (wa :: st) o2 (by simp [tyOf, hband]) henv hl1 h2 with ⟨svd, hevd, hTd, hresd⟩ | hE
      rotate_left
      · exact (esc_nil (by simpa only [bareTries] using hE)).elim
      obtain ⟨wl2, wd, rfl, hwd, hl2⟩ := res_false hresd
      simp only [seqOut, eraseL, eraseI] at hseq2
      obtain ⟨x, rfl⟩ := hasTy_int hTa
      simp only [eval, Option.some.injEq] at hevd
      subst hevd
      obtain ⟨w, sv, hsv, rfl, hw⟩ := intrinsic_run R ar callee ie x k hk0 wa wd
        (by simpa [SRepr] using hwa) (by simpa [SRepr] using hwd) wl2 st out hseq2
      refine Or.inl ⟨sv, by simp [eval, evalArgs, heva, hsv], ?_, res_ok hw hl2⟩
      cases ie <;> simp [intrinsicEval, hk0] at hsv <;> subst hsv <;> simp [HasTy]
  | .call (.bitwise bb) args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨a, b, rfl, hta, htb, rfl⟩ := tyOf_bitwise_inv hty
      simp only [lowerW, lowerB, lowerArgsB, eraseL_append, List.append_nil,
        List.append_assoc] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement a Γ env false .int wl st o1 hta henv hl h1 with
        ⟨sva, heva, hTa, hresa⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, evalArgs, h])
          (fun x hx => by simp [escv, escvArgs, hx])
          (fun R hR => by simp [bareTries, bareTriesL, hR]))
      obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
      simp only [seqOut] at hseq
      obtain ⟨o2, h2, hseq2⟩ := run_split hseq
      rcases agreement b Γ env false .int wl1 (wa :: st) o2 htb henv hl1 h2 with
        ⟨svb, hevb, hTb, hresb⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, evalArgs, heva, h])
          (fun x hx => by simp [escv, escvArgs, escv_none_of_eval heva, heva, hx])
          (fun R hR => by simp [bareTries, bareTriesL, hR]))
      obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
      simp only [seqOut, eraseL, eraseI] at hseq2
      obtain ⟨x, rfl⟩ := hasTy_int hTa
      obtain ⟨y, rfl⟩ := hasTy_int hTb
      obtain ⟨w, rfl, hw⟩ := bitwise_run R ar callee bb x y wa wb
        (by simpa [SRepr] using hwa) (by simpa [SRepr] using hwb) wl2 st out hseq2
      exact Or.inl ⟨.i (bb.z x y), by simp [eval, evalArgs, heva, hevb, bitwiseEval],
        by simp [HasTy], res_ok hw hl2⟩
  | .call (.pick pb) args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨a, b, rfl, hta, htb, rfl⟩ := tyOf_pick_inv hty
      simp only [lowerW, lowerB, eraseL_append, eraseL_ops, List.append_assoc] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement a Γ env false .int wl st o1 hta henv hl h1 with
        ⟨sva, heva, hTa, hresa⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, evalArgs, h])
          (fun x hx => by simp [escv, escvArgs, hx])
          (fun R hR => by simp [bareTries, bareTriesL, hR]))
      obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
      simp only [seqOut] at hseq
      obtain ⟨o2, h2, hseq2⟩ := run_split hseq
      rcases agreement b Γ env false .int wl1 (wa :: st) o2 htb henv hl1 h2 with
        ⟨svb, hevb, hTb, hresb⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, evalArgs, heva, h])
          (fun x hx => by simp [escv, escvArgs, escv_none_of_eval heva, heva, hx])
          (fun R hR => by simp [bareTries, bareTriesL, hR]))
      obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
      simp only [seqOut] at hseq2
      obtain ⟨x, rfl⟩ := hasTy_int hTa
      obtain ⟨y, rfl⟩ := hasTy_int hTb
      obtain ⟨o3, h3, hseq3⟩ := run_split hseq2
      have hop : pb.op.isArith = false := by cases pb <;> rfl
      have hout := intCmpTail_step S box add sub mul cmp eq Ctr host ar callee M hCmp
        hEq pb.op hop x y wa wb hwa hwb wl2 st o3 h3
      subst hout
      simp only [seqOut, eraseL, eraseI, b32] at hseq3
      rw_if at hseq3
      -- the picked operand runs again from the locals the comparison left;
      -- it evaluated once already, so it cannot return early now
      cases hc : cmpDen pb.op x y
      · simp only [hc, ↓reduceIte] at hseq3
        rcases agreement b Γ env false .int wl2 st out htb henv hl2 hseq3 with
          ⟨sv, hev', _, hres⟩ | hE
        · rw [hevb] at hev'
          cases hev'
          obtain ⟨wl3, w, rfl, hw, hl3⟩ := res_false hres
          refine Or.inl ⟨.i y, ?_, by simp [HasTy], res_ok hw hl3⟩
          cases pb <;> simp [PickBuiltin.op, cmpDen] at hc <;>
            simp [eval, evalArgs, heva, hevb, pickEval, PickBuiltin.z] <;> omega
        · exact (esc_some hE hevb).elim
      · simp only [hc, ↓reduceIte] at hseq3
        rcases agreement a Γ env false .int wl2 st out hta henv hl2 hseq3 with
          ⟨sv, hev', _, hres⟩ | hE
        · rw [heva] at hev'
          cases hev'
          obtain ⟨wl3, w, rfl, hw, hl3⟩ := res_false hres
          refine Or.inl ⟨.i x, ?_, by simp [HasTy], res_ok hw hl3⟩
          cases pb <;> simp [PickBuiltin.op, cmpDen] at hc <;>
            simp [eval, evalArgs, heva, hevb, pickEval, PickBuiltin.z] <;> omega
        · exact (esc_some hE heva).elim
  | .tailCall f args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨rfl, sig, hsig, hts, rfl⟩ := tyOf_tailCall_inv hty
      obtain ⟨hhost, har, hspec⟩ := hCallees f sig hsig
      simp only [lowerW, lowerB, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreementArgs args Γ env sig.params wl st o1 hts henv hl h1 with
        ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      have hlen : sig.params.length = ws.length := by
        rw [← hasTyL_length hTs, sreprL_length hrep]
      simp only [seqOut, eraseL, eraseI] at hseq
      cases hr : callee f ws with
      | none => simp [wRunF, har, hlen, popArgs_rev, hr] at hseq
      | some r =>
          simp [wRunF, har, hlen, popArgs_rev, hr] at hseq
          subst hseq
          obtain ⟨sv, hm, hsv, hT⟩ := hspec svs ws r hTs hrep hr
          exact Or.inl ⟨sv, by simp [eval, hevs, hm], hT, ⟨rfl, hsv⟩⟩
  | .binOp op l r, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      rcases tyOf_binOp_inv hty with ⟨htl, htr, hT⟩ | ⟨htl, htr, hop, rfl⟩ |
        ⟨htl, htr, hop, rfl⟩ | ⟨htl, htr, hsop⟩
      · -- Int operands
        simp only [lowerW, lowerB, htl] at hrun
        cases hA : op.isArith
        · -- a comparison
          simp only [hA, Bool.false_eq_true, ↓reduceIte] at hT hrun
          subst hT
          cases hlk : litInt? l with
          | some kk =>
              have hl0 := litInt?_some hlk
              subst hl0
              have hband := (tyOf_litInt_inv htl).1
              simp only [litInt?] at hrun
              cases hsr : slot? r with
              | some i =>
                  have hr0 := slot?_some hsr
                  subst hr0
                  simp only [slot?, hCarrier] at hrun
                  simp only [tyOf] at htr
                  obtain ⟨sv, hsv, hTv⟩ := envTy_get henv htr
                  obtain ⟨m, rfl⟩ := hasTy_int hTv
                  obtain ⟨_, w, hw, hrep⟩ := hl.2 i _ hsv
                  have hout := cmpArm_step S host ar callee op.flip (flip_isArith hA) kk i wl st
                    m w out hband hw hrep hrun
                  subst hout
                  refine Or.inl ⟨.b (cmpDen op kk m), ?_, by simp [HasTy], res_ok ?_ hl⟩
                  · simp [eval, hsv, intBin_cmp hA]
                  · simp [SRepr, cmpDen_flip]
              | none =>
                  simp only [hsr, hCarrier, eraseL_append, List.append_assoc] at hrun
                  obtain ⟨o1, h1, hseq⟩ := run_split hrun
                  rcases agreement r Γ env false .int wl st o1 htr henv hl h1 with
                    ⟨sv1, hev1, hT1, hres1⟩ | hE
                  rotate_left
                  · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                      (fun x hx => by simp [escv, eval, hx]) (fun R hR => by simp [bareTries, hR]))
                  obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
                  obtain ⟨m, rfl⟩ := hasTy_int hT1
                  simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append,
                    wRunF] at hseq
                  have hget : (wl1.set X.cmp w1)[X.cmp]? = some w1 := stash_read rfl hseq
                  have hout := cmpArm_step S host ar callee op.flip (flip_isArith hA) kk X.cmp
                    (wl1.set X.cmp w1) st m w1 out hband hget hw1 hseq
                  subst hout
                  refine Or.inl ⟨.b (cmpDen op kk m), ?_, by simp [HasTy],
                    res_ok ?_ (lrel_set_free w1 hl1 hl1.1.1)⟩
                  · simp [eval, hev1, intBin_cmp hA]
                  · simp [SRepr, cmpDen_flip]
          | none =>
              cases hrk : litInt? r with
              | some kk =>
                  have hr0 := litInt?_some hrk
                  subst hr0
                  have hband := (tyOf_litInt_inv htr).1
                  rw [hlk] at hrun
                  simp only [litInt?] at hrun
                  cases hsl : slot? l with
                  | some i =>
                      have hl0 := slot?_some hsl
                      subst hl0
                      simp only [slot?, hCarrier] at hrun
                      simp only [tyOf] at htl
                      obtain ⟨sv, hsv, hTv⟩ := envTy_get henv htl
                      obtain ⟨m, rfl⟩ := hasTy_int hTv
                      obtain ⟨_, w, hw, hrep⟩ := hl.2 i _ hsv
                      have hout := cmpArm_step S host ar callee op hA kk i wl st m w out hband hw
                        hrep hrun
                      subst hout
                      refine Or.inl ⟨.b (cmpDen op m kk), ?_, by simp [HasTy], res_ok ?_ hl⟩
                      · simp [eval, hsv, intBin_cmp hA]
                      · simp [SRepr]
                  | none =>
                      simp only [hsl, hCarrier, eraseL_append, List.append_assoc] at hrun
                      obtain ⟨o1, h1, hseq⟩ := run_split hrun
                      rcases agreement l Γ env false .int wl st o1 htl henv hl h1 with
                        ⟨sv1, hev1, hT1, hres1⟩ | hE
                      rotate_left
                      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                          (fun x hx => by simp [escv, eval, hx]) (fun R hR => by simp [bareTries, hR]))
                      obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
                      obtain ⟨m, rfl⟩ := hasTy_int hT1
                      simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append,
                        wRunF] at hseq
                      have hget : (wl1.set X.cmp w1)[X.cmp]? = some w1 := stash_read rfl hseq
                      have hout := cmpArm_step S host ar callee op hA kk X.cmp (wl1.set X.cmp w1) st m w1
                        out hband hget hw1 hseq
                      subst hout
                      refine Or.inl ⟨.b (cmpDen op m kk), ?_, by simp [HasTy],
                        res_ok ?_ (lrel_set_free w1 hl1 hl1.1.1)⟩
                      · simp [eval, hev1, intBin_cmp hA]
                      · simp [SRepr]
              | none =>
                  simp only [hlk, hrk, eraseL_append, eraseL_ops, List.append_assoc] at hrun
                  obtain ⟨o1, h1, hseq⟩ := run_split hrun
                  rcases agreement l Γ env false .int wl st o1 htl henv hl h1 with
                    ⟨sva, heva, hTa, hresa⟩ | hE
                  rotate_left
                  · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                      (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
                  obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
                  simp only [seqOut] at hseq
                  obtain ⟨o2, h2, hseq2⟩ := run_split hseq
                  rcases agreement r Γ env false .int wl1 (wa :: st) o2 htr henv hl1 h2 with
                    ⟨svb, hevb, hTb, hresb⟩ | hE
                  rotate_left
                  · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, heva, h])
                      (fun x hx => by simp [escv, escv_none_of_eval heva, heva, hx])
                      (fun R hR => by simp [bareTries, hR]))
                  obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
                  simp only [seqOut] at hseq2
                  obtain ⟨x, rfl⟩ := hasTy_int hTa
                  obtain ⟨y, rfl⟩ := hasTy_int hTb
                  have hout := intCmpTail_step S box add sub mul cmp eq Ctr host ar callee M hCmp
                    hEq op hA x y wa wb hwa hwb wl2 st out hseq2
                  subst hout
                  refine Or.inl ⟨.b (cmpDen op x y), ?_, by simp [HasTy], res_ok (by simp [SRepr]) hl2⟩
                  simp [eval, heva, hevb, intBin_cmp hA]
        · -- arithmetic
          simp only [hA, ↓reduceIte] at hT hrun
          subst hT
          simp only [eraseL_append, eraseL, eraseI, List.append_assoc] at hrun
          obtain ⟨o1, h1, hseq⟩ := run_split hrun
          rcases agreement l Γ env false .int wl st o1 htl henv hl h1 with
            ⟨sva, heva, hTa, hresa⟩ | hE
          rotate_left
          · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
              (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
          obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
          simp only [seqOut] at hseq
          obtain ⟨o2, h2, hseq2⟩ := run_split hseq
          rcases agreement r Γ env false .int wl1 (wa :: st) o2 htr henv hl1 h2 with
            ⟨svb, hevb, hTb, hresb⟩ | hE
          rotate_left
          · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, heva, h])
              (fun x hx => by simp [escv, escv_none_of_eval heva, heva, hx])
              (fun R hR => by simp [bareTries, hR]))
          obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
          simp only [seqOut] at hseq2
          obtain ⟨x, rfl⟩ := hasTy_int hTa
          obtain ⟨y, rfl⟩ := hasTy_int hTb
          obtain ⟨w, rfl, hw, hTw⟩ := arith_step S box add sub mul cmp eq Ctr host ar callee M
            hAdd hSub hMul op hA x y wa wb hwa hwb wl2 st out hseq2
          exact Or.inl ⟨intBin op x y, by simp [eval, heva, hevb], hTw, res_ok hw hl2⟩
      · -- Bool operands
        simp only [lowerW, lowerB, htl, eraseL_append, eraseL, eraseI, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement l Γ env false .bool wl st o1 htl henv hl h1 with
          ⟨sva, heva, hTa, hresa⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
        simp only [seqOut] at hseq
        obtain ⟨o2, h2, hseq2⟩ := run_split hseq
        rcases agreement r Γ env false .bool wl1 (wa :: st) o2 htr henv hl1 h2 with
          ⟨svb, hevb, hTb, hresb⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, heva, h])
            (fun x hx => by simp [escv, escv_none_of_eval heva, heva, hx])
            (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
        simp only [seqOut] at hseq2
        obtain ⟨x, rfl⟩ := hasTy_bool hTa
        obtain ⟨y, rfl⟩ := hasTy_bool hTb
        have hwa' := srepr_b hwa
        have hwb' := srepr_b hwb
        subst hwa' hwb'
        obtain ⟨v, hbb, rfl⟩ := boolCmp_step host ar callee op hop x y wl2 st out hseq2
        exact Or.inl ⟨.b v, by simp [eval, heva, hevb, hbb], by simp [HasTy],
          res_ok (by simp [SRepr]) hl2⟩
      · -- Float operands: one `f64` comparison
        simp only [lowerW, lowerB, htl, eraseL_append, eraseL, eraseI, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement l Γ env false .float wl st o1 htl henv hl h1 with
          ⟨sva, heva, hTa, hresa⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
        simp only [seqOut] at hseq
        obtain ⟨o2, h2, hseq2⟩ := run_split hseq
        rcases agreement r Γ env false .float wl1 (wa :: st) o2 htr henv hl1 h2 with
          ⟨svb, hevb, hTb, hresb⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, heva, h])
            (fun x hx => by simp [escv, escv_none_of_eval heva, heva, hx])
            (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
        simp only [seqOut] at hseq2
        obtain ⟨x, rfl⟩ := hasTy_float hTa
        obtain ⟨y, rfl⟩ := hasTy_float hTb
        simp only [SRepr] at hwa hwb
        subst hwa hwb
        obtain ⟨v, hfb, rfl⟩ := floatCmp_step host ar callee op hop x y wl2 st out hseq2
        exact Or.inl ⟨.b v, by simp [eval, heva, hevb, hfb], by simp [HasTy],
          res_ok (by simp [SRepr]) hl2⟩
      · -- String operands: concatenation, or byte equality
        simp only [lowerW, lowerB, htl, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement l Γ env false .string wl st o1 htl henv hl h1 with
          ⟨sva, heva, hTa, hresa⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
        simp only [seqOut] at hseq
        obtain ⟨o2, h2, hseq2⟩ := run_split hseq
        rcases agreement r Γ env false .string wl1 (wa :: st) o2 htr henv hl1 h2 with
          ⟨svb, hevb, hTb, hresb⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, heva, h])
            (fun x hx => by simp [escv, escv_none_of_eval heva, heva, hx])
            (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
        simp only [seqOut] at hseq2
        obtain ⟨x, rfl⟩ := hasTy_string hTa
        obtain ⟨y, rfl⟩ := hasTy_string hTb
        simp only [SRepr] at hwa hwb
        subst hwa hwb
        rcases hsop with ⟨rfl, rfl⟩ | ⟨hs, hne, rfl⟩
        · have hout := concat_run R (svs := [.s x, .s y]) (ws := [strW M x, strW M y])
            (bs := x ++ y) ⟨rfl, rfl, trivial⟩ (by simp [strCat]) wl2 st out
            (by simpa [strOpTail] using hseq2)
          subst hout
          exact Or.inl ⟨.s (x ++ y), by simp [eval, heva, hevb, strBin], by simp [HasTy],
            res_ok (by simp [SRepr]) hl2⟩
        · obtain ⟨v, hsb, rfl⟩ := streq_step R op hs hne x y wl2 st out hseq2
          exact Or.inl ⟨.b v, by simp [eval, heva, hevb, hsb], by simp [HasTy],
            res_ok (by simp [SRepr]) hl2⟩
  | .neg e, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨hte, rfl⟩ := tyOf_neg_inv hty
      simp only [lowerW, lowerB, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement e Γ env false .int wl st o1 hte henv hl h1 with
        ⟨sv1, hev1, hT1, hres1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
      obtain ⟨x, rfl⟩ := hasTy_int hT1
      simp only [seqOut, eraseL, eraseI] at hseq
      cases hr : neg [w1] with
      | none => simp [wRunF, hNeg, popArgs_one, hr] at hseq
      | some r =>
          simp [wRunF, hNeg, popArgs_one, hr] at hseq
          subst hseq
          have hw1' : CanonRepr S x w1 := by simpa [SRepr] using hw1
          refine Or.inl ⟨.i (-x), by simp [eval, hev1], by simp [HasTy], res_ok ?_ hl1⟩
          simp only [SRepr]
          exact hNegC x w1 r hw1' hr
  | .ifThenElse c t e, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨htc, htt, hte⟩ := tyOf_ite_inv hty
      simp only [lowerW, lowerB, eraseL_append, eraseL, eraseI] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement c Γ env false .bool wl st o1 htc henv hl h1 with
        ⟨svc, hevc, hTc, hresc⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      obtain ⟨wl1, wc, rfl, hwc, hl1⟩ := res_false hresc
      obtain ⟨v, rfl⟩ := hasTy_bool hTc
      have hwc' := srepr_b hwc
      subst hwc'
      cases v with
      | false =>
          simp only [seqOut, b32, Bool.false_eq_true, ↓reduceIte] at hseq
          rw_if at hseq
          simp only [↓reduceIte] at hseq
          rcases agreement e Γ env tail T wl1 st out hte henv hl1 hseq with
            ⟨sv, hev, hT, hres⟩ | hE
          · exact Or.inl ⟨sv, by simp [eval, hevc, hev], hT, hres⟩
          · exact Or.inr (esc_lift hE (fun h => by simp [eval, hevc, h])
              (fun x hx => by simp [escv, escv_none_of_eval hevc, hevc, hx])
              (fun R hR => by simp [bareTries, hR]))
      | true =>
          simp only [seqOut, b32, ↓reduceIte] at hseq
          rw_if at hseq
          simp only [Int.reduceEq, ↓reduceIte] at hseq
          rcases agreement t Γ env tail T wl1 st out htt henv hl1 hseq with
            ⟨sv, hev, hT, hres⟩ | hE
          · exact Or.inl ⟨sv, by simp [eval, hevc, hev], hT, hres⟩
          · exact Or.inr (esc_lift hE (fun h => by simp [eval, hevc, h])
              (fun x hx => by simp [escv, escv_none_of_eval hevc, hevc, hx])
              (fun R hR => by simp [bareTries, hR]))
  | .recordCreate tid fs, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨fts, hR, hts, h2, rfl⟩ := tyOf_rec_inv hty
      by_cases hwd : M.isWord tid = true
      · -- a word record: the checked conversion of its boxed Int
        rw [isWord_fields hwd] at hR
        cases hR
        simp only [lowerW, lowerB, hwd, ↓reduceIte, eraseL_append] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreementArgs fs Γ env [.int] wl st o1 hts henv hl h1 with
          ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨a, svs1, rfl, ha, hT1⟩ := hasTyL_cons_inv hTs
        have := hasTyL_nil_inv hT1; subst this
        obtain ⟨wa, ws1, rfl, hwa, hr1⟩ := sreprL_cons_inv hrep
        have := sreprL_nil_inv hr1; subst this
        obtain ⟨x, rfl⟩ := hasTy_int ha
        obtain ⟨g, hg, hgs⟩ := R.toI64Chk
        simp only [seqOut, eraseL, eraseI, List.reverse_cons, List.reverse_nil,
          List.nil_append, List.cons_append] at hseq
        cases hq : g [wa] with
        | none => simp [wRunF, hg, popArgs_one, hq] at hseq
        | some r =>
            simp [wRunF, hg, popArgs_one, hq] at hseq
            subst hseq
            obtain ⟨rfl, hlo, hhi⟩ := hgs x wa r (by simpa [SRepr] using hwa) hq
            refine Or.inl ⟨.record tid [.i x], by simp [eval, hevs], ?_, res_ok ?_ hl1⟩
            · simp [HasTy, HasTyL, isWord_fields hwd]
            · exact (srepr_word hwd _ _).mpr ⟨x, rfl, rfl, hlo, hhi⟩
      replace h2 : 2 ≤ fts.length := h2.resolve_right hwd
      simp only [lowerW, lowerB, hwd, Bool.false_eq_true, ↓reduceIte, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreementArgs fs Γ env fts wl st o1 hts henv hl h1 with
        ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      have hlen : fs.length = ws.length := by
        rw [← tysOf_length hts, ← hasTyL_length hTs, sreprL_length hrep]
      simp only [seqOut, eraseL, eraseI] at hseq
      simp only [hlen, wRunF, popArgs_rev, Option.some.injEq] at hseq
      subst hseq
      refine Or.inl ⟨.record tid svs, by simp [eval, hevs], ?_, res_ok ?_ hl1⟩
      · simp only [HasTy, true_and]
        exact ⟨fts, hR, hTs⟩
      · exact (srepr_record hR h2 _ _).mpr ⟨ws, rfl, hrep⟩
  | .project tid i base, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨htb, fts, hR, h2, hi⟩ := tyOf_proj_inv hty
      by_cases hwd : M.isWord tid = true
      · -- a word record: its `i64`, boxed
        rw [isWord_fields hwd] at hR
        cases hR
        obtain ⟨rfl, rfl⟩ : i = 0 ∧ T = .int := by
          rcases i with _ | i
          · simp at hi; exact ⟨rfl, hi.symm⟩
          · simp at hi
        simp only [lowerW, lowerB, hwd, ↓reduceIte, eraseL_append] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement base Γ env false (.record tid) wl st o1 htb henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        obtain ⟨fs, fts', rfl, _, _⟩ := hasTy_record hT1
        obtain ⟨x, rfl, rfl, hlo, hhi⟩ := (srepr_word hwd _ _).mp hw1
        simp only [seqOut, eraseL, eraseI] at hseq
        cases hq : box [.i64v x] with
        | none => simp [wRunF, hBox, popArgs_one, hq] at hseq
        | some r =>
            simp [wRunF, hBox, popArgs_one, hq] at hseq
            subst hseq
            exact Or.inl ⟨.i x, by simp [eval, hev1], by simp [HasTy],
              res_ok (by simp only [SRepr]; exact Ctr.hBox x r hlo hhi hq) hl1⟩
      replace h2 : 2 ≤ fts.length := h2.resolve_right hwd
      simp only [lowerW, lowerB, hwd, Bool.false_eq_true, ↓reduceIte, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement base Γ env false (.record tid) wl st o1 htb henv hl h1 with
        ⟨sv1, hev1, hT1, hres1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
      obtain ⟨fs, fts', rfl, hR', hfs⟩ := hasTy_record hT1
      rw [hR] at hR'
      cases hR'
      obtain ⟨sv, hsv, hTsv⟩ := hasTyL_get hfs hi
      obtain ⟨ws, rfl, hws⟩ := (srepr_record hR h2 _ _).mp hw1
      obtain ⟨w, hw, hwr⟩ := sreprL_get hws hsv
      simp only [seqOut, eraseL, eraseI] at hseq
      simp [wRunF, hw] at hseq
      subst hseq
      exact Or.inl ⟨sv, by simp [eval, hev1, hsv], hTsv, res_ok hwr hl1⟩

  | .call (.lazy _) [], hsz, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyOf] at hty
  | .call (.lazy _) [_], hsz, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyOf] at hty
  | .call (.lazy _) (_ :: _ :: _ :: _), hsz, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyOf] at hty
  | .call (.lazy lb) [o, d], hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      rcases tyOf_lazy_inv hty with ⟨hvg, hdg, to, td, hto, htd, hlz⟩ |
        ⟨v, i, t, hvg, hΓv, hΓi, htd, rfl⟩ | ⟨hvg, m, a, b, hdg, hta, htb, htd, rfl⟩
      · -- the boxed `withDefault`: the default runs only on the `None` / `Err` side
        cases lb with
        | optWithDefault =>
            obtain ⟨t, rfl⟩ : ∃ t, to = .option t := by
              cases to <;> simp [lazyTy] at hlz
              exact ⟨_, rfl⟩
            simp only [lazyTy] at hlz
            split at hlz
            · rename_i hc
              obtain ⟨htd', _⟩ := hc
              subst td
              simp only [Option.some.injEq] at hlz
              subst T
              simp only [lowerW, lowerB, hvg, hdg, hto, eraseL_append, List.append_assoc] at hrun
              obtain ⟨o1, h1, hseq⟩ := run_split hrun
              rcases agreement o Γ env false (.option t) wl st o1 hto henv hl h1 with
                ⟨sv1, hev1, hT1, hres1⟩ | hE
              rotate_left
              · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                  (fun x hx => by simp [escv, hx])
                  (fun R hR => by simp [bareTries, bareTriesL, hR]))
              obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
              simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
              rw [run_localSet] at hseq
              have hl2 := lrel_set_free w1 hl1 hl1.1.2.1
              have hss : (wl1.set X.subj w1)[X.subj]? = some w1 := stash_read rfl hseq
              rcases hasTy_option hT1 with rfl | ⟨x, rfl, hx⟩
              · simp only [SRepr] at hw1
                obtain ⟨dd, rfl⟩ := hw1
                rw [run_seq_eq (tagTest_run host ar callee _ _ 0 [dd] _ st hss)] at hseq
                simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte] at hseq
                rw_if at hseq
                simp only [Int.reduceEq, ↓reduceIte] at hseq
                rcases agreement d Γ env false t _ st out htd henv hl2 hseq with
                  ⟨sv, hev, hT, hres⟩ | hE
                · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, res_any_tail hres⟩
                · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
                    (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
                    (fun R hR => by simp [bareTries, bareTriesL, hR]))
              · simp only [SRepr] at hw1
                obtain ⟨xw, rfl, hxw⟩ := hw1
                rw [run_seq_eq (tagTest_run host ar callee _ _ 1 [xw] _ st hss)] at hseq
                simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte] at hseq
                rw_if at hseq
                simp [wRunF, hss] at hseq
                subst hseq
                exact Or.inl ⟨x, by simp [eval, hev1], hx, res_ok hxw hl2⟩
            · cases hlz
        | resWithDefault =>
            obtain ⟨t, e, rfl⟩ : ∃ t e, to = .result t e := by
              cases to <;> simp [lazyTy] at hlz
              exact ⟨_, _, rfl⟩
            simp only [lazyTy] at hlz
            split at hlz
            · rename_i hc
              obtain ⟨htd', _⟩ := hc
              subst td
              simp only [Option.some.injEq] at hlz
              subst T
              simp only [lowerW, lowerB, hvg, hdg, hto, eraseL_append, List.append_assoc] at hrun
              obtain ⟨o1, h1, hseq⟩ := run_split hrun
              rcases agreement o Γ env false (.result t e) wl st o1 hto henv hl h1 with
                ⟨sv1, hev1, hT1, hres1⟩ | hE
              rotate_left
              · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                  (fun x hx => by simp [escv, hx])
                  (fun R hR => by simp [bareTries, bareTriesL, hR]))
              obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
              simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
              rw [run_localSet] at hseq
              have hl2 := lrel_set_free w1 hl1 hl1.1.2.1
              have hss : (wl1.set X.subj w1)[X.subj]? = some w1 := stash_read rfl hseq
              rcases hasTy_result hT1 with ⟨x, rfl, hx⟩ | ⟨x, rfl, hx⟩
              · simp only [SRepr] at hw1
                obtain ⟨xw, dd, rfl, hxw⟩ := hw1
                rw [run_seq_eq (tagTest_run host ar callee _ _ 1 [xw, dd] _ st hss)] at hseq
                simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte] at hseq
                rw_if at hseq
                simp [wRunF, hss] at hseq
                subst hseq
                exact Or.inl ⟨x, by simp [eval, hev1], hx, res_ok hxw hl2⟩
              · simp only [SRepr] at hw1
                obtain ⟨dd, xw, rfl, hxw⟩ := hw1
                rw [run_seq_eq (tagTest_run host ar callee _ _ 0 [dd, xw] _ st hss)] at hseq
                simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte] at hseq
                rw_if at hseq
                simp only [Int.reduceEq, ↓reduceIte] at hseq
                rcases agreement d Γ env false t _ st out htd henv hl2 hseq with
                  ⟨sv, hev, hT, hres⟩ | hE
                · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, res_any_tail hres⟩
                · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
                    (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
                    (fun R hR => by simp [bareTries, bareTriesL, hR]))
            · cases hlz
      · -- `Option.withDefault(Vector.get(v, i), <literal>)`, fused
        obtain ⟨rfl, rfl, lit, rfl⟩ := vecGetOr?_some hvg
        obtain ⟨vv, hvv, hTv⟩ := envTy_get henv hΓv
        obtain ⟨iv, hiv, hTi⟩ := envTy_get henv hΓi
        obtain ⟨vs, rfl, hall⟩ := hasTy_vec hTv
        obtain ⟨n, rfl⟩ := hasTy_int hTi
        obtain ⟨_, wv, hwv, hrv⟩ := hl.2 v _ hvv
        obtain ⟨_, wi, hwi, hri⟩ := hl.2 i _ hiv
        simp only [lowerW, lowerB, hvg, hΓv] at hrun
        rcases vecGetOr_step R hwv hrv hwi hri (escFree_lowerB _ _ _ _ _) hrun with ⟨hin, x, wx, hx, hwx, rfl⟩ | ⟨hout, hd⟩
        · refine Or.inl ⟨x, ?_, hasTyAll_get hall hx, res_ok hwx hl⟩
          obtain ⟨hlt, hx'⟩ := List.getElem?_eq_some_iff.mp hx
          simp [eval, evalArgs, hvv, hiv, builtinEval, hin, List.getElem?_eq_getElem hlt, hx']
        · rcases agreement (.literal lit) Γ env false T wl st out htd henv hl hd with
            ⟨sv, hev, hT, hres⟩ | hE
          rotate_left
          · exact (esc_nil (by simpa only [bareTries] using hE)).elim
          refine Or.inl ⟨sv, ?_, hT, res_any_tail hres⟩
          simp [eval, evalArgs, hvv, hiv, builtinEval, hout, hev]
      · -- `Result.withDefault(Int.div/mod(a, b), k)`, fused: the three
        -- operands once each, then the zero test and `__aint_divmod`
        obtain ⟨rfl, rfl, k, rfl⟩ := divOr?_some hdg
        have hband : inI64Band k = true := by
          simp only [tyOf] at htd
          split at htd
          · assumption
          · cases htd
        have htail : ∀ ts, builtinB M X (if m then .intMod else .intDiv) ts = [] := by
          intro ts; cases m <;> rfl
        simp only [lowerW, lowerB, hvg, hdg, lowerArgsB, htail, eraseL_append, List.append_nil,
          List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement a Γ env false .int wl st o1 hta henv hl h1 with
          ⟨sva, heva, hTa, hresa⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, evalArgs, h])
            (fun x hx => by simp [escv, escvArgs, hx])
            (fun R hR => by simp [bareTries, bareTriesL, hR]))
        obtain ⟨wl1, wa, rfl, hwa, hl1⟩ := res_false hresa
        simp only [seqOut] at hseq
        obtain ⟨o2, h2, hseq2⟩ := run_split hseq
        rcases agreement b Γ env false .int wl1 (wa :: st) o2 htb henv hl1 h2 with
          ⟨svb, hevb, hTb, hresb⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq2 (fun h => by simp [eval, evalArgs, heva, h])
            (fun x hx => by simp [escv, escvArgs, escv_none_of_eval heva, heva, hx])
            (fun R hR => by simp [bareTries, bareTriesL, hR]))
        obtain ⟨wl2, wb, rfl, hwb, hl2⟩ := res_false hresb
        simp only [seqOut] at hseq2
        obtain ⟨o3, h3, hseq3⟩ := run_split hseq2
        rcases agreement (.literal (.int k)) Γ env false .int wl2
          (wb :: wa :: st) o3 htd henv hl2 h3 with ⟨svd, hevd, hTd, hresd⟩ | hE
        rotate_left
        · exact (esc_nil (by simpa only [bareTries] using hE)).elim
        obtain ⟨wl3, wd, rfl, hwd, hl3⟩ := res_false hresd
        simp only [seqOut] at hseq3
        obtain ⟨x, rfl⟩ := hasTy_int hTa
        obtain ⟨y, rfl⟩ := hasTy_int hTb
        simp only [eval, Option.some.injEq] at hevd
        subst hevd
        obtain ⟨w, rfl, hw⟩ := divOr_run hCarrier R ar callee X m x y k wa wb wd
          (by simpa [SRepr] using hwa) (by simpa [SRepr] using hwb)
          (by simpa [SRepr] using hwd) wl3 st out hseq3
        have hc := hl3.1.1
        have hl4 := lrel_set_free wa (lrel_set_free wb (lrel_set_free wd hl3
          (show X.n ≤ X.cmp + 3 by omega)) (show X.n ≤ X.cmp + 2 by omega))
          (show X.n ≤ X.cmp + 1 by omega)
        refine Or.inl ⟨if y = 0 then .i k else if m then .i (x % y) else .i (x / y), ?_, ?_,
          res_ok ?_ hl4⟩
        · by_cases hy : y = 0 <;> cases m <;>
            simp [eval, evalArgs, heva, hevb, builtinEval, hy]
        · by_cases hy : y = 0 <;> cases m <;> simp [HasTy, hy]
        · by_cases hy : y = 0 <;> cases m <;> simpa [SRepr, hy] using hw

  | .construct c ty args, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨ts, hts, hct⟩ := tyOf_construct_inv hty
      cases c with
      | user tid k =>
          cases ty with
          | int => simp [ctorTy] at hct
          | bool => simp [ctorTy] at hct
          | record _ => simp [ctorTy] at hct
          | option _ => simp [ctorTy] at hct
          | result _ _ => simp [ctorTy] at hct
          | eqref => simp [ctorTy] at hct
          | float => simp [ctorTy] at hct
          | string => simp [ctorTy] at hct
          | vec _ => simp [ctorTy] at hct
          | map _ _ => simp [ctorTy] at hct
          | list _ => simp [ctorTy] at hct
          | «opaque» _ => simp [ctorTy] at hct
          | bytes => simp [ctorTy] at hct
          | word => simp [ctorTy] at hct
          | sum tid' =>
          simp only [ctorTy] at hct
          split at hct
          · rename_i hc
            obtain ⟨htid, _, hcf⟩ := hc
            subst htid
            cases hct
            simp only [lowerW, lowerB, eraseL_append] at hrun
            obtain ⟨o1, h1, hseq⟩ := run_split hrun
            rcases agreementArgs args Γ env ts wl st o1 hts henv hl h1 with
              ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
            rotate_left
            · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
            have hlen : args.length = ws.length := by
              rw [← tysOf_length hts, ← hasTyL_length hTs, sreprL_length hrep]
            simp only [seqOut, eraseL, eraseI] at hseq
            simp only [hlen, wRunF, popArgs_rev, Option.some.injEq] at hseq
            subst hseq
            refine Or.inl ⟨.variant tid k svs, by simp [eval, hevs, ctorVal], ?_, res_ok ?_ hl1⟩
            · simp only [HasTy, true_and]
              exact ⟨ts, hcf, hTs⟩
            · simp only [SRepr]
              exact ⟨ws, rfl, hrep⟩
          · cases hct
      | some =>
          cases ty with
          | int => simp [ctorTy] at hct
          | bool => simp [ctorTy] at hct
          | record _ => simp [ctorTy] at hct
          | sum _ => simp [ctorTy] at hct
          | result _ _ => simp [ctorTy] at hct
          | eqref => simp [ctorTy] at hct
          | float => simp [ctorTy] at hct
          | string => simp [ctorTy] at hct
          | vec _ => simp [ctorTy] at hct
          | map _ _ => simp [ctorTy] at hct
          | list _ => simp [ctorTy] at hct
          | «opaque» _ => simp [ctorTy] at hct
          | bytes => simp [ctorTy] at hct
          | word => simp [ctorTy] at hct
          | option t =>
          simp only [ctorTy] at hct
          split at hct
          · rename_i hc
            obtain ⟨rfl, _⟩ := hc
            cases hct
            simp only [lowerW, lowerB, eraseL_append, List.append_assoc] at hrun
            simp only [eraseL, eraseI, List.cons_append, List.nil_append, wRunF] at hrun
            obtain ⟨o1, h1, hseq⟩ := run_split hrun
            rcases agreementArgs args Γ env [t] wl (.i32v 1 :: st) o1 hts henv hl h1 with
              ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
            rotate_left
            · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
            obtain ⟨v, svs', rfl, hv, hTs'⟩ := hasTyL_cons_inv hTs
            have := hasTyL_nil_inv hTs'
            subst this
            obtain ⟨w, ws', rfl, hw, hrep'⟩ := sreprL_cons_inv hrep
            have := sreprL_nil_inv hrep'
            subst this
            simp [seqOut, wRunF, popArgs_two] at hseq
            subst hseq
            refine Or.inl ⟨.some t v, by simp [eval, hevs, ctorVal], by simp [HasTy, hv], res_ok ?_ hl1⟩
            simp only [SRepr]
            exact ⟨w, rfl, hw⟩
          · cases hct
      | none =>
          cases ty with
          | int => simp [ctorTy] at hct
          | bool => simp [ctorTy] at hct
          | record _ => simp [ctorTy] at hct
          | sum _ => simp [ctorTy] at hct
          | result _ _ => simp [ctorTy] at hct
          | eqref => simp [ctorTy] at hct
          | float => simp [ctorTy] at hct
          | string => simp [ctorTy] at hct
          | vec _ => simp [ctorTy] at hct
          | map _ _ => simp [ctorTy] at hct
          | list _ => simp [ctorTy] at hct
          | «opaque» _ => simp [ctorTy] at hct
          | bytes => simp [ctorTy] at hct
          | word => simp [ctorTy] at hct
          | option t =>
          simp only [ctorTy] at hct
          split at hct
          · rename_i hc
            obtain ⟨rfl, hdt⟩ := hc
            cases hct
            simp only [lowerW, lowerB, eraseL_append, List.append_assoc] at hrun
            simp only [eraseL, eraseI, List.cons_append, List.nil_append, wRunF] at hrun
            obtain ⟨dd, hdd⟩ := dflt_run host ar callee (M := M) t hdt wl (.i32v 0 :: st)
            rw [run_seq_eq hdd] at hrun
            obtain ⟨o1, h1, hseq⟩ := run_split hrun
            rcases agreementArgs args Γ env [] wl (dd :: .i32v 0 :: st) o1 hts henv hl h1 with
              ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
            rotate_left
            · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
            have := hasTyL_nil_inv hTs
            subst this
            have := sreprL_nil_inv hrep
            subst this
            simp [seqOut, eraseL, eraseI, wRunF, popArgs_two] at hseq
            subst hseq
            refine Or.inl ⟨.none t, by simp [eval, hevs, ctorVal], by simp [HasTy], res_ok ?_ hl1⟩
            simp only [SRepr]
            exact ⟨dd, rfl⟩
          · cases hct
      | ok =>
          cases ty with
          | int => simp [ctorTy] at hct
          | bool => simp [ctorTy] at hct
          | record _ => simp [ctorTy] at hct
          | sum _ => simp [ctorTy] at hct
          | option _ => simp [ctorTy] at hct
          | eqref => simp [ctorTy] at hct
          | float => simp [ctorTy] at hct
          | string => simp [ctorTy] at hct
          | vec _ => simp [ctorTy] at hct
          | map _ _ => simp [ctorTy] at hct
          | list _ => simp [ctorTy] at hct
          | «opaque» _ => simp [ctorTy] at hct
          | bytes => simp [ctorTy] at hct
          | word => simp [ctorTy] at hct
          | result t e =>
          simp only [ctorTy] at hct
          split at hct
          · rename_i hc
            obtain ⟨rfl, _, hde⟩ := hc
            cases hct
            simp only [lowerW, lowerB, eraseL_append, List.append_assoc] at hrun
            simp only [eraseL, eraseI, List.cons_append, List.nil_append, wRunF] at hrun
            obtain ⟨o1, h1, hseq⟩ := run_split hrun
            rcases agreementArgs args Γ env [t] wl (.i32v 1 :: st) o1 hts henv hl h1 with
              ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
            rotate_left
            · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
            obtain ⟨v, svs', rfl, hv, hTs'⟩ := hasTyL_cons_inv hTs
            have := hasTyL_nil_inv hTs'
            subst this
            obtain ⟨w, ws', rfl, hw, hrep'⟩ := sreprL_cons_inv hrep
            have := sreprL_nil_inv hrep'
            subst this
            simp only [seqOut, List.reverse_cons, List.reverse_nil, List.nil_append,
              List.cons_append] at hseq
            obtain ⟨dd, hdd⟩ := dflt_run host ar callee (M := M) e hde wl1 (w :: .i32v 1 :: st)
            rw [run_seq_eq hdd] at hseq
            simp [eraseL, eraseI, wRunF, popArgs_three] at hseq
            subst hseq
            refine Or.inl ⟨.ok t e v, by simp [eval, hevs, ctorVal], by simp [HasTy, hv],
              res_ok ?_ hl1⟩
            simp only [SRepr]
            exact ⟨w, dd, rfl, hw⟩
          · cases hct
      | err =>
          cases ty with
          | int => simp [ctorTy] at hct
          | bool => simp [ctorTy] at hct
          | record _ => simp [ctorTy] at hct
          | sum _ => simp [ctorTy] at hct
          | option _ => simp [ctorTy] at hct
          | eqref => simp [ctorTy] at hct
          | float => simp [ctorTy] at hct
          | string => simp [ctorTy] at hct
          | vec _ => simp [ctorTy] at hct
          | map _ _ => simp [ctorTy] at hct
          | list _ => simp [ctorTy] at hct
          | «opaque» _ => simp [ctorTy] at hct
          | bytes => simp [ctorTy] at hct
          | word => simp [ctorTy] at hct
          | result t e =>
          simp only [ctorTy] at hct
          split at hct
          · rename_i hc
            obtain ⟨rfl, hdt, _⟩ := hc
            cases hct
            simp only [lowerW, lowerB, eraseL_append, List.append_assoc] at hrun
            simp only [eraseL, eraseI, List.cons_append, List.nil_append, wRunF] at hrun
            obtain ⟨dd, hdd⟩ := dflt_run host ar callee (M := M) t hdt wl (.i32v 0 :: st)
            rw [run_seq_eq hdd] at hrun
            obtain ⟨o1, h1, hseq⟩ := run_split hrun
            rcases agreementArgs args Γ env [e] wl (dd :: .i32v 0 :: st) o1 hts henv hl h1 with
              ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
            rotate_left
            · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
                (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
            obtain ⟨v, svs', rfl, hv, hTs'⟩ := hasTyL_cons_inv hTs
            have := hasTyL_nil_inv hTs'
            subst this
            obtain ⟨w, ws', rfl, hw, hrep'⟩ := sreprL_cons_inv hrep
            have := sreprL_nil_inv hrep'
            subst this
            simp [seqOut, eraseL, eraseI, wRunF, popArgs_three] at hseq
            subst hseq
            refine Or.inl ⟨.err t e v, by simp [eval, hevs, ctorVal], by simp [HasTy, hv],
              res_ok ?_ hl1⟩
            simp only [SRepr]
            exact ⟨dd, w, rfl, hw⟩
          · cases hct
  | .match_ s arms, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨Ts, hts, hcases⟩ := tyOf_match_inv hty
      rcases hcases with ⟨rfl, hfl, hta⟩ | ⟨rfl, hta⟩ | ⟨t, rfl, hta⟩ | ⟨t, e, rfl, hta⟩ |
        ⟨tid, rfl, hok, hex, hlen2, hta⟩ | ⟨rfl, hta⟩ | ⟨tid, rfl, hta⟩ | ⟨t, rfl, hta⟩
      · -- Int literal cascade: the subject is re-run per arm
        simp only [lowerW, lowerB, hts] at hrun
        obtain ⟨ys, hys⟩ := lowerIntArms_firstLit M X Γ tail (lowerB M X Γ false s)
          (tyOf M X.n Γ tail (.match_ s arms)) hfl
        have hrun0 := hrun
        rw [hys, eraseL_append] at hrun0
        obtain ⟨o1, h1, hseq0⟩ := run_split hrun0
        rcases agreement s Γ env false .int wl st o1 hts henv hl h1 with ⟨sv1, hev1, hT1, _⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq0 (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨x, rfl⟩ := hasTy_int hT1
        have hsc : ∀ wl0 st0 out0, LRel S M X env wl0 →
            wRunF host ar callee (eraseL (lowerB M X Γ false s)) wl0 st0 = some out0 →
            ∃ wl1 w, out0 = .ok wl1 (w :: st0) ∧ CanonRepr S x w ∧
              LRel S M X env wl1 := by
          intro wl0 st0 out0 hl0 hr0
          rcases agreement s Γ env false .int wl0 st0 out0 hts henv hl0 hr0 with
            ⟨sv0, hev0, _, hres0⟩ | hE
          rotate_left
          · exact (esc_some hE hev1).elim
          rw [hev1] at hev0
          cases hev0
          obtain ⟨wl1, w, rfl, hw, hl1⟩ := res_false hres0
          exact ⟨wl1, w, rfl, by simpa [SRepr] using hw, hl1⟩
        rcases agreementIntArms arms Γ env tail T wl st out (lowerB M X Γ false s) _ x hsc (escFree_lowerB M X Γ false s) hta henv hl
            hrun with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- Bool: one `if` on the subject
        simp only [lowerW, lowerB, hts, eraseL_append] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false .bool wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        obtain ⟨x, rfl⟩ := hasTy_bool hT1
        have hw1' := srepr_b hw1
        subst hw1'
        simp only [seqOut] at hseq
        rcases agreementBoolArms arms Γ env tail T wl1 st out _ x hta henv hl1 hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- Option: stash, tag test, payload binder
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false (.option t) wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hss : (wl1.set X.subj w1)[X.subj]? = some w1 := by
          obtain ⟨ys, hys⟩ := lowerOptArms_head (bt := tyOf M X.n Γ tail (.match_ s arms)) hta
          exact stash_read hys hseq
        rcases agreementOptArms arms Γ env tail T (wl1.set X.subj w1) st out _ t sv1 w1 hss hw1 hT1
            hta henv (lrel_set_free w1 hl1 hl1.1.2.1) hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- Result: stash, tag test, payload binders
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false (.result t e) wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hss : (wl1.set X.subj w1)[X.subj]? = some w1 := by
          obtain ⟨ys, hys⟩ := lowerResArms_head (bt := tyOf M X.n Γ tail (.match_ s arms)) hta
          exact stash_read hys hseq
        rcases agreementResArms arms Γ env tail T (wl1.set X.subj w1) st out _ t e sv1 w1 hss hw1 hT1
            hta henv (lrel_set_free w1 hl1 hl1.1.2.1) hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- user variant: stash, `ref.test` cascade
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false (.sum tid) wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        obtain ⟨cv, fs, fts, rfl, hcf, hfs⟩ := hasTy_sum hT1
        simp only [SRepr] at hw1
        obtain ⟨ws, rfl, hws⟩ := hw1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hss : (wl1.set X.subj (.structv (M.ctorStruct tid cv) ws))[X.subj]? =
            some (.structv (M.ctorStruct tid cv) ws) := by
          obtain ⟨ys, hys⟩ :=
            lowerVarArms_head (bt := tyOf M X.n Γ tail (.match_ s arms)) hta hlen2
          exact stash_read hys hseq
        rcases agreementVarArms arms Γ env tail T _ st out _ tid cv fs ws fts hss hws hcf hfs
            (varExhaustive_covers hex hcf)
            (fun c fc hc heq => sumOk_inj hok hc hcf heq) hta henv
            (lrel_set_free _ hl1 hl1.1.2.1) hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- String: stash, literal cascade through `__wasmgc_string_eq`
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false .string wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        obtain ⟨x, rfl⟩ := hasTy_string hT1
        simp only [SRepr] at hw1
        subst hw1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hss : (∃ k b r, arms = .cons (.litStr k) b r) →
            (wl1.set X.subj (strW M x))[X.subj]? = some (strW M x) := by
          rintro ⟨k, b, r, rfl⟩
          obtain ⟨ys, hys⟩ := lowerStrArms_head M X Γ tail (tyOf M X.n Γ tail (.match_ s
            (.cons (.litStr k) b r))) k b r
          exact stash_read hys hseq
        rcases agreementStrArms arms Γ env tail T _ st out _ x hss hta henv
            (lrel_set_free _ hl1 hl1.1.2.1) hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- tuple destructure: stash, bind the components
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false (.record tid) wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        obtain ⟨fs, fts, rfl, hR, hfs⟩ := hasTy_record hT1
        obtain ⟨bs, b, h2, hany, harms⟩ := tyTupArms_shape hR hta
        obtain ⟨ws, rfl, hws⟩ := (srepr_record hR h2 _ _).mp hw1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hss : (wl1.set X.subj (.structv (M.structOf tid) ws))[X.subj]? =
            some (.structv (M.structOf tid) ws) := by
          obtain ⟨ys, hys⟩ := lowerTupArms_head (M := M) (X := X) (Γ := Γ) (tail := tail)
            (tid := tid) hany harms
          exact stash_read hys hseq
        rcases agreementTupArms arms Γ env tail T _ st out tid fs ws fts hss hws hR hfs hta henv
            (lrel_set_free _ hl1 hl1.1.2.1) hseq with ⟨sv, hev, hT, hres⟩ | hE
        · exact Or.inl ⟨sv, by simp [eval, hev1, hev], hT, hres⟩
        · exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, h])
            (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hx])
            (fun R hR => by simp [bareTries, hR]))
      · -- List: stash, `ref.is_null`, then the head and tail binders
        obtain ⟨p1, b1, p2, b2, swap, hd, tl, Γc, rfl, hpk, hbt, hte, htc⟩ :=
          tyListArms_shape hta
        simp only [lowerW, lowerB, hts, eraseL_append, List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreement s Γ env false (.list t) wl st o1 hts henv hl h1 with
          ⟨sv1, hev1, hT1, hres1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
        simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
        rw [run_localSet] at hseq
        have hl2 := lrel_set_free (X := X) w1 hl1 hl1.1.2.1
        cases swap with
        | false =>
            simp only [Bool.false_eq_true, ↓reduceIte] at hte htc
            simp only [lowerListArms, hpk, hbt, Option.getD_some, eraseL, eraseI] at hseq
            have hss := stash_read rfl hseq
            rcases hasTy_list hT1 with rfl | ⟨x, r, rfl, hx, hr⟩
            · simp only [SRepr] at hw1
              subst hw1
              rw [run_nullTest_null host ar callee _ _ _ _ hss] at hseq
              simp only [b32, ↓reduceIte] at hseq
              rw_if at hseq
              simp only [Int.reduceEq, ↓reduceIte] at hseq
              rcases agreement b1 Γ env tail T _ st out hte henv hl2 hseq with ⟨sv, hev, hT, hres⟩ | hE
              · refine Or.inl ⟨sv, ?_, hT, hres⟩
                have hA := evalList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte] at hA
                simp [eval, hev1, hA, hev]
              · have hA := evalList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte] at hA
                have hB := escvList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte] at hB
                exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, hA, h])
                  (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hB, hx])
                  (fun R hR => by simp [bareTries, bareTriesA, hR]))
            · simp only [SRepr] at hw1
              obtain ⟨xw, rw', rfl, hxw, hrw⟩ := hw1
              rw [run_nullTest_struct host ar callee _ _ _ _ _ _ hss] at hseq
              simp only [b32, ↓reduceIte] at hseq
              rw_if at hseq
              simp only [↓reduceIte, eraseL_append] at hseq
              obtain ⟨env', wl', hbv, henv', hl', _, hrun', hres'⟩ :=
                extract_run host ar callee X.subj (M.listStruct t) [xw, rw'] [hd, tl] 0 [x, r]
                  [t, .list t] [xw, rw'] env Γ Γc _ st hl1.1.2.1 hss
                  (fun j y hy => by simpa using hy) ⟨hx, hr, trivial⟩ ⟨hxw, hrw, trivial⟩ hbt
                  henv hl2
              rw [run_seq_eq hrun'] at hseq
              rcases agreement b2 Γc env' tail T wl' st out htc henv' hl' hseq with ⟨sv, hev, hT, hres⟩ | hE
              · refine Or.inl ⟨sv, ?_, hT, hres' _ _ _ _ hres⟩
                have hA := evalList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte, hbv] at hA
                simp [eval, hev1, hA, hev]
              · have hA := evalList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte, hbv] at hA
                have hB := escvList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [Bool.false_eq_true, ↓reduceIte, hbv] at hB
                exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, hA, h])
                  (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hB, hx])
                  (fun R hR => by simp [bareTries, bareTriesA, hR]))
        | true =>
            simp only [↓reduceIte] at hte htc
            simp only [lowerListArms, hpk, hbt, Option.getD_some, eraseL, eraseI] at hseq
            have hss := stash_read rfl hseq
            rcases hasTy_list hT1 with rfl | ⟨x, r, rfl, hx, hr⟩
            · simp only [SRepr] at hw1
              subst hw1
              rw [run_nullTest_null host ar callee _ _ _ _ hss] at hseq
              simp only [b32, ↓reduceIte] at hseq
              rw_if at hseq
              simp only [Int.reduceEq, ↓reduceIte] at hseq
              rcases agreement b2 Γ env tail T _ st out hte henv hl2 hseq with ⟨sv, hev, hT, hres⟩ | hE
              · refine Or.inl ⟨sv, ?_, hT, hres⟩
                have hA := evalList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [↓reduceIte] at hA
                simp [eval, hev1, hA, hev]
              · have hA := evalList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [↓reduceIte] at hA
                have hB := escvList_nil (b1 := b1) (b2 := b2) (t := t) F env hpk
                simp only [↓reduceIte] at hB
                exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, hA, h])
                  (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hB, hx])
                  (fun R hR => by simp [bareTries, bareTriesA, hR]))
            · simp only [SRepr] at hw1
              obtain ⟨xw, rw', rfl, hxw, hrw⟩ := hw1
              rw [run_nullTest_struct host ar callee _ _ _ _ _ _ hss] at hseq
              simp only [b32, ↓reduceIte] at hseq
              rw_if at hseq
              simp only [↓reduceIte, eraseL_append] at hseq
              obtain ⟨env', wl', hbv, henv', hl', _, hrun', hres'⟩ :=
                extract_run host ar callee X.subj (M.listStruct t) [xw, rw'] [hd, tl] 0 [x, r]
                  [t, .list t] [xw, rw'] env Γ Γc _ st hl1.1.2.1 hss
                  (fun j y hy => by simpa using hy) ⟨hx, hr, trivial⟩ ⟨hxw, hrw, trivial⟩ hbt
                  henv hl2
              rw [run_seq_eq hrun'] at hseq
              rcases agreement b1 Γc env' tail T wl' st out htc henv' hl' hseq with ⟨sv, hev, hT, hres⟩ | hE
              · refine Or.inl ⟨sv, ?_, hT, hres' _ _ _ _ hres⟩
                have hA := evalList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [↓reduceIte, hbv] at hA
                simp [eval, hev1, hA, hev]
              · have hA := evalList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [↓reduceIte, hbv] at hA
                have hB := escvList_cons (b1 := b1) (b2 := b2) (x := x) (r := r) (t := t) F env hpk
                simp only [↓reduceIte, hbv] at hB
                exact Or.inr (esc_lift hE (fun h => by simp [eval, hev1, hA, h])
                  (fun x hx => by simp [escv, escv_none_of_eval hev1, hev1, hB, hx])
                  (fun R hR => by simp [bareTries, bareTriesA, hR]))
  | .interp parts, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨ts, hts, hall, rfl⟩ := tyOf_interp_inv hty
      simp only [lowerW, lowerB, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreementArgs parts Γ env ts wl st o1 hts henv hl h1 with
        ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R hR => by simp [bareTries, hR]))
      obtain ⟨bs, hbs⟩ := strCat_of_allStr hTs hall
      have hlen : parts.length = ws.length := by
        rw [← tysOf_length hts, ← hasTyL_length hTs, sreprL_length hrep]
      simp only [seqOut, hlen] at hseq
      have hout := concat_run R hrep hbs wl1 st out hseq
      subst hout
      exact Or.inl ⟨.s bs, by simp [eval, hevs, hbs], by simp [HasTy], res_ok (by simp [SRepr]) hl1⟩
  | .list t items, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨rfl, hcase⟩ := tyOf_list_inv hty
      rcases hcase with rfl | ⟨f, ts, hne, hf, hsig, hts, hall⟩
      · simp [lowerW, lowerB, eraseL, eraseI, wRunF] at hrun
        subst hrun
        exact Or.inl ⟨.nil t, by simp [eval], by simp [HasTy], res_ok (by simp [SRepr]) hl⟩
      · simp only [lowerW, lowerB, hne, hf, Bool.false_eq_true, ↓reduceIte, eraseL_append,
          List.append_assoc] at hrun
        obtain ⟨o1, h1, hseq⟩ := run_split hrun
        rcases agreementArgs items Γ env ts wl st o1 hts henv hl h1 with
          ⟨svs, ws, wl1, rfl, hevs, hTs, hrep, hl1⟩ | hE
        rotate_left
        · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, hne, h])
            (fun x hx => by simp [escv, hx]) (fun R hR => by simp [bareTries, hR]))
        have hlen : items.length = svs.reverse.length := by
          rw [List.length_reverse, hasTyL_length hTs, tysOf_length hts]
        simp only [seqOut, eraseL, eraseI, eraseL_replicate, List.cons_append,
          List.nil_append, wRunF, hlen] at hseq
        obtain ⟨w, rfl, hw, hT⟩ := consCalls_run (hCallees f (consSig t) hsig)
          (hConsF t f hf) svs.reverse ws.reverse (.nil t) .null wl1 st out
          (sreprL_reverse hrep) (fun v hv => hasTyL_mem hTs hall v (List.mem_reverse.mp hv))
          (by simp [SRepr]) (by simp [HasTy]) hseq
        refine Or.inl ⟨consAll t svs, ?_, ?_, res_ok ?_ hl1⟩
        · simp [eval, hne, hevs]
        · rw [consAll_foldl]; exact hT
        · rw [consAll_foldl]; exact hw
  | .try_ e R, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨er, t', hte, rfl, hdt', hde⟩ := tyOf_try_inv hty
      simp only [lowerW, lowerB, hte, eraseL_append, List.append_assoc] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement e Γ env false (.result T er) wl st o1 hte henv hl h1 with
        ⟨sv1, hev1, hT1, hres1⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [eval, h]) (fun x hx => by simp [escv, hx])
          (fun R' hR => by simp [bareTries, hR]))
      obtain ⟨wl1, w1, rfl, hw1, hl1⟩ := res_false hres1
      simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
      rw [run_localSet] at hseq
      have hl2 := lrel_set_free w1 hl1 hl1.1.2.1
      have hss : (wl1.set X.subj w1)[X.subj]? = some w1 := stash_read rfl hseq
      simp only [tryB, eraseL_append, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
      rcases hasTy_result hT1 with ⟨x, rfl, hx⟩ | ⟨x, rfl, hx⟩
      · simp only [SRepr] at hw1
        obtain ⟨xw, dd, rfl, hxw⟩ := hw1
        rw [run_seq_eq (tagTest_run host ar callee _ _ 1 [xw, dd] _ st hss)] at hseq
        simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true,
          ↓reduceIte] at hseq
        rw_if at hseq
        simp [wRunF, hss] at hseq
        subst hseq
        exact Or.inl ⟨x, by simp [eval, hev1], hx, res_ok hxw hl2⟩
      · simp only [SRepr] at hw1
        obtain ⟨dd, xw, rfl, hxw⟩ := hw1
        rw [run_seq_eq (tagTest_run host ar callee _ _ 0 [dd, xw] _ st hss)] at hseq
        simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true,
          ↓reduceIte] at hseq
        rw_if at hseq
        simp only [Int.reduceEq, ↓reduceIte, wRunF] at hseq
        obtain ⟨d', hd'⟩ := dflt_run host ar callee (M := M) t' hdt'
          (wl1.set X.subj (.structv (M.resStruct T er) [.i32v 0, dd, xw])) (.i32v 0 :: st)
        rw [run_seq_eq hd'] at hseq
        simp [wRunF, hss, popArgs_three] at hseq
        subst hseq
        refine Or.inr ⟨by simp [eval, hev1], .err t' er x, ?_, ?_, .result t' er, ?_, ?_⟩
        · simp [escv, escv_none_of_eval hev1, hev1]
        · simp only [SRepr]
          exact ⟨d', xw, rfl, hxw⟩
        · simp [bareTries]
        · simp only [HasTy, true_and]
          exact hx
  | .scope e, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨rfl, hte, hall⟩ := tyOf_scope_inv hty
      simp only [lowerW, lowerB] at hrun
      rcases agreement e Γ env true T wl st out hte henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
      · exact Or.inl ⟨sv, by simp [eval, hev], hT, hres⟩
      · obtain ⟨w, rfl⟩ := esc_ret hE
        obtain ⟨hnone, x, hx, hw, R, hR, hxR⟩ := hE
        have hRT : R = T := hall R hR
        subst hRT
        exact Or.inl ⟨x, by simp [eval, hnone, hx], hxR, ⟨rfl, hw⟩⟩
  | .intWord t w, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      simp only [tyOf] at hty
      split at hty
      · rename_i hok
        cases hty
        simp only [lowerW, lowerB] at hrun
        obtain ⟨sv, hev, hTs, hres⟩ := word_step host ar callee S box add sub mul cmp eq Ctr
          hCarrier hBox hAdd hSub hMul hCmp hEq R.divmod F t w hok henv hl hrun
        exact Or.inl ⟨sv, hev, hTs, res_any_tail hres⟩
      · cases hty
  | .intCmp op a b w, hsz, Γ, env, tail, T, wl, st, out, hty, henv, hl, hrun => by
      simp only [tyOf] at hty
      split at hty
      · rename_i hok
        cases hty
        simp only [lowerW, lowerB] at hrun
        obtain ⟨sv, hev, hTs, hres⟩ := cmp_step host ar callee S box add sub mul cmp eq Ctr
          hCarrier hBox hAdd hSub hMul hCmp hEq R.divmod F op a b w hok henv hl hrun
        exact Or.inl ⟨sv, hev, hTs, res_any_tail hres⟩
      · cases hty

theorem agreementArgs_step :
    ∀ (es : List Expr) (hsz : sizeOf es < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (Ts : List Ty)
      (wl st : List WVal) (out : Out),
      tysOf M X.n Γ es = some Ts →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerArgsW M X Γ es) wl st = some out →
      (∃ svs ws wl', out = .ok wl' (ws.reverse ++ st) ∧
        evalArgs F env es = some svs ∧ HasTyL M svs Ts ∧
        SReprL S M svs ws ∧ LRel S M X env wl') ∨
        Esc S M (evalArgs F env es) (escvArgs F env es) (bareTriesL es) out
  | [], hsz, Γ, env, Ts, wl, st, out, hty, henv, hl, hrun => by
      simp only [tysOf, Option.some.injEq] at hty
      subst hty
      simp only [lowerArgsW, lowerArgsB, eraseL, wRunF, Option.some.injEq] at hrun
      subst hrun
      exact Or.inl ⟨[], [], wl, by simp, by simp [evalArgs], by simp [HasTyL], by simp [SReprL], hl⟩
  | e :: es, hsz, Γ, env, Ts, wl, st, out, hty, henv, hl, hrun => by
      obtain ⟨t, ts, hte, htes, rfl⟩ := tysOf_cons_inv hty
      simp only [lowerArgsW, lowerArgsB, eraseL_append] at hrun
      obtain ⟨o1, h1, hseq⟩ := run_split hrun
      rcases agreement e Γ env false t wl st o1 hte henv hl h1 with ⟨sv, hev, hT, hres⟩ | hE
      rotate_left
      · exact Or.inr (esc_up hE hseq (fun h => by simp [evalArgs, h])
          (fun x hx => by simp [escvArgs, hx]) (fun R hR => by simp [bareTriesL, hR]))
      obtain ⟨wl1, w, rfl, hw, hl1⟩ := res_false hres
      simp only [seqOut] at hseq
      rcases agreementArgs es Γ env ts wl1 (w :: st) out htes henv hl1 hseq with
        ⟨svs, ws, wl2, rfl, hevs, hTs, hrep, hl2⟩ | hE
      rotate_left
      · exact Or.inr (esc_lift hE (fun h => by simp [evalArgs, hev, h])
          (fun x hx => by simp [escvArgs, escv_none_of_eval hev, hev, hx])
          (fun R hR => by simp [bareTriesL, hR]))
      exact Or.inl ⟨sv :: svs, w :: ws, wl2, by simp, by simp [evalArgs, hev, hevs], ⟨hT, hTs⟩,
        ⟨hw, hrep⟩, hl2⟩

theorem agreementIntArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (sc : List BI) (bt : Option Ty) (x : Int),
      (∀ wl0 st0 out0, LRel S M X env wl0 →
        wRunF host ar callee (eraseL sc) wl0 st0 = some out0 →
        ∃ wl1 w, out0 = .ok wl1 (w :: st0) ∧ CanonRepr S x w ∧
          LRel S M X env wl1) →
      (∀ k, escFreeL k (eraseL sc) = true) →
      tyIntArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerIntArms M X Γ tail sc bt arms)) wl st = some out →
      (∃ sv, evalArms F env (.i x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.i x) arms) (escvArms F env (.i x) arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyIntArms] at hty
  | .cons p b rest, hsz, Γ, env, tail, T, wl, st, out, sc, bt, x, hsc, hesc, hty, henv, hl, hrun => by
      cases p with
      | litInt k =>
          simp only [tyIntArms] at hty
          by_cases hband : inI64Band k = true
          · simp only [hband, ↓reduceIte] at hty
            cases hb : tyOf M X.n Γ tail b with
            | none => simp [hb] at hty
            | some T1 =>
              cases hr : tyIntArms M X.n Γ tail rest with
              | none => simp [hb, hr] at hty
              | some T2 =>
                simp only [hb, hr] at hty
                by_cases hTT : T1 = T2
                · subst hTT
                  simp only [↓reduceIte, Option.some.injEq] at hty
                  subst hty
                  simp only [lowerIntArms, eraseL_append] at hrun
                  obtain ⟨o1, h1, hseq⟩ := run_split hrun
                  obtain ⟨wl1, w, rfl, hw, hl1⟩ := hsc wl st o1 hl h1
                  simp only [seqOut, eraseL, eraseI] at hseq
                  have hk : -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63 := by
                    simpa [inI64Band, Bool.and_eq_true, decide_eq_true_eq]
                      using hband
                  cases hbx : box [.i64v k] with
                  | none => simp [wRunF, hBox, popArgs_one, hbx] at hseq
                  | some wk =>
                      have hwk := Ctr.hBox k wk hk.1 hk.2 hbx
                      cases hq : eq [w, wk] with
                      | none => simp [wRunF, hBox, hEq, popArgs_one, popArgs_two, hbx, hq] at hseq
                      | some r =>
                          have hr' := Ctr.hEq x k w wk r hw.1 hwk.1 hw.2 hwk.2 hq
                          subst hr'
                          have hpre : wRunF host ar callee [.i64Const k, .call M.box, .call M.eq]
                              wl1 (w :: st) = some (.ok wl1 (.i32v (eqW x k) :: st)) := by
                            simp [wRunF, hBox, hEq, popArgs_one, popArgs_two, hbx, hq]
                          have hseq' := run_seq (xs := [.i64Const k, .call M.box, .call M.eq])
                            (ys := [.ifElse (eraseL (lowerB M X Γ tail b))
                              (eraseL (lowerIntArms M X Γ tail sc bt rest))]) hpre hseq
                          rw_if at hseq'
                          by_cases hxk : x = k
                          · subst hxk
                            simp only [eqW, ↓reduceIte, Int.reduceEq] at hseq'
                            rcases agreement b Γ env tail T1 wl1 st out hb henv hl1 hseq' with ⟨sv, hev, hT, hres⟩ | hE
                            · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                            · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                                (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                          · simp only [eqW, hxk, ↓reduceIte] at hseq'
                            rcases agreementIntArms rest Γ env tail T1 wl1 st out sc bt x hsc hesc hr henv
                                hl1 hseq' with ⟨sv, hev, hT, hres⟩ | hE
                            · exact Or.inl ⟨sv, by simp [evalArms, patMatch, hxk, hev], hT, hres⟩
                            · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, hxk, h])
                                (fun y hy => by simp [escvArms, patMatch, hxk, hy]) (fun R hR => by simp [bareTriesA, hR]))
                · simp [hTT] at hty
          · simp [hband] at hty
      | wild =>
          cases rest with
          | cons _ _ _ => simp [tyIntArms] at hty
          | nil =>
              simp only [tyIntArms] at hty
              simp only [lowerIntArms] at hrun
              rcases agreement b Γ env tail T wl st out hty henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
              · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
              · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                  (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
      | bind sl =>
          cases rest with
          | cons _ _ _ => simp [tyIntArms] at hty
          | nil =>
              simp only [tyIntArms] at hty
              split at hty
              · rename_i hc
                obtain ⟨hsn, hΓs, hns⟩ := hc
                simp only [lowerIntArms, eraseL_append, List.append_assoc] at hrun
                obtain ⟨o1, h1, hseq⟩ := run_split hrun
                obtain ⟨wl1, w, rfl, hw, hl1⟩ := hsc wl st o1 hl h1
                simp only [seqOut, eraseL, eraseI, List.cons_append, List.nil_append] at hseq
                rw [run_localSet] at hseq
                have henv' : EnvTy M (upd env sl (.i x)) (upd Γ sl .int) :=
                  envTy_upd henv (by simp [HasTy])
                have hl' := lrel_bind hl1 hsn (v := .i x) (by simpa [SRepr] using hw)
                rcases agreement b (upd Γ sl .int) (upd env sl (.i x)) tail T _ st out hty henv' hl'
                    hseq with ⟨sv, hev, hT, hres⟩ | hE
                · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hns, hev], hT, res_of_upd (envTy_free henv hΓs) hres⟩
                · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, hns, h])
                    (fun y hy => by simp [escvArms, patMatch, bindVals, hns, hy]) (fun R hR => by simp [bareTriesA, hR]))
              · cases hty
      | litBool _ => simp [tyIntArms] at hty
      | ctor _ _ => simp [tyIntArms] at hty
      | litStr _ => simp [tyIntArms] at hty
      | tuple _ => simp [tyIntArms] at hty
      | emptyList => simp [tyIntArms] at hty
      | cons _ _ => simp [tyIntArms] at hty

theorem agreementBoolArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : Bool),
      tyBoolArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerBoolArms M X Γ tail bt arms)) wl (b32 x :: st) =
        some out →
      (∃ sv, evalArms F env (.b x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.b x) arms) (escvArms F env (.b x) arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyBoolArms] at hty
  | .cons p _ .nil, hsz, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      cases p <;> simp [tyBoolArms] at hty
  | .cons p _ (.cons _ _ (.cons _ _ _)), hsz, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      cases p <;> simp [tyBoolArms] at hty
  | .cons p t (.cons p2 e .nil), hsz, Γ, env, tail, T, wl, st, out, bt, x, hty, henv, hl, hrun => by
      cases p with
      | litBool v =>
          simp only [tyBoolArms] at hty
          by_cases hp2 : p2 = .litBool (!v) ∨ p2 = .wild
          · simp only [hp2, ↓reduceIte] at hty
            cases hta : tyOf M X.n Γ tail t with
            | none => simp [hta] at hty
            | some a =>
              cases hte : tyOf M X.n Γ tail e with
              | none => simp [hta, hte] at hty
              | some c =>
                simp only [hta, hte] at hty
                by_cases hac : a = c
                · subst hac
                  simp only [↓reduceIte, Option.some.injEq] at hty
                  subst hty
                  simp only [b32] at hrun
                  rcases hp2 with rfl | rfl <;> cases v <;> cases x <;>
                    simp only [lowerBoolArms, Bool.false_eq_true, ↓reduceIte, eraseL, eraseI]
                      at hrun <;>
                    rw_if at hrun <;>
                    simp only [Int.reduceEq, ↓reduceIte] at hrun
                  · rcases agreement t Γ env tail a wl st out hta henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement e Γ env tail a wl st out hte henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement e Γ env tail a wl st out hte henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement t Γ env tail a wl st out hta henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement t Γ env tail a wl st out hta henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement e Γ env tail a wl st out hte henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement e Γ env tail a wl st out hte henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · rcases agreement t Γ env tail a wl st out hta henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                        (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                · simp [hac] at hty
          · simp [hp2] at hty
      | wild => simp [tyBoolArms] at hty
      | litInt _ => simp [tyBoolArms] at hty
      | bind _ => simp [tyBoolArms] at hty
      | ctor _ _ => simp [tyBoolArms] at hty
      | litStr _ => simp [tyBoolArms] at hty
      | tuple _ => simp [tyBoolArms] at hty
      | emptyList => simp [tyBoolArms] at hty
      | cons _ _ => simp [tyBoolArms] at hty

theorem agreementOptArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.option t) →
      tyOptArms M X.n Γ tail t arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerOptArms M X Γ tail bt t arms)) wl st = some out →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyOptArms] at hty
  | .cons _ _ .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyOptArms] at hty
  | .cons _ _ (.cons _ _ (.cons _ _ _)), hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _,
      _ => by simp [tyOptArms] at hty
  | .cons p1 b1 (.cons p2 b2 .nil), hsz, Γ, env, tail, T, wl, st, out, bt, t, sv, w, hss, hsw, hsT,
      hty, henv, hl, hrun => by
      simp only [tyOptArms] at hty
      cases hpk : optPick p1 p2 with
      | none => simp [hpk] at hty
      | some pr =>
          obtain ⟨swap, sb⟩ := pr
          simp only [hpk] at hty
          cases hbo : bindOne X.n Γ sb t with
          | none => simp [hbo] at hty
          | some Γs =>
              simp only [hbo] at hty
              -- the arm bodies: `bs` runs under the binder, `bn` without
              have key : ∀ (bs bn : Expr) (a : Ty),
                  (∀ env' wl', EnvTy M env' Γs → LRel S M X env' wl' →
                    wRunF host ar callee (eraseL (lowerB M X Γs tail bs)) wl' st = some out →
                    (∃ sv', eval F env' bs = some sv' ∧ HasTy M sv' a ∧
                      Res S M X tail env' st sv' out) ∨
                      Esc S M (eval F env' bs) (escv F env' bs) (bareTries bs) out) →
                  (wRunF host ar callee (eraseL (lowerB M X Γ tail bn)) wl st = some out →
                    (∃ sv', eval F env bn = some sv' ∧ HasTy M sv' a ∧
                      Res S M X tail env st sv' out) ∨
                      Esc S M (eval F env bn) (escv F env bn) (bareTries bn) out) →
                  (∀ env', eval F env' (if swap then b2 else b1) = eval F env' bs) →
                  (eval F env (if swap then b1 else b2) = eval F env bn) →
                  (∀ env', escv F env' (if swap then b2 else b1) = escv F env' bs) →
                  (escv F env (if swap then b1 else b2) = escv F env bn) →
                  (∀ R, R ∈ bareTries bs ∨ R ∈ bareTries bn →
                    R ∈ bareTriesA (.cons p1 b1 (.cons p2 b2 .nil))) →
                  wRunF host ar callee (eraseL (tagTestB X.subj (M.optStruct t) ++
                    [.ifElse bt (bindFieldB X.subj (M.optStruct t) 1 sb ++
                      lowerB M X Γs tail bs) (lowerB M X Γ tail bn)])) wl st = some out →
                  (∃ sv', evalArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)) = some sv' ∧
                    HasTy M sv' a ∧ Res S M X tail env st sv' out) ∨
                    Esc S M (evalArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)))
                      (escvArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)))
                      (bareTriesA (.cons p1 b1 (.cons p2 b2 .nil))) out := by
                intro bs bn a hAs hAn hbs hbn hbs' hbn' htys hr
                rw [eraseL_append] at hr
                rcases hasTy_option hsT with rfl | ⟨x, rfl, hx⟩
                · simp only [SRepr] at hsw
                  obtain ⟨dd, rfl⟩ := hsw
                  rw [run_seq_eq (tagTest_run host ar callee _ _ 0 [dd] _ st hss)] at hr
                  simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte, eraseL, eraseI] at hr
                  rw_if at hr
                  simp only [Int.reduceEq, ↓reduceIte] at hr
                  rcases hAn hr with ⟨sv', hev, hT, hres⟩ | hE
                  · exact Or.inl ⟨sv', by rw [evalOpt_none F env hpk, hbn]; exact hev, hT, hres⟩
                  · exact Or.inr (esc_lift hE
                      (fun h => by rw [evalOpt_none F env hpk, hbn]; exact h)
                      (fun y hy => by rw [escvOpt_none F env hpk, hbn']; exact hy)
                      (fun R hR => htys R (Or.inr hR)))
                · simp only [SRepr] at hsw
                  obtain ⟨xw, rfl, hxw⟩ := hsw
                  obtain ⟨env', wl', hbv, henv', hl', hbrun, hres'⟩ :=
                    bindOne_run host ar callee X.subj (M.optStruct t) 1 sb [.i32v 1, xw] x t xw
                      env Γ Γs wl st hl.1.2.1 hss (by simp) hx hxw hbo henv hl
                  rw [run_seq_eq (tagTest_run host ar callee _ _ 1 [xw] _ st hss)] at hr
                  simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte, eraseL, eraseI] at hr
                  rw_if at hr
                  simp only [Int.reduceEq, ↓reduceIte, eraseL_append] at hr
                  rw [run_seq_eq hbrun] at hr
                  rcases hAs env' wl' henv' hl' hr with ⟨sv', hev, hT, hres⟩ | hE
                  · refine Or.inl ⟨sv', ?_, hT, hres' _ _ _ _ hres⟩
                    simp only [evalOpt_some F env hpk, hbv, hbs]
                    exact hev
                  · exact Or.inr (esc_lift hE
                      (fun h => by simp only [evalOpt_some F env hpk, hbv, hbs]; exact h)
                      (fun y hy => by simp only [escvOpt_some F env hpk, hbv, hbs']; exact hy)
                      (fun R hR => htys R (Or.inl hR)))
              cases swap with
              | false =>
                  simp only at hty
                  cases hta : tyOf M X.n Γs tail b1 with
                  | none => simp [hta] at hty
                  | some a =>
                    cases hte : tyOf M X.n Γ tail b2 with
                    | none => simp [hta, hte] at hty
                    | some c =>
                      simp only [hta, hte] at hty
                      by_cases hac : a = c
                      · subst hac
                        simp only [↓reduceIte, Option.some.injEq] at hty
                        subst hty
                        simp only [lowerOptArms, hpk, hbo, Option.getD_some] at hrun
                        exact key b1 b2 a
                          (fun env' wl' he hl' hr => agreement b1 Γs env' tail a wl' st out hta he hl' hr)
                          (fun hr => agreement b2 Γ env tail a wl st out hte henv hl hr)
                          (fun _ => by simp) (by simp) (fun _ => by simp) (by simp)
                          (fun R hR => by rcases hR with hR | hR <;> simp [bareTriesA, hR]) hrun
                      · simp [hac] at hty
              | true =>
                  simp only at hty
                  cases hta : tyOf M X.n Γs tail b2 with
                  | none => simp [hta] at hty
                  | some a =>
                    cases hte : tyOf M X.n Γ tail b1 with
                    | none => simp [hta, hte] at hty
                    | some c =>
                      simp only [hta, hte] at hty
                      by_cases hac : a = c
                      · subst hac
                        simp only [↓reduceIte, Option.some.injEq] at hty
                        subst hty
                        simp only [lowerOptArms, hpk, hbo, Option.getD_some] at hrun
                        exact key b2 b1 a
                          (fun env' wl' he hl' hr => agreement b2 Γs env' tail a wl' st out hta he hl' hr)
                          (fun hr => agreement b1 Γ env tail a wl st out hte henv hl hr)
                          (fun _ => by simp) (by simp) (fun _ => by simp) (by simp)
                          (fun R hR => by rcases hR with hR | hR <;> simp [bareTriesA, hR]) hrun
                      · simp [hac] at hty

theorem agreementResArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t e : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.result t e) →
      tyResArms M X.n Γ tail t e arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerResArms M X Γ tail bt t e arms)) wl st = some out →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyResArms] at hty
  | .cons _ _ .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyResArms] at hty
  | .cons _ _ (.cons _ _ (.cons _ _ _)), hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _,
      _, _ => by simp [tyResArms] at hty
  | .cons p1 b1 (.cons p2 b2 .nil), hsz, Γ, env, tail, T, wl, st, out, bt, t, e, sv, w, hss, hsw,
      hsT, hty, henv, hl, hrun => by
      simp only [tyResArms] at hty
      cases hpk : resPick p1 p2 with
      | none => simp [hpk] at hty
      | some pr =>
          obtain ⟨swap, ob, eb⟩ := pr
          simp only [hpk] at hty
          cases hbo : bindOne X.n Γ ob t with
          | none => simp [hbo] at hty
          | some Γo =>
            cases hbe : bindOne X.n Γ eb e with
            | none => simp [hbo, hbe] at hty
            | some Γe =>
              simp only [hbo, hbe] at hty
              have key : ∀ (bo be : Expr) (a : Ty),
                  (∀ env' wl', EnvTy M env' Γo → LRel S M X env' wl' →
                    wRunF host ar callee (eraseL (lowerB M X Γo tail bo)) wl' st = some out →
                    (∃ sv', eval F env' bo = some sv' ∧ HasTy M sv' a ∧
                      Res S M X tail env' st sv' out) ∨
                      Esc S M (eval F env' bo) (escv F env' bo) (bareTries bo) out) →
                  (∀ env' wl', EnvTy M env' Γe → LRel S M X env' wl' →
                    wRunF host ar callee (eraseL (lowerB M X Γe tail be)) wl' st = some out →
                    (∃ sv', eval F env' be = some sv' ∧ HasTy M sv' a ∧
                      Res S M X tail env' st sv' out) ∨
                      Esc S M (eval F env' be) (escv F env' be) (bareTries be) out) →
                  (∀ env', eval F env' (if swap then b2 else b1) = eval F env' bo) →
                  (∀ env', eval F env' (if swap then b1 else b2) = eval F env' be) →
                  (∀ env', escv F env' (if swap then b2 else b1) = escv F env' bo) →
                  (∀ env', escv F env' (if swap then b1 else b2) = escv F env' be) →
                  (∀ R, R ∈ bareTries bo ∨ R ∈ bareTries be →
                    R ∈ bareTriesA (.cons p1 b1 (.cons p2 b2 .nil))) →
                  wRunF host ar callee (eraseL (tagTestB X.subj (M.resStruct t e) ++
                    [.ifElse bt (bindFieldB X.subj (M.resStruct t e) 1 ob ++
                      lowerB M X Γo tail bo) (bindFieldB X.subj (M.resStruct t e) 2 eb ++
                      lowerB M X Γe tail be)])) wl st = some out →
                  (∃ sv', evalArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)) = some sv' ∧
                    HasTy M sv' a ∧ Res S M X tail env st sv' out) ∨
                    Esc S M (evalArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)))
                      (escvArms F env sv (.cons p1 b1 (.cons p2 b2 .nil)))
                      (bareTriesA (.cons p1 b1 (.cons p2 b2 .nil))) out := by
                intro bo be a hAo hAe hbo' hbe' hbo'' hbe'' htys hr
                rw [eraseL_append] at hr
                rcases hasTy_result hsT with ⟨x, rfl, hx⟩ | ⟨x, rfl, hx⟩
                · simp only [SRepr] at hsw
                  obtain ⟨xw, dd, rfl, hxw⟩ := hsw
                  obtain ⟨env', wl', hbv, henv', hl', hbrun, hres'⟩ :=
                    bindOne_run host ar callee X.subj (M.resStruct t e) 1 ob [.i32v 1, xw, dd] x
                      t xw env Γ Γo wl st hl.1.2.1 hss (by simp) hx hxw hbo henv hl
                  rw [run_seq_eq (tagTest_run host ar callee _ _ 1 [xw, dd] _ st hss)] at hr
                  simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte, eraseL, eraseI] at hr
                  rw_if at hr
                  simp only [Int.reduceEq, ↓reduceIte, eraseL_append] at hr
                  rw [run_seq_eq hbrun] at hr
                  rcases hAo env' wl' henv' hl' hr with ⟨sv', hev, hT, hres⟩ | hE
                  · refine Or.inl ⟨sv', ?_, hT, hres' _ _ _ _ hres⟩
                    simp only [evalRes_ok F env hpk, hbv, hbo']
                    exact hev
                  · exact Or.inr (esc_lift hE
                      (fun h => by simp only [evalRes_ok F env hpk, hbv, hbo']; exact h)
                      (fun y hy => by simp only [escvRes_ok F env hpk, hbv, hbo'']; exact hy)
                      (fun R hR => htys R (Or.inl hR)))
                · simp only [SRepr] at hsw
                  obtain ⟨dd, xw, rfl, hxw⟩ := hsw
                  obtain ⟨env', wl', hbv, henv', hl', hbrun, hres'⟩ :=
                    bindOne_run host ar callee X.subj (M.resStruct t e) 2 eb [.i32v 0, dd, xw] x
                      e xw env Γ Γe wl st hl.1.2.1 hss (by simp) hx hxw hbe henv hl
                  rw [run_seq_eq (tagTest_run host ar callee _ _ 0 [dd, xw] _ st hss)] at hr
                  simp only [b32, Int.reduceEq, decide_false, decide_true, Bool.false_eq_true, ↓reduceIte, eraseL, eraseI] at hr
                  rw_if at hr
                  simp only [Int.reduceEq, ↓reduceIte, eraseL_append] at hr
                  rw [run_seq_eq hbrun] at hr
                  rcases hAe env' wl' henv' hl' hr with ⟨sv', hev, hT, hres⟩ | hE
                  · refine Or.inl ⟨sv', ?_, hT, hres' _ _ _ _ hres⟩
                    simp only [evalRes_err F env hpk, hbv, hbe']
                    exact hev
                  · exact Or.inr (esc_lift hE
                      (fun h => by simp only [evalRes_err F env hpk, hbv, hbe']; exact h)
                      (fun y hy => by simp only [escvRes_err F env hpk, hbv, hbe'']; exact hy)
                      (fun R hR => htys R (Or.inr hR)))
              cases swap with
              | false =>
                  simp only at hty
                  cases hta : tyOf M X.n Γo tail b1 with
                  | none => simp [hta] at hty
                  | some a =>
                    cases hte : tyOf M X.n Γe tail b2 with
                    | none => simp [hta, hte] at hty
                    | some c =>
                      simp only [hta, hte] at hty
                      by_cases hac : a = c
                      · subst hac
                        simp only [↓reduceIte, Option.some.injEq] at hty
                        subst hty
                        simp only [lowerResArms, hpk, hbo, hbe, Option.getD_some] at hrun
                        exact key b1 b2 a
                          (fun env' wl' he hl' hr => agreement b1 Γo env' tail a wl' st out hta he hl' hr)
                          (fun env' wl' he hl' hr => agreement b2 Γe env' tail a wl' st out hte he hl' hr)
                          (fun _ => by simp) (fun _ => by simp) (fun _ => by simp) (fun _ => by simp)
                          (fun R hR => by rcases hR with hR | hR <;> simp [bareTriesA, hR]) hrun
                      · simp [hac] at hty
              | true =>
                  simp only at hty
                  cases hta : tyOf M X.n Γo tail b2 with
                  | none => simp [hta] at hty
                  | some a =>
                    cases hte : tyOf M X.n Γe tail b1 with
                    | none => simp [hta, hte] at hty
                    | some c =>
                      simp only [hta, hte] at hty
                      by_cases hac : a = c
                      · subst hac
                        simp only [↓reduceIte, Option.some.injEq] at hty
                        subst hty
                        simp only [lowerResArms, hpk, hbo, hbe, Option.getD_some] at hrun
                        exact key b2 b1 a
                          (fun env' wl' he hl' hr => agreement b2 Γo env' tail a wl' st out hta he hl' hr)
                          (fun env' wl' he hl' hr => agreement b1 Γe env' tail a wl' st out hte he hl' hr)
                          (fun _ => by simp) (fun _ => by simp) (fun _ => by simp) (fun _ => by simp)
                          (fun R hR => by rcases hR with hR | hR <;> simp [bareTriesA, hR]) hrun
                      · simp [hac] at hty

theorem agreementVarArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (tid cv : Nat) (fs : List SVal)
      (ws : List WVal) (fts : List Ty),
      wl[X.subj]? = some (.structv (M.ctorStruct tid cv) ws) →
      SReprL S M fs ws → ctorFields M tid cv = some fts → HasTyL M fs fts →
      coversB cv arms = true →
      (∀ c fc, ctorFields M tid c = some fc → M.ctorStruct tid c = M.ctorStruct tid cv →
        c = cv) →
      tyVarArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerVarArms M X Γ tail bt tid arms)) wl st = some out →
      (∃ sv, evalArms F env (.variant tid cv fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.variant tid cv fs) arms) (escvArms F env (.variant tid cv fs) arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyVarArms] at hty
  | .cons p b .nil, hsz, Γ, env, tail, T, wl, st, out, bt, tid, cv, fs, ws, fts, hss, hws, hcf, hfs,
      hcov, _, hty, henv, hl, hrun => by
      simp only [lowerVarArms, eraseL_append] at hrun
      have hnoop : wRunF host ar callee
          (eraseL [.op (.localGet X.subj), .op (.localSet X.subj)]) wl st =
          some (.ok wl st) := by
        simp [eraseL, eraseI, wRunF, hss, list_set_stored hss]
      rw [wRunF_append, hnoop, seqOut] at hrun
      simp only [tyVarArms] at hty
      cases hva : varArmΓ M X.n Γ tid p with
      | none => simp [hva] at hty
      | some Γ' =>
          simp only [hva] at hty
          have hva0 := hva
          cases p with
          | wild =>
              simp only [varArmΓ, Option.some.injEq] at hva
              subst hva
              simp only [lowerVarArms] at hrun
              rcases agreement b Γ env tail T wl st out hty henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
              · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
              · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                  (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
          | ctor cc bs =>
              cases cc with
              | user tid' c =>
                  simp only [varArmΓ] at hva
                  split at hva
                  · rename_i htid
                    subst tid'
                    cases hcfc : ctorFields M tid c with
                    | none => simp [hcfc] at hva
                    | some fts' =>
                        simp only [hcfc] at hva
                        have hc : c = cv := by simpa [coversB] using hcov
                        subst hc
                        rw [hcf] at hcfc
                        cases hcfc
                        simp only [lowerVarArms, hva0, Option.getD_some, eraseL_append] at hrun
                        obtain ⟨env', wl', hbv, henv', hl', _, hxrun, hres'⟩ :=
                          extract_run host ar callee X.subj (M.ctorStruct tid c) ws bs 0 fs fts ws
                            env Γ Γ' wl st hl.1.2.1 hss (by intro j y h; simpa using h) hfs hws
                            hva henv hl
                        rw [run_seq_eq hxrun] at hrun
                        rcases agreement b Γ' env' tail T wl' st out hty henv' hl' hrun with ⟨sv, hev, hT, hres⟩ | hE
                        · exact Or.inl ⟨sv, by simp [evalArms, patMatch, hbv, hev], hT, hres' _ _ _ _ hres⟩
                        · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, hbv, h])
                            (fun y hy => by simp [escvArms, patMatch, hbv, hy]) (fun R hR => by simp [bareTriesA, hR]))
                  · cases hva
              | some => simp [varArmΓ] at hva
              | none => simp [varArmΓ] at hva
              | ok => simp [varArmΓ] at hva
              | err => simp [varArmΓ] at hva
          | litInt _ => simp [varArmΓ] at hva
          | litBool _ => simp [varArmΓ] at hva
          | bind _ => simp [varArmΓ] at hva
          | litStr _ => simp [varArmΓ] at hva
          | tuple _ => simp [varArmΓ] at hva
          | emptyList => simp [varArmΓ] at hva
          | cons _ _ => simp [varArmΓ] at hva
  | .cons p b (.cons p' b' r), hsz, Γ, env, tail, T, wl, st, out, bt, tid, cv, fs, ws, fts, hss,
      hws, hcf, hfs, hcov, hinj, hty, henv, hl, hrun => by
      simp only [tyVarArms] at hty
      cases p with
      | wild => simp [Pat.isWild] at hty
      | ctor cc bs =>
          cases cc with
          | user tid' c =>
              simp only [Pat.isWild, Bool.false_eq_true, ↓reduceIte] at hty
              cases hva : varArmΓ M X.n Γ tid (.ctor (.user tid' c) bs) with
              | none => simp [hva] at hty
              | some Γ' =>
                  simp only [hva] at hty
                  cases hta : tyOf M X.n Γ' tail b with
                  | none => simp [hta] at hty
                  | some a =>
                      cases hr : tyVarArms M X.n Γ tail tid (.cons p' b' r) with
                      | none => simp [hta, hr] at hty
                      | some a' =>
                          simp only [hta, hr] at hty
                          split at hty
                          · rename_i haa
                            subst a'
                            simp only [Option.some.injEq] at hty
                            subst T
                            have hva0 := hva
                            simp only [varArmΓ] at hva
                            split at hva
                            · rename_i htid
                              subst tid'
                              cases hcfc : ctorFields M tid c with
                              | none => simp [hcfc] at hva
                              | some fts' =>
                                  simp only [hcfc] at hva
                                  simp only [lowerVarArms, hva0, Option.getD_some, eraseL,
                                    eraseI, List.cons_append, List.nil_append] at hrun
                                  rw [run_test host ar callee _ _ _ _ _ _ _ hss] at hrun
                                  simp only [b32] at hrun
                                  rw_if at hrun
                                  by_cases hc : c = cv
                                  · subst hc
                                    rw [hcf] at hcfc
                                    cases hcfc
                                    simp only [decide_true, ↓reduceIte, Int.reduceEq,
                                      eraseL_append] at hrun
                                    obtain ⟨env', wl', hbv, henv', hl', _, hxrun, hres'⟩ :=
                                      extract_run host ar callee X.subj (M.ctorStruct tid c) ws bs 0
                                        fs fts ws env Γ Γ' wl st hl.1.2.1 hss
                                        (by intro j y h; simpa using h) hfs hws hva henv hl
                                    rw [run_seq_eq hxrun] at hrun
                                    rcases agreement b Γ' env' tail a wl' st out hta henv' hl' hrun with ⟨sv, hev, hT, hres⟩ | hE
                                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, hbv, hev], hT, hres' _ _ _ _ hres⟩
                                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, hbv, h])
                                        (fun y hy => by simp [escvArms, patMatch, hbv, hy]) (fun R hR => by simp [bareTriesA, hR]))
                                  · have hne : M.ctorStruct tid cv ≠ M.ctorStruct tid c := by
                                      intro h
                                      exact hc (hinj c fts' hcfc h.symm)
                                    simp only [hne, decide_false, Bool.false_eq_true,
                                      ↓reduceIte] at hrun
                                    have hcov' : coversB cv (.cons p' b' r) = true := by
                                      simpa [coversB, hc] using hcov
                                    rcases agreementVarArms (.cons p' b' r) Γ env tail a wl st out bt tid
                                        cv fs ws fts hss hws hcf hfs hcov' hinj hr henv hl hrun with
                                      ⟨sv, hev, hT, hres⟩ | hE
                                    · refine Or.inl ⟨sv, ?_, hT, hres⟩
                                      rw [← hev]
                                      conv => lhs; rw [evalArms]
                                      simp [patMatch, hc]
                                    · refine Or.inr (esc_lift hE ?_ ?_ (fun R hR => by
                                        show R ∈ bareTries b ++ bareTriesA (.cons p' b' r)
                                        exact List.mem_append_right _ hR))
                                      · intro h
                                        conv => lhs; rw [evalArms]
                                        simp [patMatch, hc, h]
                                      · intro y hy
                                        conv => lhs; rw [escvArms]
                                        simp [patMatch, hc, hy]
                            · cases hva
                          · cases hty
          | some => simp [varArmΓ] at hty
          | none => simp [varArmΓ] at hty
          | ok => simp [varArmΓ] at hty
          | err => simp [varArmΓ] at hty
      | litInt _ => simp [varArmΓ] at hty
      | litBool _ => simp [varArmΓ] at hty
      | bind _ => simp [varArmΓ] at hty
      | litStr _ => simp [varArmΓ] at hty
      | tuple _ => simp [varArmΓ] at hty
      | emptyList => simp [varArmΓ] at hty
      | cons _ _ => simp [varArmΓ] at hty

theorem agreementStrArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : List Nat),
      ((∃ k b r, arms = .cons (.litStr k) b r) → wl[X.subj]? = some (strW M x)) →
      tyStrArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerStrArms M X Γ tail bt arms)) wl st = some out →
      (∃ sv, evalArms F env (.s x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.s x) arms) (escvArms F env (.s x) arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by simp [tyStrArms] at hty
  | .cons p b rest, hsz, Γ, env, tail, T, wl, st, out, bt, x, hss, hty, henv, hl, hrun => by
      cases p
      case litStr k =>
          have hss' := hss ⟨k, b, rest, rfl⟩
          simp only [tyStrArms] at hty
          cases hb : tyOf M X.n Γ tail b with
          | none => simp [hb] at hty
          | some T1 =>
            cases hr : tyStrArms M X.n Γ tail rest with
            | none => simp [hb, hr] at hty
            | some T2 =>
              simp only [hb, hr] at hty
              by_cases hTT : T1 = T2
              · subst hTT
                simp only [↓reduceIte, Option.some.injEq] at hty
                subst hty
                obtain ⟨g, hg, hgc⟩ := R.streq
                have hrun' := hrun
                simp only [lowerStrArms, eraseL_append] at hrun'
                cases hq : g [strW M x, strW M k] with
                | none =>
                    simp [strLitB, eraseL, eraseI, wRunF, hss', strW, hg, popArgs_two,
                      Function.comp_def] at hrun'
                    simp only [strW] at hq
                    simp [hq] at hrun'
                | some q =>
                    have hq' := hgc _ _ _ hq
                    rw [stringEqW_strW] at hq'
                    subst hq'
                    have hpre : wRunF host ar callee
                        (eraseL ([BI.op (.localGet X.subj), .castNull M.str] ++ strLitB M k ++
                          [BI.op (.call M.streq)])) wl st =
                        some (.ok wl (b32 (x == k) :: st)) := by
                      simp only [strW] at hq
                      simp [strLitB, eraseL, eraseI, wRunF, hss', strW, hg, popArgs_two,
                        Function.comp_def, hq]
                    have hsplit : eraseL (lowerStrArms M X Γ tail bt (.cons (.litStr k) b rest)) =
                        eraseL ([BI.op (.localGet X.subj), .castNull M.str] ++ strLitB M k ++
                          [BI.op (.call M.streq)]) ++
                        [.ifElse (eraseL (lowerB M X Γ tail b))
                          (eraseL (lowerStrArms M X Γ tail bt rest))] := by
                      simp only [lowerStrArms, eraseL_append, eraseL, eraseI, List.append_assoc,
                        List.cons_append, List.nil_append]
                    rw [hsplit] at hrun
                    have hseq := run_seq hpre hrun
                    simp only [b32] at hseq
                    rw_if at hseq
                    by_cases hxk : x = k
                    · subst hxk
                      simp [b32] at hseq
                      rcases agreement b Γ env tail T1 wl st out hb henv hl hseq with ⟨sv, hev, hT, hres⟩ | hE
                      · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
                      · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                          (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
                    · simp [b32, hxk] at hseq
                      rcases agreementStrArms rest Γ env tail T1 wl st out bt x (fun _ => hss') hr henv
                          hl hseq with ⟨sv, hev, hT, hres⟩ | hE
                      · exact Or.inl ⟨sv, by simp [evalArms, patMatch, hxk, hev], hT, hres⟩
                      · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, hxk, h])
                          (fun y hy => by simp [escvArms, patMatch, hxk, hy]) (fun R hR => by simp [bareTriesA, hR]))
              · simp [hTT] at hty
      case wild =>
          cases rest with
          | cons _ _ _ => simp [tyStrArms] at hty
          | nil =>
              simp only [tyStrArms] at hty
              simp only [lowerStrArms] at hrun
              rcases agreement b Γ env tail T wl st out hty henv hl hrun with ⟨sv, hev, hT, hres⟩ | hE
              · exact Or.inl ⟨sv, by simp [evalArms, patMatch, bindVals, hev], hT, hres⟩
              · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, bindVals, h])
                  (fun y hy => by simp [escvArms, patMatch, bindVals, hy]) (fun R hR => by simp [bareTriesA, hR]))
      all_goals simp [tyStrArms] at hty

theorem agreementTupArms_step :
    ∀ (arms : Arms) (hsz : sizeOf arms < n + 1) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (tid : Nat) (fs : List SVal) (ws : List WVal)
      (fts : List Ty),
      wl[X.subj]? = some (.structv (M.structOf tid) ws) →
      SReprL S M fs ws → M.recFields tid = some fts → HasTyL M fs fts →
      tyTupArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerTupArms M X Γ tail tid arms)) wl st = some out →
      (∃ sv, evalArms F env (.record tid fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.record tid fs) arms) (escvArms F env (.record tid fs) arms) (bareTriesA arms) out
  | .nil, hsz, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, hty, _, _, _ => by
      simp [tyTupArms] at hty
  | .cons p b rest, hsz, Γ, env, tail, T, wl, st, out, tid, fs, ws, fts, hss, hws, hR, hfs, hty,
      henv, hl, hrun => by
      cases p
      case tuple bs =>
          cases rest with
          | cons _ _ _ => simp [tyTupArms] at hty
          | nil =>
              simp only [tyTupArms, hR] at hty
              split at hty
              · cases hbt : bindTys X.n Γ bs fts with
                | none => simp [hbt] at hty
                | some Γ' =>
                    simp only [hbt] at hty
                    simp only [lowerTupArms, hR, Option.bind_some, hbt, Option.getD_some,
                      eraseL_append] at hrun
                    obtain ⟨env', wl', hbv, henv', hl', _, hxrun, hres'⟩ :=
                      extract_run host ar callee X.subj (M.structOf tid) ws bs 0 fs fts ws env Γ
                        Γ' wl st hl.1.2.1 hss (by intro j y h; simpa using h) hfs hws hbt henv hl
                    rw [run_seq_eq hxrun] at hrun
                    rcases agreement b Γ' env' tail T wl' st out hty henv' hl' hrun with ⟨sv, hev, hT, hres⟩ | hE
                    · exact Or.inl ⟨sv, by simp [evalArms, patMatch, hbv, hev], hT, hres' _ _ _ _ hres⟩
                    · exact Or.inr (esc_lift hE (fun h => by simp [evalArms, patMatch, hbv, h])
                        (fun y hy => by simp [escvArms, patMatch, hbv, hy]) (fun R hR => by simp [bareTriesA, hR]))
              · cases hty
      all_goals simp [tyTupArms] at hty

end Steps

theorem agreement_upto : ∀ n : Nat,
    (    ∀ (e : Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out),
      tyOf M X.n Γ tail e = some T →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerW M X Γ tail e) wl st = some out →
      (_ : sizeOf e < n) →
      (∃ sv, eval F env e = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (eval F env e) (escv F env e) (bareTries e) out) ∧
    (    ∀ (es : List Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (Ts : List Ty)
      (wl st : List WVal) (out : Out),
      tysOf M X.n Γ es = some Ts →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerArgsW M X Γ es) wl st = some out →
      (_ : sizeOf es < n) →
      (∃ svs ws wl', out = .ok wl' (ws.reverse ++ st) ∧
        evalArgs F env es = some svs ∧ HasTyL M svs Ts ∧
        SReprL S M svs ws ∧ LRel S M X env wl') ∨
        Esc S M (evalArgs F env es) (escvArgs F env es) (bareTriesL es) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (sc : List BI) (bt : Option Ty) (x : Int),
      (∀ wl0 st0 out0, LRel S M X env wl0 →
        wRunF host ar callee (eraseL sc) wl0 st0 = some out0 →
        ∃ wl1 w, out0 = .ok wl1 (w :: st0) ∧ CanonRepr S x w ∧
          LRel S M X env wl1) →
      (∀ k, escFreeL k (eraseL sc) = true) →
      tyIntArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerIntArms M X Γ tail sc bt arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv, evalArms F env (.i x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.i x) arms) (escvArms F env (.i x) arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : Bool),
      tyBoolArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerBoolArms M X Γ tail bt arms)) wl (b32 x :: st) =
        some out →
      (_ : sizeOf arms < n) →
      (∃ sv, evalArms F env (.b x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.b x) arms) (escvArms F env (.b x) arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.option t) →
      tyOptArms M X.n Γ tail t arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerOptArms M X Γ tail bt t arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t e : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.result t e) →
      tyResArms M X.n Γ tail t e arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerResArms M X Γ tail bt t e arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (tid cv : Nat) (fs : List SVal)
      (ws : List WVal) (fts : List Ty),
      wl[X.subj]? = some (.structv (M.ctorStruct tid cv) ws) →
      SReprL S M fs ws → ctorFields M tid cv = some fts → HasTyL M fs fts →
      coversB cv arms = true →
      (∀ c fc, ctorFields M tid c = some fc → M.ctorStruct tid c = M.ctorStruct tid cv →
        c = cv) →
      tyVarArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerVarArms M X Γ tail bt tid arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv, evalArms F env (.variant tid cv fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.variant tid cv fs) arms) (escvArms F env (.variant tid cv fs) arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : List Nat),
      ((∃ k b r, arms = .cons (.litStr k) b r) → wl[X.subj]? = some (strW M x)) →
      tyStrArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerStrArms M X Γ tail bt arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv, evalArms F env (.s x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.s x) arms) (escvArms F env (.s x) arms) (bareTriesA arms) out) ∧
    (    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (tid : Nat) (fs : List SVal) (ws : List WVal)
      (fts : List Ty),
      wl[X.subj]? = some (.structv (M.structOf tid) ws) →
      SReprL S M fs ws → M.recFields tid = some fts → HasTyL M fs fts →
      tyTupArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerTupArms M X Γ tail tid arms)) wl st = some out →
      (_ : sizeOf arms < n) →
      (∃ sv, evalArms F env (.record tid fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.record tid fs) arms) (escvArms F env (.record tid fs) arms) (bareTriesA arms) out) := by
  intro n
  induction n with
  | zero =>
    refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩ <;> (intros; omega)
  | succ n ih =>
    obtain ⟨ih0, ih1, ih2, ih3, ih4, ih5, ih6, ih7, ih8⟩ := ih
    refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
    · intros
      apply agreement_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementArgs_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementIntArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementBoolArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementOptArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementResArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementVarArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementStrArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption
    · intros
      apply agreementTupArms_step S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X n ih0 ih1 ih2 ih3 ih4 ih5 ih6 ih7 ih8 _ ‹_› <;> assumption

theorem agreement :
    ∀ (e : Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out),
      tyOf M X.n Γ tail e = some T →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerW M X Γ tail e) wl st = some out →
      (∃ sv, eval F env e = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (eval F env e) (escv F env e) (bareTries e) out
  := by
  intro e
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf e + 1)).1 e <;> first | assumption | exact Nat.lt_succ_self _

theorem agreementArgs :
    ∀ (es : List Expr) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (Ts : List Ty)
      (wl st : List WVal) (out : Out),
      tysOf M X.n Γ es = some Ts →
      EnvTy M env Γ →
      LRel S M X env wl →
      wRunF host ar callee (lowerArgsW M X Γ es) wl st = some out →
      (∃ svs ws wl', out = .ok wl' (ws.reverse ++ st) ∧
        evalArgs F env es = some svs ∧ HasTyL M svs Ts ∧
        SReprL S M svs ws ∧ LRel S M X env wl') ∨
        Esc S M (evalArgs F env es) (escvArgs F env es) (bareTriesL es) out
  := by
  intro es
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf es + 1)).2.1 es <;> first | assumption | exact Nat.lt_succ_self _

/-- The Int literal cascade: `sc` is the subject's code, re-run per literal
    arm; every run yields the same Int `x` (evaluation is pure). -/
theorem agreementIntArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (sc : List BI) (bt : Option Ty) (x : Int),
      (∀ wl0 st0 out0, LRel S M X env wl0 →
        wRunF host ar callee (eraseL sc) wl0 st0 = some out0 →
        ∃ wl1 w, out0 = .ok wl1 (w :: st0) ∧ CanonRepr S x w ∧
          LRel S M X env wl1) →
      (∀ k, escFreeL k (eraseL sc) = true) →
      tyIntArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerIntArms M X Γ tail sc bt arms)) wl st = some out →
      (∃ sv, evalArms F env (.i x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.i x) arms) (escvArms F env (.i x) arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The two-arm Bool match: one `if` on the subject's `i32`. -/
theorem agreementBoolArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : Bool),
      tyBoolArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerBoolArms M X Γ tail bt arms)) wl (b32 x :: st) =
        some out →
      (∃ sv, evalArms F env (.b x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.b x) arms) (escvArms F env (.b x) arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The two-arm Option match over the subject held in the scratch. -/
theorem agreementOptArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.option t) →
      tyOptArms M X.n Γ tail t arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerOptArms M X Γ tail bt t arms)) wl st = some out →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The two-arm Result match: `Ok` in the `then` (payload field 1), `Err` in
    the `else` (payload field 2). -/
theorem agreementResArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (t e : Ty) (sv : SVal) (w : WVal),
      wl[X.subj]? = some w → SRepr S M sv w → HasTy M sv (.result t e) →
      tyResArms M X.n Γ tail t e arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerResArms M X Γ tail bt t e arms)) wl st = some out →
      (∃ sv', evalArms F env sv arms = some sv' ∧ HasTy M sv' T ∧
        Res S M X tail env st sv' out) ∨
        Esc S M (evalArms F env sv arms) (escvArms F env sv arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The user-variant `ref.test` cascade over the subject held in the
    scratch. `coversB` says some remaining arm reaches the subject's
    constructor, so the untested last arm is exactly that constructor. -/
theorem agreementVarArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (tid cv : Nat) (fs : List SVal)
      (ws : List WVal) (fts : List Ty),
      wl[X.subj]? = some (.structv (M.ctorStruct tid cv) ws) →
      SReprL S M fs ws → ctorFields M tid cv = some fts → HasTyL M fs fts →
      coversB cv arms = true →
      (∀ c fc, ctorFields M tid c = some fc → M.ctorStruct tid c = M.ctorStruct tid cv →
        c = cv) →
      tyVarArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerVarArms M X Γ tail bt tid arms)) wl st = some out →
      (∃ sv, evalArms F env (.variant tid cv fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.variant tid cv fs) arms) (escvArms F env (.variant tid cv fs) arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.2.2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The String literal cascade over the subject held in the scratch: each
    literal arm compares through `__wasmgc_string_eq`; `_` ends it. -/
theorem agreementStrArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (bt : Option Ty) (x : List Nat),
      ((∃ k b r, arms = .cons (.litStr k) b r) → wl[X.subj]? = some (strW M x)) →
      tyStrArms M X.n Γ tail arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerStrArms M X Γ tail bt arms)) wl st = some out →
      (∃ sv, evalArms F env (.s x) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.s x) arms) (escvArms F env (.s x) arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.2.2.2.2.1 arms <;> first | assumption | exact Nat.lt_succ_self _

/-- The flat tuple destructure over the subject held in the scratch. -/
theorem agreementTupArms :
    ∀ (arms : Arms) (Γ : Nat → Option Ty) (env : Nat → Option SVal) (tail : Bool) (T : Ty)
      (wl st : List WVal) (out : Out) (tid : Nat) (fs : List SVal) (ws : List WVal)
      (fts : List Ty),
      wl[X.subj]? = some (.structv (M.structOf tid) ws) →
      SReprL S M fs ws → M.recFields tid = some fts → HasTyL M fs fts →
      tyTupArms M X.n Γ tail tid arms = some T →
      EnvTy M env Γ → LRel S M X env wl →
      wRunF host ar callee (eraseL (lowerTupArms M X Γ tail tid arms)) wl st = some out →
      (∃ sv, evalArms F env (.record tid fs) arms = some sv ∧ HasTy M sv T ∧
        Res S M X tail env st sv out) ∨
        Esc S M (evalArms F env (.record tid fs) arms) (escvArms F env (.record tid fs) arms) (bareTriesA arms) out
  := by
  intro arms
  intros
  apply (agreement_upto S box add sub mul cmp eq neg Ctr hNegC host ar callee M hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R F hCallees hConsF X (sizeOf arms + 1)).2.2.2.2.2.2.2.2 arms <;> first | assumption | exact Nat.lt_succ_self _


end Agreement

/-! ## Function level: fuel discharges every member contract of a group -/

theorem groupModel_outer (outer : Nat → Nat → List SVal → Option SVal)
    (G : Nat → Option FnPlan) {f : Nat} (hG : G f = none) (fuel : Nat) (args : List SVal) :
    groupModel outer G fuel f args = outer fuel f args := by
  cases fuel <;> simp [groupModel, hG]

theorem groupModel_member (outer : Nat → Nat → List SVal → Option SVal)
    (G : Nat → Option FnPlan) {f : Nat} {p : FnPlan} (hG : G f = some p) (fuel : Nat)
    (args : List SVal) :
    groupModel outer G (fuel + 1) f args =
      eval (groupModel outer G fuel) (argsEnv args) p.body := by
  simp [groupModel, hG]

/-- The wall's own cons plan means `List.prepend` at every fuel. -/
theorem groupModel_consPlan (outer : Nat → Nat → List SVal → Option SVal)
    (G : Nat → Option FnPlan) {M : MCtx} {f : Nat} {p : FnPlan} {t : Ty}
    (hG : G f = some p) (hb : p.body = consBody) :
    ∀ k h tl sv, HasTy M tl (.list t) → groupModel outer G k f [h, tl] = some sv →
      sv = .cons t h tl := by
  intro k h tl sv htl hm
  cases k with
  | zero => simp [groupModel, hG] at hm
  | succ k =>
      rw [groupModel_member outer G hG, hb] at hm
      cases tl <;> simp only [HasTy] at htl
      · subst htl
        simp [consBody, eval, evalArgs, argsEnv, builtinEval] at hm
        subst hm; rfl
      · obtain ⟨rfl, -, -⟩ := htl
        simp [consBody, eval, evalArgs, argsEnv, builtinEval] at hm
        subst hm; rfl

theorem isConsPlan_body {p : FnPlan} (h : isConsPlan p = true) :
    p.body = consBody := by
  unfold isConsPlan at h
  revert h
  split
  · rename_i heq
    intro _
    rw [heq]
    rfl
  · intro hb
    cases hb

theorem envTy_args {M : MCtx} {svs : List SVal} {ts : List Ty}
    (h : HasTyL M svs ts) : EnvTy M (argsEnv svs) (paramsΓ ts) := by
  intro i
  cases hv : svs[i]? with
  | none =>
      left
      refine ⟨hv, ?_⟩
      have hlen := hasTyL_length h
      have : ts.length ≤ i := by
        rw [← hlen]
        exact List.getElem?_eq_none_iff.mp hv
      exact List.getElem?_eq_none_iff.mpr this
  | some v =>
      right
      obtain ⟨t, ht, hvt⟩ := hasTyL_get' h hv
      exact ⟨v, t, hv, ht, hvt⟩

theorem FnPlan.lctx_spec (p : FnPlan) :
    p.lctx.n = p.nslots ∧ p.nslots ≤ p.lctx.cmp ∧ p.lctx.subj = p.nslots ∧
      p.lctx.subj ≤ p.lctx.cmp := by
  unfold FnPlan.lctx
  split <;> simp

/-- The group theorem: every member of one group (an SCC, or a single
    function) is certified at its plan's model, given the planned code at its
    index, the typing checks, and `FnCertified` for every callee outside the
    group. Self and mutual calls need nothing more: at fuel `k + 1` the
    members' contracts at fuel `k` are the induction hypothesis. -/
theorem fn_certified_group {C : Nat} (S : CarrierSpec C)
    (box add sub mul cmp eq neg : List WVal → Option WVal)
    (Ctr : Contracts S box add sub mul cmp eq)
    (hNegC : ∀ x w r, CanonRepr S x w → neg [w] = some r →
      CanonRepr S (-x) r)
    (code : CodeTbl) (host : HostTbl) (M : MCtx)
    (hCarrier : M.carrier = C)
    (hBox : host M.box = some (1, box)) (hAdd : host M.add = some (2, add))
    (hSub : host M.sub = some (2, sub)) (hMul : host M.mul = some (2, mul))
    (hNeg : host M.neg = some (1, neg))
    (hCmp : host M.cmp = some (2, cmp)) (hEq : host M.eq = some (2, eq))
    (R : XHost S M host)
    (G : Nat → Option FnPlan) (outer : Nat → Nat → List SVal → Option SVal)
    (hOuter : ∀ f sig, M.sigs f = some sig → G f = none →
      FnCertified S M code host f sig (fun fuel => outer fuel f))
    (hMem : ∀ f p, G f = some p →
      M.sigs f = some p.sig ∧ planTyped M p = true ∧ host f = none ∧
        code f = some (fnCodeAt M f p))
    (hCons : ∀ t f, M.listCons t = some f → ∀ k h tl sv, HasTy M tl (.list t) →
      groupModel outer G k f [h, tl] = some sv → sv = .cons t h tl) :
    ∀ f p, G f = some p →
      FnCertified S M code host f p.sig
        (fun fuel => groupModel outer G fuel f) := by
  have core : ∀ fuel f p, G f = some p → ∀ svs ws r,
      HasTyL M svs p.sig.params → SReprL S M svs ws →
      wFuncN code host fuel f ws = some r →
      ∃ sv, groupModel outer G fuel f svs = some sv ∧ SRepr S M sv r ∧
        HasTy M sv p.sig.ret := by
    intro fuel
    induction fuel with
    | zero => intro f p _ svs ws r _ _ h; simp [wFuncN, wEnter] at h
    | succ k ih =>
        intro f p hG svs ws r hTs hrep hrun
        obtain ⟨_, htyped, _, hcode⟩ := hMem f p hG
        simp only [planTyped, Bool.and_eq_true, decide_eq_true_eq] at htyped
        obtain ⟨⟨⟨hpn, hnl⟩, hty⟩, hbare⟩ := htyped
        have hbare' : bareTries p.body = [] := by simpa using hbare
        obtain ⟨hXn, hXc, hXs, hXsc⟩ := FnPlan.lctx_spec p
        rw [← hXn] at hty
        have hCallees : ∀ g sig, M.sigs g = some sig →
            Contract S M host (fun g => (code g).map (·.arity))
              (fun g as => wFuncN code host k g as) g sig (groupModel outer G k g) := by
          intro g sig hsig
          cases hg : G g with
          | some p' =>
              obtain ⟨hsig', _, hhost', hcode'⟩ := hMem g p' hg
              rw [hsig] at hsig'
              cases hsig'
              refine ⟨hhost', by simp [hcode', (fnCodeAt_shape M g p').1, fnCode], ?_⟩
              intro svs' ws' r' hT' hr' hc'
              exact ih g p' hg svs' ws' r' hT' hr' hc'
          | none =>
              have hc := (hOuter g sig hsig hg).contract k
              refine ⟨hc.1, hc.2.1, ?_⟩
              intro svs' ws' r' hT' hr' hc'
              obtain ⟨sv, hm, hsv, hT⟩ := hc.2.2 svs' ws' r' hT' hr' hc'
              exact ⟨sv, by rw [groupModel_outer outer G hg]; exact hm, hsv, hT⟩
        have hlenw : ws.length = p.sig.params.length := by
          rw [← sreprL_length hrep, hasTyL_length hTs]
        have hLRp : ∀ pad : List WVal, pad.length = p.locals.length →
            LRel S M p.lctx (argsEnv svs) (ws ++ pad) := by
          intro pad hpad
          refine ⟨by simp [hpad]; omega, ?_⟩
          intro i sv hs
          rw [hXn]
          obtain ⟨w, hw, hsv⟩ := sreprL_get hrep hs
          have hi : i < ws.length := by
            rcases Nat.lt_or_ge i ws.length with h | h
            · exact h
            · rw [List.getElem?_eq_none h] at hw; simp at hw
          refine ⟨by omega, w, ?_, hsv⟩
          simp [List.getElem?_append_left hi, hw]
        -- The run is the body's run from the parameters, whether the
        -- function is emitted as is or as its self tail loop.
        have hexp : ∃ l0, LRel S M p.lctx (argsEnv svs) l0 ∧ ∃ o,
            wRunF host (fun g => (code g).map (·.arity))
              (fun g as => wFuncN code host k g as) (fnCode M p).body l0 [] = some o ∧
            ((∃ l' st', o = .ok l' (r :: st')) ∨ o = .ret r) := by
          cases hst : p.selfLoop with
          | false =>
              rw [fnCodeAt_plain M f p hst] at hcode
              rw [InterpreterSequencing.wFuncN_plain hcode (fnCode_loopBody M p)] at hrun
              refine ⟨initLocals (fnCode M p) ws, hLRp _ (by simp [fnCode]), ?_⟩
              revert hrun
              split
              · rename_i l' v hv
                intro h; cases h
                exact ⟨_, hv, Or.inl ⟨l', [], rfl⟩⟩
              · rename_i v hv
                intro h; cases h
                exact ⟨_, hv, Or.inr rfl⟩
              · intro h; cases h
          | true =>
              obtain ⟨zs, vs, L⟩ := fnCodeAt_loop M f p hst
              obtain ⟨har, hnl, hbody⟩ := fnCodeAt_shape M f p
              have hlen : ((none : Option (List WVal)).getD
                  (initLocals (fnCodeAt M f p) ws)).length =
                  (fnCodeAt M f p).arity + (fnCodeAt M f p).nlocals := by
                simp [initLocals, har, hnl, fnCode, hlenw]
              unfold wFuncN at hrun
              rw [InterpreterSequencing.wEnter_loop hcode L k ws none hlen] at hrun
              have hp : ((none : Option (List WVal)).getD
                  (initLocals (fnCodeAt M f p) ws)).take (fnCodeAt M f p).arity = ws := by
                simp [initLocals, har, fnCode, hlenw]
              rw [hp, hbody] at hrun
              refine ⟨ws ++ vs, hLRp vs (by rw [L.len, hnl]; simp [fnCode]), ?_⟩
              revert hrun
              unfold InterpreterSequencing.endLoop
              split
              · rename_i l' v st' hv
                intro h; cases h
                exact ⟨_, hv, Or.inl ⟨l', st', rfl⟩⟩
              · rename_i v hv
                intro h; cases h
                exact ⟨_, hv, Or.inr rfl⟩
              · intro h; cases h
        obtain ⟨l0, hLR, o, hw, hro⟩ := hexp
        rcases agreement S box add sub mul cmp eq neg Ctr hNegC host
          (fun g => (code g).map (·.arity)) (fun g as => wFuncN code host k g as) M
          hCarrier hBox hAdd hSub hMul hNeg hCmp hEq R (groupModel outer G k) hCallees
          (fun t g hg h tl sv htl hm => hCons t g hg k h tl sv htl hm)
          p.lctx p.body (paramsΓ p.sig.params) (argsEnv svs) true p.sig.ret
          l0 [] o hty (envTy_args hTs) hLR hw with
          ⟨sv, hev, hT, hres⟩ | hE
        rotate_left
        · rw [hbare'] at hE
          exact (esc_nil hE).elim
        have hm : groupModel outer G (k + 1) f svs = some sv := by
          rw [groupModel_member outer G hG]; exact hev
        rcases hro with ⟨l', st', rfl⟩ | rfl
        · obtain ⟨w, hst, hsv, _⟩ := hres
          simp only [List.cons.injEq] at hst
          rw [hst.1]
          exact ⟨sv, hm, hsv, hT⟩
        · obtain ⟨_, hsv⟩ := hres
          exact ⟨sv, hm, hsv, hT⟩
  intro f p hG
  obtain ⟨_, _, hhost, hcode⟩ := hMem f p hG
  exact ⟨hhost, by simp [hcode, (fnCodeAt_shape M f p).1, fnCode], fun fuel => core fuel f p hG⟩

end AverCert.Grammar
