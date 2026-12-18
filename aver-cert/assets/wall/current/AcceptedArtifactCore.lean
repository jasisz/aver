-- Lean-side artifact acceptance for the one plan grammar (statement schema 11).
--
-- A certificate declares its plans (`Manifest.fnPlans`), the module layout
-- (`Manifest.types`) and the runtime helper indices (`Subject`). This file
-- derives the obligations from them (`obligationsOf`: the wall computes the
-- code, the host wiring, the model and the policy axes), and states the byte
-- facts the acceptance checks: every plan's lowering IS the function's code
-- entry, every call goes to a planned function of the same or an earlier
-- group, the helper indices are the byte-pinned helpers, and the whole module
-- is accounted for.
import TypeTable
import GrammarTotal
import StringHelpers
import MapGetSound
import WasmSlice
import CertDecode
import ArithTemplateDerisk
import Wasip2Envelope

namespace AverCert.AcceptedArtifact
open AverCert.Schema
open CertPrelude
open AverCert.Grammar
open AverCert.TypeTable

/-- Exact whole-module direct-call closure claimed by the producer and
    independently recomputed from the artifact bytes. `roots` are precisely the
    certified obligation function indices; every other admitted member is
    explicitly classified as a helper. -/
structure ClosureClaim where
  roots    : List Nat
  helpers  : List Nat
  admitted : List Nat

/-- The checker-facing artifact data: the module bytes, the manifest, the
    optional wasip2 component envelope, and the direct-call closure claim. The
    plans live in the manifest alone. -/
structure ArtifactData where
  modBytes           : Nat
  modLen             : Nat
  manifest           : _root_.AverCert.Schema.Manifest
  wasip2ComponentEnvelope : Option _root_.AverCert.Wasip2Envelope.ComponentEnvelope
  closureFuel        : Nat
  closureClaim       : ClosureClaim

/-! ### The derived obligations

Nothing below is a producer choice: the host table, the code table, the model
and the policy axes are functions of the plans, the type table and the
subject. -/

/-- The List helpers' entries of the host table: each declared helper is its
    template, run by the wall (`ListHelpers.helperSem`); `contains` calls the
    Int or String equality contract function. -/
def helperAssoc (M : MCtx) (h : HostFns) : List (Nat × (Nat × (List WVal → Option WVal))) :=
  M.listHelpers.map fun x =>
    (x.2.2, (x.2.1.arity, _root_.AverCert.ListHelpers.helperSem M h.eq h.stringEq x.2.1 x.1))

/-- The `Bytes` helpers' entries of the host table: each declared helper is
    its template, run by the wall (`BytesHelpers.bytesSem`). -/
def bytesAssoc (M : MCtx) : List (Nat × (Nat × (List WVal → Option WVal))) :=
  M.bytesHelpers.map fun x => (x.2, (x.1.arity, _root_.AverCert.BytesHelpers.bytesSem M x.1))

def mapBodyFor (tt : TypeTable) (k v : Ty) (f : Nat) : Option MapBodyDecl :=
  if k = .int then
    (tt.mapBodies.find? fun x => decide (x.1 = v ∧ x.2.get = f)).map (·.2)
  else none

theorem mapBodyFor_some {tt : TypeTable} {k v : Ty} {f : Nat} {d : MapBodyDecl}
    (h : mapBodyFor tt k v f = some d) : k = .int ∧ (v, d) ∈ tt.mapBodies := by
  unfold mapBodyFor at h
  by_cases hk : k = .int
  · simp only [hk, ↓reduceIte, Option.map_eq_some_iff] at h
    obtain ⟨x, hx, rfl⟩ := h
    have hmem := List.mem_of_find?_eq_some hx
    have hp := List.find?_some hx
    simp only [decide_eq_true_eq] at hp
    obtain ⟨rfl, _⟩ := hp
    exact ⟨hk, hmem⟩
  · simp [hk] at h

def mapSem (M : MCtx) (tt : TypeTable) (h : HostFns) (k v : Ty) (f : Nat) :
    List WVal → Option WVal :=
  match mapBodyFor tt k v f with
  | some d => _root_.AverCert.MapHelpers.getSem M
      (_root_.AverCert.MapHelpers.layoutOf d) v
  | none => h.mapGet f

def mapAssoc (M : MCtx) (tt : TypeTable) (h : HostFns) :
    List (Nat × (Nat × (List WVal → Option WVal))) :=
  M.mapHelpers.map fun x => (x.2.2, (2, mapSem M tt h x.1 x.2.1 x.2.2))

/-- The host table an obligation runs against, as an association list keyed
    by role index: the wall's own `boxRef` at the box index, the contract
    functions at their role indices, and the trap-only function at the (never
    declared) negation index. -/
def hostAssoc (M : MCtx) (tt : TypeTable) (h : HostFns) :
    List (Nat × (Nat × (List WVal → Option WVal))) :=
  [(M.box, (1, boxRef M.carrier)), (M.add, (2, h.add)), (M.sub, (2, h.sub)),
   (M.mul, (2, h.mul)), (M.neg, (1, fun _ => none)), (M.cmp, (2, h.cmp)), (M.eq, (2, h.eq)),
   (M.concat, (1, h.stringConcat M.str)), (M.streq, (2, h.stringEq)),
   (M.toIndex, (1, h.toIndex)), (M.divmod, (3, h.divmod)), (M.bitwise, (3, h.bitwise)),
   (M.toI64Sat, (1, _root_.AverCert.ListHelpers.satSem M.carrier)),
   (M.fromInt, (1, _root_.AverCert.StringHelpers.fromIntSem M.carrier M.mag M.str)),
   (M.toI64Chk, (1, _root_.AverCert.BytesHelpers.chkSem M.carrier))] ++
  helperAssoc M h ++ bytesAssoc M ++ mapAssoc M tt h

def hostOf (M : MCtx) (tt : TypeTable) (h : HostFns) : HostTbl :=
  fun f => (hostAssoc M tt h).lookup f

/-- The role indices of a lowering context, in `hostAssoc` order. -/
def roleIndices (M : MCtx) : List Nat :=
  [M.box, M.add, M.sub, M.mul, M.neg, M.cmp, M.eq, M.concat, M.streq, M.toIndex, M.divmod,
   M.bitwise,
   M.toI64Sat, M.fromInt, M.toI64Chk] ++ M.listHelpers.map (·.2.2) ++
   M.bytesHelpers.map (·.2) ++ M.mapHelpers.map (·.2.2)

/-- The emitted code of every planned function: its plan's lowering. -/
def codeOf (M : MCtx) (fns : List FnEntry) : CodeTbl := fun f => (planOf fns f).map (fnCodeAt M f)

/-- The meaning of every planned function: ONE group model over all plans (at
    fuel `k + 1` a body runs with every callee at fuel `k`). -/
def modelOf (fns : List FnEntry) : Nat → Nat → List SVal → Option SVal :=
  groupModel (fun _ _ _ => none) (planOf fns)

/-- The members of call group `g`, as `(function index, plan)` pairs. -/
def groupMembers (fns : List FnEntry) (g : Nat) : List (Nat × FnPlan) :=
  (fns.filter (·.group == g)).map fun e => (e.funcIdx, e.plan)

/-- The policy axes of a planned function, from its group's termination check
    (`GrammarTotal.groupPolicy`): L3 with the canonical witness and the group's
    role when the check passes, L1 otherwise. Never a manifest flag. -/
def axesOf (fns : List FnEntry) (e : FnEntry) :
    Policy × Option TerminationWitness × TotalityRole :=
  groupPolicy (groupMembers fns e.group)

def obligationOf (s : Subject) (tt : TypeTable) (fns : List FnEntry) (e : FnEntry) :
    Obligation :=
  { name := e.name
    policy := (axesOf fns e).1
    termination? := (axesOf fns e).2.1
    totalityRole := (axesOf fns e).2.2
    carrier := (mctxOf s tt fns).carrier
    layout := mctxOf s tt fns
    code := codeOf (mctxOf s tt fns) fns
    host := fun h => hostOf (mctxOf s tt fns) tt h
    domain := fun S => _root_.AverCert.MapHelpers.BodyDomain S (mctxOf s tt fns) tt
    self := e.funcIdx
    sig := e.plan.sig
    model := fun fuel => modelOf fns fuel e.funcIdx }

/-- The certified obligations: one per claimed planned function, exported
    or not. -/
def obligationsOf (s : Subject) (tt : TypeTable) (fns : List FnEntry) : List Obligation :=
  (fns.filter (·.claimed)).map (obligationOf s tt fns)

/-! ### Calls -/

mutual
  /-- Every declared cons helper is a planned function whose plan is the
    wall's cons plan (`Grammar.isConsPlan`: its body is `consBody`), so a
    non-empty list literal calls a function whose meaning is `List.prepend`. -/
def consPinned (tt : TypeTable) (fns : List FnEntry) : Bool :=
  tt.listCons.all fun x =>
    match planOf fns x.2 with
    | some p => isConsPlan p
    | none => false

/-- The function indices a plan calls (`call` and `tailCall`). -/
  def callTargets : Expr → List Nat
    | .literal _ => []
    | .local _ => []
    | .let_ _ v body => callTargets v ++ callTargets body
    | .call (.fn f) args => f :: argsTargets args
    | .call _ args => argsTargets args
    | .tailCall f args => f :: argsTargets args
    | .binOp _ l r => callTargets l ++ callTargets r
    | .neg e => callTargets e
    | .ifThenElse c t e => callTargets c ++ callTargets t ++ callTargets e
    | .recordCreate _ fs => argsTargets fs
    | .project _ _ b => callTargets b
    | .match_ s arms => callTargets s ++ armsTargets arms
    | .construct _ _ args => argsTargets args
    | .interp parts => argsTargets parts
    | .list _ items => argsTargets items
    | .try_ e _ => callTargets e
    | .scope e => callTargets e
    | .intWord _ _ => []
    | .intCmp _ _ _ _ => []
  def argsTargets : List Expr → List Nat
    | [] => []
    | e :: es => callTargets e ++ argsTargets es
  def armsTargets : Arms → List Nat
    | .nil => []
    | .cons _ b rest => callTargets b ++ armsTargets rest
end

/-- S-4: every call of a plan targets a planned function of the same call
    group or of an earlier one. Two groups can therefore never vouch for each
    other, and a call to an unplanned index (a helper disguised as a callee,
    or any other function) declines. -/
def callsOrdered (fns : List FnEntry) (e : FnEntry) : Bool :=
  (callTargets e.plan.body).all fun t =>
    match entryOf fns t with
    | some e' => decide (e'.group ≤ e.group)
    | none => false

/-! ### Binding a plan to its function -/

def stringBytes (s : String) : _root_.AverCert.WasmSlice.ByteSeq :=
  s.toList.map Char.toNat

/-- The declared function type of the bound function is exactly the plan's
    signature, read through the layout. -/
def sigPinned (n len : Nat) (M : MCtx) (sig : Sig) (typeIdx : Nat) : Bool :=
  match sig.params.mapM (valTyD M), valTyD M sig.ret with
  | some ps, some r =>
      _root_.AverCert.WasmSlice.typeSectionMatches (_root_.AverCert.WasmSlice.checkFuncTypeExact ps [r]) n len
        typeIdx
  | _, _ => false

/-- The function a planned entry is bound to: the function at its declared
    function index, whose code entry must be EXACTLY `codeEntryBytes` of the
    plan (locals vector included). No name is read: an export of the function,
    if there is one, is accounted for separately (`exportsAccountedOf`). -/
def boundFunction (n len : Nat) (M : MCtx) (e : FnEntry) :
    Option _root_.AverCert.WasmSlice.FuncBinding :=
  match codeEntryBytes M e.funcIdx e.plan with
  | none => none
  | some bytes =>
      (_root_.AverCert.WasmSlice.funcBindingByFuncIndex n len e.funcIdx).filter
        (fun b => b.codeEntry == bytes)

/-- One planned function: its plan types at its signature, its lowering is
    the code entry of the function at its declared index, the declared
    function type is its signature, and its calls are ordered. -/
def entryAccepted (n len : Nat) (M : MCtx) (fns : List FnEntry) (e : FnEntry) : Bool :=
  planTyped M e.plan &&
  (match boundFunction n len M e with
   | some b => b.funcIdx == e.funcIdx && sigPinned n len M e.plan.sig b.typeIdx
   | none => false) &&
  callsOrdered fns e

/-! ### Host roles -/

/-- The declared function type of each present role at its index; an absent
    role (`TypeTable.absent`) has no function and is never called. -/
def roleTypePinned (n len : Nat) (idx : Nat) (params results : List _root_.CertDecode.ValType) : Bool :=
  if idx < 4294967296 then
    match _root_.AverCert.WasmSlice.funcBindingByFuncIndex n len idx with
    | some b =>
        _root_.AverCert.WasmSlice.typeSectionMatches
          (_root_.AverCert.WasmSlice.checkFuncTypeExact params results) n len b.typeIdx
    | none => false
  else true

def refN (i : Nat) : _root_.CertDecode.ValType := .ref 0x63 (Int.ofNat i)

/-- Every present helper declares exactly the function type its role fixes:
    `box` `i64 -> carrier`, the arithmetic helpers `carrier carrier -> carrier`,
    `cmp` / `eq` `carrier carrier -> i32`, `toIndex` `carrier -> i32`, String
    equality `$string $string -> i32`, and concatenation
    `Vector<String> -> $string`, whose result type is the one the obligation
    wires into its contract (`hostOf`), and Euclidean division
    `carrier carrier i32 -> carrier` (its body is pinned by template, its
    type here). -/
def roleTypesPinned (n len : Nat) (M : MCtx) : Bool :=
  let c := refN M.carrier
  roleTypePinned n len M.box [.numeric 0x7e] [c] &&
  roleTypePinned n len M.add [c, c] [c] &&
  roleTypePinned n len M.sub [c, c] [c] &&
  roleTypePinned n len M.mul [c, c] [c] &&
  roleTypePinned n len M.cmp [c, c] [.numeric 0x7f] &&
  roleTypePinned n len M.eq [c, c] [.numeric 0x7f] &&
  roleTypePinned n len M.toIndex [c] [.numeric 0x7f] &&
  roleTypePinned n len M.streq [refN M.str, refN M.str] [.numeric 0x7f] &&
  roleTypePinned n len M.concat [refN M.strVec] [refN M.str] &&
  roleTypePinned n len M.divmod [c, c, .numeric 0x7f] [c] &&
  roleTypePinned n len M.bitwise [c, c, .numeric 0x7f] [c]

/-- Role indices are pairwise distinct and distinct from every planned
    function, so the host table resolves each role to its own contract and no
    planned function is a helper. Planned indices are unique. -/
def indicesDistinct (M : MCtx) (fns : List FnEntry) : Bool :=
  decide (roleIndices M ++ fns.map (·.funcIdx)).Nodup

/-! ### Helper bodies -/

/-- Body bytes of the defined function at absolute wasm function index `idx`
    (the import base is applied before indexing the code section), or `none`
    when `idx` is not a defined-function index. The bytes are the code entry
    WITHOUT its leading size-LEB — the locals vector followed by the
    instruction body — matching exactly what `arithHelperBody` synthesizes.
    `codeLocs` isolates each entry (`entryN`, `entryLen`, size-LEB included);
    re-reading that size LEB yields the locals+body region as `esz` bytes. -/
def bodyBytesAtFuncIndex (n len idx : Nat) : Option (List Nat) :=
  match _root_.CertDecode.funcImportBase n len, _root_.CertDecode.codeLocs n len with
  | some nimp, some locs =>
      if nimp ≤ idx then
        match locs[idx - nimp]? with
        | some loc =>
            match _root_.CertDecode.readU loc.entryN loc.entryLen with
            | some (esz, bodyN, _) => some (_root_.CertDecode.takeBytes esz bodyN)
            | none => none
        | none => none
      else none
  | _, _ => none

/-- The function type of the `List<t>` helper of role `r`: the cons struct
    reference for a list, `i64` for a count or a length, `i32` for a Bool,
    and the element's value type for the needle of `contains`. -/
def helperSig (M : MCtx) (r : ListRole) (t : Ty) :
    Option (List _root_.CertDecode.ValType × List _root_.CertDecode.ValType) :=
  let l := refN (M.listStruct t)
  let i64 : _root_.CertDecode.ValType := .numeric 0x7e
  match r with
  | .len => some ([l], [i64])
  | .reverse => some ([l], [l])
  | .concat => some ([l, l], [l])
  | .take | .drop => some ([l, i64], [l])
  | .contains =>
      match t with
      | .int => some ([l, refN M.carrier], [.numeric 0x7f])
      | .string => some ([l, refN M.str], [.numeric 0x7f])
      | .bool => some ([l, .numeric 0x7f], [.numeric 0x7f])
      | _ => none

/-- The function type of the `Bytes` helper of role `r`: the packed array
    reference, the `List<Int>` cons struct for `pack` / `unpack`, and `i64`
    for a count. -/
def bytesSig (M : MCtx) (r : BytesRole) :
    List _root_.CertDecode.ValType × List _root_.CertDecode.ValType :=
  let b := refN M.bytesArr
  let l := refN (M.listStruct .int)
  match r with
  | .pack => ([l], [b])
  | .unpack => ([b], [l])
  | .concat => ([b, b], [b])
  | .take | .drop => ([b, .numeric 0x7e], [b])

/-- Every declared `Bytes` helper, and `__aint_to_i64_checked` when declared,
    is pinned by TEMPLATE equality to the wall's template
    (`BytesHelpers.bBodyBytes` of `BytesHelpers.bytesCode`), with the function
    type its role fixes. The template is also what the host table runs
    (`BytesHelpers.bytesSem`). -/
def bytesHelpersPinnedWith (bodyAt : Nat → Option (List Nat))
    (tyOk : Nat → List _root_.CertDecode.ValType → List _root_.CertDecode.ValType → Bool)
    (M : MCtx) : Bool :=
  M.bytesHelpers.all (fun x =>
    (_root_.AverCert.BytesHelpers.bBodyBytes M (_root_.AverCert.BytesHelpers.bytesCode M x.1)).any
        (fun b => bodyAt x.2 == some b) &&
    tyOk x.2 (bytesSig M x.1).1 (bytesSig M x.1).2) &&
  (decide (4294967296 ≤ M.toI64Chk) ||
    ((_root_.AverCert.BytesHelpers.bBodyBytes M
        (_root_.AverCert.BytesHelpers.chkCode M.carrier)).any
        (fun b => bodyAt M.toI64Chk == some b) &&
      tyOk M.toI64Chk [refN M.carrier] [.numeric 0x7e]))

/-- Every declared List helper, and `__aint_to_i64_sat` when declared, is
    pinned by TEMPLATE equality: its code body is exactly the bytes of the
    wall's template for its role and instantiation
    (`ListHelpers.hBodyBytes`), and its function type is the one its role
    fixes. The template is also what the host table runs
    (`ListHelpers.helperSem`), so the pinned bytes and the proved meaning are
    of the same instruction tree. The `Bytes` helpers are pinned with them
    (`bytesHelpersPinnedWith`). -/
def listHelpersPinnedWith (bodyAt : Nat → Option (List Nat))
    (tyOk : Nat → List _root_.CertDecode.ValType → List _root_.CertDecode.ValType → Bool)
    (M : MCtx) : Bool :=
  M.listHelpers.all (fun x =>
    ((_root_.AverCert.ListHelpers.helperCode M x.2.1 x.1).bind
        (_root_.AverCert.ListHelpers.hBodyBytes M)).any (fun b => bodyAt x.2.2 == some b) &&
    (helperSig M x.2.1 x.1).any (fun p => tyOk x.2.2 p.1 p.2)) &&
  (decide (4294967296 ≤ M.toI64Sat) ||
    ((_root_.AverCert.ListHelpers.hBodyBytes M (_root_.AverCert.ListHelpers.satCode M.carrier)).any
        (fun b => bodyAt M.toI64Sat == some b) &&
      tyOk M.toI64Sat [refN M.carrier] [.numeric 0x7e])) &&
  (decide (4294967296 ≤ M.fromInt) ||
    ((_root_.AverCert.BytesHelpers.bBodyBytes M
        (_root_.AverCert.StringHelpers.fromIntCode M.carrier M.mag M.str)).any
        (fun b => bodyAt M.fromInt == some b) &&
      tyOk M.fromInt [refN M.carrier] [refN M.str])) &&
  bytesHelpersPinnedWith bodyAt tyOk M

/-- `listHelpersPinnedWith` over the module's code and type sections. -/
def listHelpersPinned (n len : Nat) (M : MCtx) : Bool :=
  listHelpersPinnedWith (bodyBytesAtFuncIndex n len) (roleTypePinned n len) M

/-- Map lookup remains an explicit runtime contract, but its declared helper
    index is byte-bound to the exact `Map<K,V> × K → Option<V>` function
    type used by the emitted call. -/
def mapHelperTypesPinned (n len : Nat) (M : MCtx) : Bool :=
  M.mapHelpers.all fun x =>
    match valTyD M (.map x.1 x.2.1), valTyD M x.1, valTyD M (.option x.2.1) with
    | some m, some k, some o => roleTypePinned n len x.2.2 [m, k] [o]
    | _, _, _ => false

def mapLayout (d : MapBodyDecl) : _root_.AverCert.MapHelpers.Layout :=
  { mapTy := d.mapTy, diffTy := d.diffTy, keysTy := d.keysTy, valuesTy := d.valuesTy,
    hashesTy := d.hashesTy, keyBox := d.keyBox, optionTy := d.optionTy,
    carrier := d.carrier, magnitude := d.magnitude, get := d.get, reroot := d.reroot,
    keyHash := d.keyHash, intHash := d.intHash, keyEq := d.keyEq, intEq := d.intEq }

/-- Full byte and function-type pins for the Milestone-A dependency cone.
    Reroot is signature-pinned because the get template names it, while its
    body is outside the null-diff execution domain. All other bodies are exact
    wall templates and no two dependency roles may alias. -/
def mapBodyPinnedWith (bodyAt : Nat → Option (List Nat))
    (tyOk : Nat → List _root_.CertDecode.ValType → List _root_.CertDecode.ValType → Bool)
    (M : MCtx) (v : Ty) (d : MapBodyDecl) : Bool :=
    let L := mapLayout d
    natNodup [d.get, d.reroot, d.keyHash, d.intHash, d.keyEq, d.intEq] &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.getCode M L v)).any
      (fun b => bodyAt d.get == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.hashWrapper L)).any
      (fun b => bodyAt d.keyHash == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.intHashCode L)).any
      (fun b => bodyAt d.intHash == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.eqWrapper L)).any
      (fun b => bodyAt d.keyEq == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.intEqCode L)).any
      (fun b => bodyAt d.intEq == some b) &&
    tyOk d.get [refN d.mapTy, refN d.carrier] [refN d.optionTy] &&
    tyOk d.reroot [refN d.mapTy] [refN d.mapTy] &&
    tyOk d.keyHash [refN d.carrier] [.numeric 0x7f] &&
    tyOk d.intHash [refN d.carrier] [.numeric 0x7f] &&
    tyOk d.keyEq [refN d.carrier, refN d.carrier] [.numeric 0x7f] &&
    tyOk d.intEq [refN d.carrier, refN d.carrier] [.numeric 0x7f]

def mapBodiesPinnedWith (bodyAt : Nat → Option (List Nat))
    (tyOk : Nat → List _root_.CertDecode.ValType → List _root_.CertDecode.ValType → Bool)
    (M : MCtx) (tt : TypeTable) : Bool :=
  tt.mapBodies.all fun x => mapBodyPinnedWith bodyAt tyOk M x.1 x.2

def mapBodyPinned (n len : Nat) (M : MCtx) (v : Ty) (d : MapBodyDecl) : Bool :=
    let L := mapLayout d
    natNodup [d.get, d.reroot, d.keyHash, d.intHash, d.keyEq, d.intEq] &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.getCode M L v)).any
      (fun b => bodyBytesAtFuncIndex n len d.get == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.hashWrapper L)).any
      (fun b => bodyBytesAtFuncIndex n len d.keyHash == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.intHashCode L)).any
      (fun b => bodyBytesAtFuncIndex n len d.intHash == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.eqWrapper L)).any
      (fun b => bodyBytesAtFuncIndex n len d.keyEq == some b) &&
    (_root_.AverCert.MapHelpers.Code.bytes M (_root_.AverCert.MapHelpers.intEqCode L)).any
      (fun b => bodyBytesAtFuncIndex n len d.intEq == some b) &&
    roleTypePinned n len d.get [refN d.mapTy, refN d.carrier] [refN d.optionTy] &&
    roleTypePinned n len d.reroot [refN d.mapTy] [refN d.mapTy] &&
    roleTypePinned n len d.keyHash [refN d.carrier] [.numeric 0x7f] &&
    roleTypePinned n len d.intHash [refN d.carrier] [.numeric 0x7f] &&
    roleTypePinned n len d.keyEq [refN d.carrier, refN d.carrier] [.numeric 0x7f] &&
    roleTypePinned n len d.intEq [refN d.carrier, refN d.carrier] [.numeric 0x7f]

def mapBodiesPinned (n len : Nat) (M : MCtx) (tt : TypeTable) : Bool :=
  tt.mapBodies.all fun x => mapBodyPinned n len M x.1 x.2

/-- One declared arith role pinned by TEMPLATE equality: the real code-section
    body at the declared function index equals the canonical helper body
    synthesized from the declared indices alone (`arithHelperBody`). An unbound
    role (`none`) is vacuously pinned — no claim can cite an absent role, so no
    plan can use it. No byte is scanned to DISCOVER a role; a wrong declaration
    synthesizes the wrong bytes and fails this equality. -/
def arithRoleCheck (n len : Nat) (role : _root_.ArithTemplateDerisk.ArithRole)
    (idx? : Option Nat) (p : _root_.ArithTemplateDerisk.ArithHostParams) : Bool :=
  match idx? with
  | none => true
  | some idx =>
      bodyBytesAtFuncIndex n len idx == some (_root_.ArithTemplateDerisk.arithHelperBody role p)

/-- The whole-module arith host-role pin — declare-and-confirm, no fingerprint.
    A byte-provably carrierless module (`__rt_aint_from_i64` export absent)
    declares no table and no params. A carriered module declares both, and every
    declared role index is pinned to its canonical helper body by template
    equality. The three-state consistency between presence of the helper export
    and presence of the declaration is preserved: mixing `some`/`none` across the
    table and params fails closed. No byte scan DISCOVERS a role here: the
    module-wide arith scanner that predated this pin has been deleted from the
    wall rather than left in place as an unreachable decoder.

    A declared table also has to name a carrier that the TYPE SECTION shows:
    `carrierState n len = some (some p.carrier)`. Every other conjunct here reads
    the export section, the code section, or nothing at all, so without this one
    `p.carrier` would be a free index spliced only into the helper bodies the
    wall synthesizes. The type table pins its own carrier declaration to the
    same decoder (`TypeTable.carrierConfirmed`), so the helper bodies and the
    plans' representation agree about where the carrier lives.

    `box`, `toIndex` and `cmp` carry a SECOND pin, to their runtime export
    names (#736 for `box`), and both pins are kept because they constrain
    different things. The name equality says at WHICH INDEX the role may be
    declared; the template equality says WHICH BYTES sit there. Only the name
    equality has any force on a `none` declaration, since `arithRoleCheck` is
    vacuous on `none` by design — dropping it would turn "this module exports no
    `__aint_to_index`" from a byte-proved fact into a producer's free choice.
    Conversely only the template equality constrains the code at an
    honestly-named export, which the name equality never reads.

    The `toIndex` pins are load-bearing, not decorative: the fused vector-read
    lowering calls an ABSTRACT contract function at the declared index and never
    interprets that function's body, so without them a package could declare
    any same-signature function as the index helper and certify a law the bytes
    do not satisfy. `none` on both sides is the honest reading for a carriered
    module that exports no `__aint_to_index`; a claim citing the role then fails
    to match, because `Subject.hostRoles` binds it to `none`.

    The comparison helper `cmp` inherits that argument word for word — a
    comparison also calls an abstract contract at a declared index.

    The equality helper `eq` is pinned by TEMPLATE only, like `add`, `sub` and
    `mul`. The emitter exports `__aint_eq` only when some user code path marks
    it live, while an Int literal `match` calls it all the same, so a name pin
    would decline every such module. Dropping the name pin keeps everything the
    pins establish: a `some` declaration must sit on a function whose body IS
    the equality template (so the three-way helper, whose body differs, can
    never be declared as `eq`, and `cmp` stays name-bound), and a `none`
    declaration lowers every call to `eq` to `absent 7`, which no code entry
    encodes, so a plan citing an undeclared `eq` declines.

    What none of this establishes: the template equality identifies the code
    behind a role, never its meaning. The add/sub/mul/box/index-extraction and
    comparison contracts stay explicit hypotheses of `Obligation.holds` and stay
    disclosed by `ClaimAxes`. Pinning bytes narrows the artifact, not the
    trusted-computing base. -/
def arithTableCheck (n len : Nat) (roles? : Option _root_.CertDecode.AddSub.Roles)
    (params? : Option _root_.ArithTemplateDerisk.ArithHostParams) : Bool :=
  match roles?, params? with
  | none, none => _root_.CertDecode.AddSub.carrierHelperAbsent n len
  | some roles, some p =>
      !_root_.CertDecode.AddSub.carrierHelperAbsent n len &&
      (_root_.CertDecode.carrierState n len == some (some p.carrier)) &&
      (roles.box == _root_.CertDecode.AddSub.boxIdx n len) &&
      (roles.toIndex == _root_.CertDecode.AddSub.toIndexIdx n len) &&
      (roles.cmp == _root_.CertDecode.AddSub.cmpIdx n len) &&
      _root_.ArithTemplateDerisk.checkArithHostParams p &&
      arithRoleCheck n len .box roles.box p &&
      arithRoleCheck n len .toIndex roles.toIndex p &&
      arithRoleCheck n len .add roles.add p &&
      arithRoleCheck n len .sub roles.sub p &&
      arithRoleCheck n len .mul roles.mul p &&
      arithRoleCheck n len .cmp roles.cmp p &&
      arithRoleCheck n len .eq roles.eq p &&
      arithRoleCheck n len .divmod roles.divmod p &&
      arithRoleCheck n len .bitwise roles.bitwise p
  | _, _ => false

/-- Bind the declared host-role table and arith indices to the module bytes by
    TEMPLATE equality. Replaces the earlier byte-fingerprint decode: the
    certificate DECLARES which function index carries each helper (plus the
    carrier/limb/sub-routine indices the bodies mention) and the wall
    SYNTHESIZES the canonical helper body from that declaration and pins the real
    code bytes equal to it. `box`, `toIndex` and `cmp` stay name-bound as
    well, and the carrierless class stays proved by the absent
    `__rt_aint_from_i64` export (#736 intact). -/
def decodedHostRoleTable (artifact : ArtifactData) : Prop :=
  arithTableCheck artifact.modBytes artifact.modLen
    artifact.manifest.subject.hostRoleTable artifact.manifest.subject.arithParams = true

/-- Decode every String.eq/String.concat role exactly once for the whole module.
    Unlike add/sub, the result is a list because every matching function is
    classified independently; duplicate roles at distinct indices are retained. -/
def decodedStringHostRoles (artifact : ArtifactData) : Prop :=
  _root_.CertDecode.StringHost.roleTable artifact.modBytes artifact.modLen =
    some artifact.manifest.subject.stringHostRoles


/-! ### Whole-module interface accounting and certified-closure isolation -/

/-- Distinct byte sequences, decided on their numeric keys (`WasmSlice.seqKey`,
    injective). -/
def byteSeqListNodup (xs : List _root_.AverCert.WasmSlice.ByteSeq) : Bool :=
  match _root_.AverCert.WasmSlice.seqKeys xs with
  | some keys => _root_.AverCert.WasmSlice.natListNodup keys
  | none => false

/-- Distinct Strings, decided on their code points (`stringBytes` is
    injective): ordering two Strings in the kernel re-encodes both. -/
def stringListNodup (xs : List String) : Bool :=
  byteSeqListNodup (xs.map stringBytes)

def lowerHexByte (byte : Nat) : Bool :=
  (decide (48 ≤ byte) && decide (byte ≤ 57)) ||
  (decide (97 ≤ byte) && decide (byte ≤ 102))

def customCapabilityModuleTail : Nat → _root_.AverCert.WasmSlice.ByteSeq → Bool
  | count, 45 :: 99 :: hash =>
      decide (0 < count) && count % 2 == 0 && hash.length == 64 &&
        hash.all lowerHexByte
  | count, byte :: rest =>
      lowerHexByte byte && customCapabilityModuleTail (count + 1) rest
  | _, [] => false

/-- Contract-derived raw wasm-gc imports are opaque capabilities, admitted
    only under the compiler's injective UTF-8-hex namespace. The complete
    contract hash is transport identity; the manifest and import-section fold
    still pin the exact pair byte-for-byte. -/
def customCapabilityImport (capability : String × String) : Bool :=
  let modulePrefix := stringBytes "aver:user/cap-n"
  let operationPrefix := stringBytes "op-n"
  let moduleBytes := stringBytes capability.1
  let operationBytes := stringBytes capability.2
  let operationTail := operationBytes.drop operationPrefix.length
  modulePrefix.isPrefixOf moduleBytes &&
  customCapabilityModuleTail 0 (moduleBytes.drop modulePrefix.length) &&
  operationPrefix.isPrefixOf operationBytes &&
  !operationTail.isEmpty && operationTail.length % 2 == 0 &&
  operationTail.all lowerHexByte

/-- The function indices of the certified obligations. -/
def claimedIndices (manifest : _root_.AverCert.Schema.Manifest) : List Nat :=
  manifest.obligations.map (fun obligation => obligation.self)

/-- Every certified obligation's function index with its label's bytes. -/
def claimedLabels (manifest : _root_.AverCert.Schema.Manifest) :
    List (Nat × _root_.AverCert.WasmSlice.ByteSeq) :=
  manifest.obligations.map (fun obligation => (obligation.self, stringBytes obligation.name))

/-- The label of the obligation at function index `idx`, if there is one. -/
def labelAt (manifest : _root_.AverCert.Schema.Manifest) (idx : Nat) : Option String :=
  (manifest.obligations.find? (fun obligation => obligation.self == idx)).map
    (fun obligation => obligation.name)

def declaredUncertifiedNames
    (manifest : _root_.AverCert.Schema.Manifest) : List _root_.AverCert.WasmSlice.ByteSeq :=
  manifest.subject.declaredUncertified.map (fun entry => stringBytes entry.1)

/-- An export entry keyed for the accounting: its name's numeric key
    (`WasmSlice.seqKey`), kind and index. -/
structure ExportKey where
  name : Nat
  kind : Nat
  idx : Nat

def exportEntryKey (entry : _root_.AverCert.WasmSlice.ExportEntry) : Option ExportKey :=
  (_root_.AverCert.WasmSlice.seqKey entry.name).map (fun name => ⟨name, entry.kind, entry.idx⟩)

/-- One export entry is accounted for. A function export (kind 0) of a
    claimed function's index must carry that function's label as its name:
    a host calls a certified function through an export, and the name it
    calls is the one the report credits. Any other export must be declared
    uncertified. A certified function need not be exported at all. -/
def exportEntryAccounted (claimed : List (Nat × _root_.AverCert.WasmSlice.ByteSeq))
    (claimedIndex : Std.TreeSet Nat) (declaredIndex : Std.TreeSet Nat) (entry : ExportKey) :
    Bool :=
  if entry.kind == 0 && claimedIndex.contains entry.idx then
    claimed.any (fun c =>
      c.1 == entry.idx && _root_.AverCert.WasmSlice.seqKey c.2 == some entry.name)
  else declaredIndex.contains entry.name

/-- Every byte-derived module export is accounted for
    (`exportEntryAccounted`): it points at a claimed function under that
    function's label, or it is declared uncertified. The claimed labels are
    distinct (two certified functions never share the name a host calls), and
    no label of a claimed function is declared uncertified, so no export carrying a certified
    function's name can stand in for it, of whatever kind and wherever it
    points. The export names are distinct, and the declared
    list is duplicate-free and has no phantom name absent from the export
    section. Names are compared through their numeric keys, which identify
    them exactly (`seqKey_inj`); a name without a key fails the check. -/
def exportsAccountedOf (modBytes modLen : Nat)
    (claimed : List (Nat × _root_.AverCert.WasmSlice.ByteSeq))
    (declared : List _root_.AverCert.WasmSlice.ByteSeq) : Bool :=
  match _root_.AverCert.WasmSlice.enumExports modBytes modLen with
  | none => false
  | some actual =>
      match actual.mapM exportEntryKey, _root_.AverCert.WasmSlice.seqKeys declared,
          _root_.AverCert.WasmSlice.seqKeys (claimed.map (·.2)) with
      | some actual, some declared, some labels =>
          let actualNames := actual.map (fun entry => entry.name)
          let actualNameIndex := _root_.AverCert.WasmSlice.orderedSet actualNames
          let declaredIndex := _root_.AverCert.WasmSlice.orderedSet declared
          let claimedIndex := _root_.AverCert.WasmSlice.orderedSet (claimed.map (·.1))
          _root_.AverCert.WasmSlice.natListNodup actualNames &&
          _root_.AverCert.WasmSlice.natListNodup declared &&
          _root_.AverCert.WasmSlice.natListNodup labels &&
          labels.all (fun k => !declaredIndex.contains k) &&
          actual.all (exportEntryAccounted claimed claimedIndex declaredIndex) &&
          declared.all actualNameIndex.contains
      | _, _, _ => false

def exportsAccounted (artifact : ArtifactData) : Bool :=
  exportsAccountedOf artifact.modBytes artifact.modLen
    (claimedLabels artifact.manifest) (declaredUncertifiedNames artifact.manifest)

/-! #### Names as character lists

The kernel has no fast path for String literals: `stringBytes` of a literal
rebuilds its UTF-8 bytes, in time quadratic in its length, and a large
module's accounting converts hundreds of names. A literal is definitionally
`String.ofList` of its characters, which the kernel checks without building
bytes, so a package states its names as character lists once (by `rfl`) and
the lemmas below turn every `stringBytes` of them into the code-point lists
of those characters. -/

theorem stringBytes_ofList (c : List Char) : stringBytes (String.ofList c) = c.map Char.toNat := by
  simp [stringBytes, String.toList_ofList]

theorem declaredUncertifiedNames_of_chars {m : _root_.AverCert.Schema.Manifest} (ds : List (List Char))
    (h : m.subject.declaredUncertified.map (·.1) = ds.map String.ofList) :
    declaredUncertifiedNames m = ds.map (List.map Char.toNat) := by
  have := congrArg (List.map stringBytes) h
  simp only [List.map_map, Function.comp_def, stringBytes_ofList] at this
  exact this

/-- `exportsAccounted`, with the declared names given as character lists. -/
theorem exportsAccounted_of_chars (artifact : ArtifactData) (ds : List (List Char))
    (hd : artifact.manifest.subject.declaredUncertified.map (·.1) = ds.map String.ofList)
    (h : exportsAccountedOf artifact.modBytes artifact.modLen (claimedLabels artifact.manifest)
      (ds.map (List.map Char.toNat)) = true) :
    exportsAccounted artifact = true := by
  unfold exportsAccounted
  rw [declaredUncertifiedNames_of_chars ds hd]
  exact h

def capabilityBytes (capability : String × String) :
    _root_.AverCert.WasmSlice.ByteSeq × _root_.AverCert.WasmSlice.ByteSeq :=
  (stringBytes capability.1, stringBytes capability.2)

/-- The manifest capability list is exact (including import order), contains no
    duplicates, and every import is either in the finite standard registry for
    the manifest target or in the exact contract-derived custom-capability
    namespace. Non-capability and malformed imports therefore fail here. -/
def importsWithinCapabilities (artifact : ArtifactData) : Bool :=
  let declared := artifact.manifest.subject.capabilities
  stringListNodup (declared.map (fun capability => capability.1 ++ "." ++ capability.2)) &&
  declared.all (fun capability =>
    (_root_.AverCert.Schema.capabilityRegistryForTarget artifact.manifest.subject.target).contains capability ||
      customCapabilityImport capability) &&
  match _root_.AverCert.WasmSlice.enumImportNames artifact.modBytes artifact.modLen with
  | some actual => actual == declared.map capabilityBytes
  | none => false

/-- The manifest declares absence/presence and, when present, the exact start
    function index read from section 8. -/
def startAccounted (artifact : ArtifactData) : Bool :=
  _root_.AverCert.WasmSlice.startFuncIndex artifact.modBytes artifact.modLen ==
    some artifact.manifest.subject.start

/-- One union closure over all certified roots. Closure of a union is the union
    of each root's closure, while scanning shared helpers only once. The exact
    admitted set is partitioned into certified roots and helpers; imports and
    rejected opcodes make `closureFold` return `none`. Shared memory is rejected
    as a declaration-level hidden channel. -/
def closureIsolation (artifact : ArtifactData) : Bool :=
  let claim := artifact.closureClaim
  let certified := artifact.manifest.obligations.map (fun obligation => obligation.self)
  _root_.AverCert.WasmSlice.natListNodup claim.roots &&
  _root_.AverCert.WasmSlice.natListNodup claim.helpers &&
  _root_.AverCert.WasmSlice.natListNodup claim.admitted &&
  _root_.AverCert.WasmSlice.natSetEq claim.roots certified &&
  claim.roots.all (fun root => !_root_.AverCert.WasmSlice.natMem root claim.helpers) &&
  _root_.AverCert.WasmSlice.natSetEq claim.admitted (claim.roots ++ claim.helpers) &&
  _root_.AverCert.WasmSlice.noSharedMemory artifact.modBytes artifact.modLen &&
  match _root_.AverCert.WasmSlice.closureFold artifact.modBytes artifact.modLen
      artifact.closureFuel claim.roots [] with
  | some actual => _root_.AverCert.WasmSlice.natSetEq actual claim.admitted
  | none => false

def acceptedWholeModule (artifact : ArtifactData) : Prop :=
  _root_.CertDecode.moduleFramingValid artifact.modBytes artifact.modLen = true ∧
  exportsAccounted artifact = true ∧
  importsWithinCapabilities artifact = true ∧
  startAccounted artifact = true ∧
  closureIsolation artifact = true


/-! ### The plans against the bytes -/

/-- Every byte fact about the plans: role and planned indices distinct, every
    planned function bound to its code entry (and signature, and ordered
    calls), the type table confirmed against the type section, every string
    literal against its data segment, and every present helper's declared
    type. Last, the declarations are well formed (`TypeTable.declsWellFormed`):
    `eqref` only on the subject scratch, no newtype cycle, and every declared
    type and every signature type inhabited, so no obligation is vacuous
    (`AcceptanceSoundness.accepted_nonvacuous`). -/
def plansAccepted (artifact : ArtifactData) : Bool :=
  let m := artifact.manifest
  let M := mctxOf m.subject m.types m.fnPlans
  indicesDistinct M m.fnPlans &&
  m.fnPlans.all (entryAccepted artifact.modBytes artifact.modLen M m.fnPlans) &&
  typeTableConfirmed artifact.modBytes artifact.modLen m.subject m.types m.fnPlans &&
  dataConfirmed artifact.modBytes artifact.modLen m.subject m.types m.fnPlans &&
  roleTypesPinned artifact.modBytes artifact.modLen M &&
  declsWellFormed m.subject m.types m.fnPlans &&
  consPinned m.types m.fnPlans &&
  listHelpersPinned artifact.modBytes artifact.modLen M &&
  mapHelperTypesPinned artifact.modBytes artifact.modLen M &&
  mapBodiesPinned artifact.modBytes artifact.modLen M m.types

/-- The conjuncts of `plansAccepted` other than the per-entry checks. A
    package proves the per-entry checks in chunks, one declaration each, so
    that no single kernel check walks every plan of a large module. -/
def plansAcceptedRest (artifact : ArtifactData) : Bool :=
  let m := artifact.manifest
  let M := mctxOf m.subject m.types m.fnPlans
  indicesDistinct M m.fnPlans &&
  typeTableConfirmed artifact.modBytes artifact.modLen m.subject m.types m.fnPlans &&
  dataConfirmed artifact.modBytes artifact.modLen m.subject m.types m.fnPlans &&
  roleTypesPinned artifact.modBytes artifact.modLen M &&
  declsWellFormed m.subject m.types m.fnPlans &&
  consPinned m.types m.fnPlans &&
  listHelpersPinned artifact.modBytes artifact.modLen M &&
  mapHelperTypesPinned artifact.modBytes artifact.modLen M &&
  mapBodiesPinned artifact.modBytes artifact.modLen M m.types

theorem plansAccepted_of_parts (artifact : ArtifactData)
    (hall : artifact.manifest.fnPlans.all
      (entryAccepted artifact.modBytes artifact.modLen
        (mctxOf artifact.manifest.subject artifact.manifest.types artifact.manifest.fnPlans)
        artifact.manifest.fnPlans) = true)
    (hrest : plansAcceptedRest artifact = true) : plansAccepted artifact = true := by
  simp only [plansAcceptedRest, Bool.and_eq_true] at hrest
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨ha, hc⟩, hd⟩, he⟩, hf⟩, hg⟩, hl⟩, hm⟩, hn⟩ := hrest
  simp only [plansAccepted, Bool.and_eq_true]
  exact ⟨⟨⟨⟨⟨⟨⟨⟨⟨ha, hall⟩, hc⟩, hd⟩, he⟩, hf⟩, hg⟩, hl⟩, hm⟩, hn⟩

/-- The manifest's obligations are exactly the ones the wall derives from its
    plans: no obligation field is producer data. -/
def obligationsDerived (artifact : ArtifactData) : Prop :=
  artifact.manifest.obligations =
    obligationsOf artifact.manifest.subject artifact.manifest.types artifact.manifest.fnPlans

def artifactCoreBytes (artifact : ArtifactData) : _root_.AverCert.Wasip2Envelope.ByteSeq :=
  _root_.AverCert.Wasip2Envelope.ComponentEnvelope.bytes artifact.modBytes artifact.modLen

/-- Check a single wasip2 envelope declaration against delivered component bytes
    and the already-selected core module bytes. The split is length-driven only:
    it never parses component syntax or searches for a core module. -/
def wasip2EnvelopeAccepted
    (env : _root_.AverCert.Wasip2Envelope.ComponentEnvelope)
    (componentBytes componentLen modBytes modLen : Nat) : Bool :=
  env.embeddedCoreModuleLen != 0 &&
  componentLen == env.prefixLen + env.embeddedCoreModuleLen + env.suffixLen &&
  match env.split componentBytes componentLen with
  | some (_, core, _) =>
      core == _root_.AverCert.Wasip2Envelope.ComponentEnvelope.bytes modBytes modLen
  | none => false

/-- Bind the target artifact bytes to the core module bytes used by the existing
    wasm decoders.  For wasm-gc, the delivered artifact is the core module.  For
    wasip2, the delivered artifact is a component and the manifest-declared
    prefix/core/suffix lengths must split that component so that its embedded
    core byte sequence is exactly `artifact.modBytes`.  No component syntax is
    parsed here. -/
def artifactEnvelopeAccepted
    (componentBytes componentLen : Nat) (artifact : ArtifactData) : Bool :=
  match artifact.wasip2ComponentEnvelope with
  | none =>
      artifact.manifest.subject.target == expectedWasmGcArtifactTarget &&
      artifact.manifest.subject.abi == expectedRuntimeAbiWasmGc &&
      componentBytes == artifact.modBytes &&
      componentLen == artifact.modLen
  | some env =>
      artifact.manifest.subject.target == expectedWasip2ArtifactTarget &&
      artifact.manifest.subject.abi == expectedRuntimeAbiWasip2 &&
      wasip2EnvelopeAccepted env componentBytes componentLen artifact.modBytes artifact.modLen

def expectedArtifactRoot : String :=
  "AverCert.Artifact.certificate"

def subjectMatchesArtifactRoot (artifact : ArtifactData) : Prop :=
  artifact.manifest.subject.artifactRoot = expectedArtifactRoot


end AverCert.AcceptedArtifact
