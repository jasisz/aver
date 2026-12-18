//! The one-grammar plan printer: an optimized MIR function (exactly the tree
//! the wasm-gc MIR emitter consumed, in the same compile) printed 1:1 as a
//! `Grammar.FnPlan` (`aver_cert::FnPlan`).
//!
//! The printer is mechanical. Every admitted `MirExpr` node becomes the
//! grammar node of the same name with the same children; every other node,
//! pattern or type declines the whole function with the MIR node's name as
//! the reason. It makes no lowering choice: the wall's `GrammarLower` makes
//! those from the printed tree, and the producer checks the result against the
//! emitted code entry before anything is rendered.
//!
//! Types are printed through the emitter's own type registry (the same
//! indices the emitter wrote), into one module-wide type table whose type ids
//! the plans cite. The wall confirms every table entry against the type and
//! data sections; nothing the printer states is trusted.

use std::collections::HashMap;

use aver_cert::{
    FnPlan, ModulePlans, PLAN_NO_SLOT, PlanBinOp, PlanBitwise, PlanBuiltin, PlanBytesRole,
    PlanCallee, PlanCtor, PlanExpr, PlanIntrinsic, PlanLazy, PlanListRole, PlanLit, PlanMapBody,
    PlanPat, PlanPick, PlanRecordDecl, PlanSumDecl, PlanTy, PlanTypeTable, PlanWLeaf, PlanWTree,
    PlannedFn,
};

use crate::ast::{BinOp, Literal, Spanned};
use crate::ir::hir::{BuiltinCtor, BuiltinIntrinsic, ResolvedFnDef};
use crate::ir::mir::{
    IntWordNode, IntWordOp, MirCallee, MirCtor, MirExpr, MirFn, MirPattern, MirStrPart,
};
use crate::ir::{BuiltinId, CtorId, FnId};

/// A user sum as the emitter laid it out: its root struct and, per
/// constructor in declaration order, the constructor's struct and field
/// types.
pub struct SumLayout {
    /// The name the emitter's registry keys the sum by: every spelling of
    /// the type (bare, module-qualified) resolves to this one.
    pub key: String,
    pub root: u32,
    pub ctors: Vec<(u32, Vec<String>)>,
}

/// A user record as the emitter laid it out: its struct (absent for a
/// one-field newtype, which the emitter erases to its field) and its declared
/// fields in order.
pub struct RecordLayout {
    /// The name the emitter's registry keys the record by: every spelling of
    /// the type (bare, module-qualified) resolves to this one, so both get
    /// one type id.
    pub key: String,
    pub struct_idx: Option<u32>,
    pub fields: Vec<(String, String)>,
    /// A one-field `Int` record the emitter erases to the machine word of its
    /// value (an eligible carrier): its values are `i64`, and reading its
    /// field boxes the word (`Schema.TypeTable.words`).
    pub word: bool,
}

/// The emitter's view the printer reads: the type registry, the function
/// index map and the interned builtin names of the same compile.
pub trait PlanLayout {
    fn carrier(&self) -> Option<u32>;
    fn mag(&self) -> Option<u32>;
    fn string_array(&self) -> Option<u32>;
    fn string_segment(&self, bytes: &[u8]) -> Option<u32>;
    fn option(&self, canonical: &str) -> Option<u32>;
    fn result(&self, canonical: &str) -> Option<u32>;
    fn vector(&self, canonical: &str) -> Option<u32>;
    /// The heap type of a `Vector<T>` value: its version struct when the
    /// program has versions (`codegen::wasm_gc::vectors`), else its array.
    fn vector_value(&self, canonical: &str) -> Option<u32>;
    fn list(&self, canonical: &str) -> Option<u32>;
    /// The function index of the `List<T>` cons helper a non-empty literal
    /// calls once per item (`emit_mir_list_literal`).
    fn list_cons(&self, canonical: &str) -> Option<u32>;
    /// The function index of the `List<T>` helper a `List.len` / `reverse` /
    /// `concat` / `take` / `drop` / `contains` call calls
    /// (`emit_mir_builtin_call`'s per-`List<T>` dispatch).
    fn list_helper(&self, canonical: &str, role: PlanListRole) -> Option<u32>;
    /// `__aint_to_i64_sat`, which a `List.take` / `List.drop` count goes
    /// through.
    fn int_sat(&self) -> Option<u32>;
    fn tuple(&self, canonical: &str) -> Option<u32>;
    fn map(&self, canonical: &str) -> Option<u32>;
    fn map_get(&self, _canonical: &str) -> Option<u32> {
        None
    }
    /// Complete byte-proof descriptor for the current Small-Int Map.get
    /// domain, when this exact instantiation has one.
    fn map_body(&self, _canonical: &str) -> Option<PlanMapBody> {
        None
    }
    /// A type name the emitter represents specially (packed sequence,
    /// raw-`i64` carrier, capability resource): never printed, except the
    /// octet packed sequence (`bytes_array`).
    fn special(&self, name: &str) -> bool;
    /// The packed array type of a proof-packed `List<Int>` refinement whose
    /// elements are octets (the standard library's `Bytes`), under any
    /// spelling of its name.
    fn bytes_array(&self, name: &str) -> Option<u32>;
    /// The function index of that type's `role` helper
    /// (`packed_sequences.rs`).
    fn bytes_helper(&self, name: &str, role: PlanBytesRole) -> Option<u32>;
    /// `__aint_to_i64_checked`, which the `pack` helper calls per element.
    fn int_chk(&self) -> Option<u32>;
    /// `String.fromInt`, the `$AverInt` formatter an `Int` interpolation
    /// part calls (`emit_mir_int_stringify`'s boxed path).
    fn str_from_int(&self) -> Option<u32>;
    fn record(&self, name: &str) -> Option<RecordLayout>;
    fn sum(&self, name: &str) -> Option<SumLayout>;
    /// A user constructor: its owning sum's name and its index in
    /// declaration order; `None` for a record's constructor.
    fn user_ctor(&self, ctor: CtorId) -> Option<(String, u32)>;
    fn fn_idx(&self, f: FnId) -> Option<u32>;
    fn builtin_name(&self, b: BuiltinId) -> Option<String>;
}

/// The reason budget of a decline.
const REASON_BUDGET: usize = 200;

fn clip(reason: String) -> String {
    if reason.len() <= REASON_BUDGET {
        return reason;
    }
    let mut end = REASON_BUDGET - 3;
    while !reason.is_char_boundary(end) {
        end -= 1;
    }
    format!("{}...", &reason[..end])
}

/// A parsed type string: `Head<args>`; a tuple is `Tuple<..>`.
#[derive(Debug, PartialEq)]
struct TyTree {
    head: String,
    args: Vec<TyTree>,
}

impl TyTree {
    fn canonical(&self) -> String {
        if self.args.is_empty() {
            self.head.clone()
        } else {
            format!(
                "{}<{}>",
                self.head,
                self.args
                    .iter()
                    .map(TyTree::canonical)
                    .collect::<Vec<_>>()
                    .join(",")
            )
        }
    }
}

fn parse_ty(text: &str) -> Option<TyTree> {
    let compact: String = text.chars().filter(|c| !c.is_whitespace()).collect();
    let chars: Vec<char> = compact.chars().collect();
    let mut at = 0;
    let tree = parse_ty_at(&chars, &mut at)?;
    (at == chars.len()).then_some(tree)
}

fn parse_ty_at(chars: &[char], at: &mut usize) -> Option<TyTree> {
    if chars.get(*at) == Some(&'(') {
        *at += 1;
        let args = parse_ty_args(chars, at, ')')?;
        return Some(TyTree {
            head: "Tuple".into(),
            args,
        });
    }
    let start = *at;
    while *at < chars.len()
        && (chars[*at].is_alphanumeric() || chars[*at] == '_' || chars[*at] == '.')
    {
        *at += 1;
    }
    if start == *at {
        return None;
    }
    let head: String = chars[start..*at].iter().collect();
    if chars.get(*at) == Some(&'<') {
        *at += 1;
        let args = parse_ty_args(chars, at, '>')?;
        return Some(TyTree { head, args });
    }
    Some(TyTree {
        head,
        args: Vec::new(),
    })
}

fn parse_ty_args(chars: &[char], at: &mut usize, close: char) -> Option<Vec<TyTree>> {
    let mut args = vec![parse_ty_at(chars, at)?];
    loop {
        match chars.get(*at) {
            Some(',') => {
                *at += 1;
                args.push(parse_ty_at(chars, at)?);
            }
            Some(c) if *c == close => {
                *at += 1;
                return Some(args);
            }
            _ => return None,
        }
    }
}

/// The module-wide type table the plans cite, grown on demand.
#[derive(Default)]
pub struct TypeTableBuilder {
    table: PlanTypeTable,
    tids: HashMap<String, u32>,
    next_tid: u32,
    failed: HashMap<String, String>,
}

impl TypeTableBuilder {
    pub fn new(layout: &dyn PlanLayout) -> Self {
        Self {
            table: PlanTypeTable {
                carrier: layout.carrier(),
                mag: layout.carrier().and(layout.mag()),
                str_: layout.string_array(),
                str_vec: layout.vector("Vector<String>"),
                ..PlanTypeTable::default()
            },
            ..Self::default()
        }
    }

    pub fn finish(self) -> PlanTypeTable {
        self.table
    }

    fn tid(&mut self, key: String) -> (u32, bool) {
        if let Some(t) = self.tids.get(&key) {
            return (*t, false);
        }
        let t = self.next_tid;
        self.next_tid += 1;
        self.tids.insert(key, t);
        (t, true)
    }

    /// The heap type a representation of `ty` points at, for a newtype
    /// record's declared struct.
    fn heap_of(&self, ty: &PlanTy) -> Option<u32> {
        let t = &self.table;
        match ty {
            PlanTy::Int => t.carrier,
            PlanTy::Str => t.str_,
            PlanTy::Record(tid) if t.words.contains(tid) => None,
            PlanTy::Record(tid) => t
                .records
                .iter()
                .find(|r| r.tid == *tid)
                .map(|r| r.struct_idx),
            PlanTy::Sum(tid) => t.sums.iter().find(|s| s.tid == *tid).map(|s| s.root),
            PlanTy::Option(x) => t.options.iter().find(|o| &o.0 == x.as_ref()).map(|o| o.1),
            PlanTy::Result(x, e) => t
                .results
                .iter()
                .find(|r| &r.0 == x.as_ref() && &r.1 == e.as_ref())
                .map(|r| r.2),
            PlanTy::Vec(x) => t.vecs.iter().find(|v| &v.0 == x.as_ref()).map(|v| v.1),
            PlanTy::List(x) => t.lists.iter().find(|l| &l.0 == x.as_ref()).map(|l| l.1),
            PlanTy::Map(k, v) => t
                .maps
                .iter()
                .find(|m| &m.0 == k.as_ref() && &m.1 == v.as_ref())
                .map(|m| m.2),
            PlanTy::Opaque(tid) => t.opaques.iter().find(|o| o.0 == *tid).map(|o| o.1),
            PlanTy::Bytes => t.bytes_arr,
            PlanTy::Bool | PlanTy::Float | PlanTy::Eqref | PlanTy::Word => None,
        }
    }

    pub fn ty(&mut self, layout: &dyn PlanLayout, text: &str) -> Result<PlanTy, String> {
        let tree = parse_ty(text).ok_or_else(|| format!("type `{text}` does not parse"))?;
        self.ty_tree(layout, &tree)
    }

    fn ty_tree(&mut self, layout: &dyn PlanLayout, tree: &TyTree) -> Result<PlanTy, String> {
        let canon = tree.canonical();
        let arg = |this: &mut Self, i: usize| -> Result<PlanTy, String> {
            let a = tree
                .args
                .get(i)
                .ok_or_else(|| format!("type `{canon}` is missing an argument"))?;
            this.ty_tree(layout, a)
        };
        match (tree.head.as_str(), tree.args.len()) {
            ("Int", 0) => match self.table.carrier {
                Some(_) => Ok(PlanTy::Int),
                None => Err("type Int without the Int carrier".into()),
            },
            ("Bool", 0) => Ok(PlanTy::Bool),
            ("Float", 0) => Ok(PlanTy::Float),
            ("String", 0) => match self.table.str_ {
                Some(_) => Ok(PlanTy::Str),
                None => Err("type String without the string array".into()),
            },
            ("Option", 1) => {
                let t = arg(self, 0)?;
                let idx = layout
                    .option(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                if !self.table.options.iter().any(|o| o.0 == t) {
                    self.table.options.push((t.clone(), idx));
                }
                Ok(PlanTy::Option(Box::new(t)))
            }
            ("Result", 2) => {
                let t = arg(self, 0)?;
                let e = arg(self, 1)?;
                let idx = layout
                    .result(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                if !self.table.results.iter().any(|r| r.0 == t && r.1 == e) {
                    self.table.results.push((t.clone(), e.clone(), idx));
                }
                Ok(PlanTy::Result(Box::new(t), Box::new(e)))
            }
            // A certified read-only `Vector<T>` is its array and has the
            // grammar's structural Vector type. A versioned Vector (needed
            // by `Vector.set` or a host boundary) stays opaque: reading it
            // can reroot the versions sharing its array.
            ("Vector", 1) => {
                let value_idx = layout
                    .vector_value(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                let array_idx = layout
                    .vector(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                if value_idx == array_idx {
                    let t = arg(self, 0)?;
                    if !self.table.vecs.iter().any(|v| v.0 == t) {
                        self.table.vecs.push((t.clone(), array_idx));
                    }
                    return Ok(PlanTy::Vec(Box::new(t)));
                }
                let key = format!("opaque:{canon}");
                let (tid, fresh) = self.tid(key);
                if fresh {
                    self.table.opaques.push((tid, value_idx));
                }
                Ok(PlanTy::Opaque(tid))
            }
            ("List", 1) => {
                let t = arg(self, 0)?;
                let idx = layout
                    .list(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                if !self.table.lists.iter().any(|l| l.0 == t) {
                    self.table.lists.push((t.clone(), idx));
                }
                Ok(PlanTy::List(Box::new(t)))
            }
            ("Tuple", n) if n >= 2 => self.record_like(
                layout,
                format!("tuple:{canon}"),
                |layout| layout.tuple(&canon),
                |this| (0..n).map(|i| arg(this, i)).collect(),
            ),
            ("Map", 2) => {
                let idx = layout
                    .map(&canon)
                    .ok_or_else(|| format!("type `{canon}` is not registered"))?;
                let get = layout
                    .map_get(&canon)
                    .ok_or_else(|| format!("type `{canon}` has no Map.get helper"))?;
                let k = arg(self, 0)?;
                let v = arg(self, 1)?;
                if !self.table.maps.iter().any(|m| m.0 == k && m.1 == v) {
                    self.table.maps.push((k.clone(), v.clone(), idx, get));
                }
                if k == PlanTy::Int
                    && !self.table.map_bodies.iter().any(|m| m.0 == v)
                    && let Some(body) = layout.map_body(&canon)
                {
                    self.table.map_bodies.push((v.clone(), body));
                }
                Ok(PlanTy::Map(Box::new(k), Box::new(v)))
            }
            (name, 0) => self.named(layout, name),
            _ => Err(format!("type `{canon}`")),
        }
    }

    fn record_like(
        &mut self,
        layout: &dyn PlanLayout,
        key: String,
        struct_of: impl Fn(&dyn PlanLayout) -> Option<u32>,
        fields: impl Fn(&mut Self) -> Result<Vec<PlanTy>, String>,
    ) -> Result<PlanTy, String> {
        if let Some(reason) = self.failed.get(&key) {
            return Err(reason.clone());
        }
        if let Some(t) = self.tids.get(&key) {
            return Ok(PlanTy::Record(*t));
        }
        let idx = struct_of(layout).ok_or_else(|| format!("type `{key}` is not registered"))?;
        let (tid, _) = self.tid(key.clone());
        match fields(self) {
            Ok(fs) => {
                self.table.records.push(PlanRecordDecl {
                    tid,
                    struct_idx: idx,
                    fields: fs,
                });
                Ok(PlanTy::Record(tid))
            }
            Err(reason) => {
                self.tids.remove(&key);
                self.failed.insert(key, reason.clone());
                Err(reason)
            }
        }
    }

    fn named(&mut self, layout: &dyn PlanLayout, name: &str) -> Result<PlanTy, String> {
        if let Some(arr) = layout.bytes_array(name) {
            return self.bytes_ty(arr);
        }
        if layout.special(name) {
            return Err(format!("type `{name}` has a special representation"));
        }
        if let Some(rec) = layout.record(name) {
            let key = format!("rec:{}", rec.key);
            if let Some(reason) = self.failed.get(&key) {
                return Err(reason.clone());
            }
            if let Some(t) = self.tids.get(&key) {
                return Ok(PlanTy::Record(*t));
            }
            let (tid, _) = self.tid(key.clone());
            let mut fields = Vec::new();
            for (_, fty) in &rec.fields {
                match self.ty(layout, fty) {
                    Ok(t) => fields.push(t),
                    Err(reason) => {
                        self.tids.remove(&key);
                        self.failed.insert(key, reason.clone());
                        return Err(reason);
                    }
                }
            }
            if rec.word {
                if fields != [PlanTy::Int] {
                    let reason = format!("word record `{name}` is not one Int field");
                    self.tids.remove(&key);
                    self.failed.insert(key, reason.clone());
                    return Err(reason);
                }
                // Declared like any one-field record: its struct is the heap
                // type of its field's boxed representation, the carrier.
                let Some(carrier) = self.table.carrier else {
                    let reason = format!("word record `{name}` without the Int carrier");
                    self.tids.remove(&key);
                    self.failed.insert(key, reason.clone());
                    return Err(reason);
                };
                self.table.records.push(PlanRecordDecl {
                    tid,
                    struct_idx: carrier,
                    fields,
                });
                self.table.words.push(tid);
                return Ok(PlanTy::Record(tid));
            }
            // A one-field record the emitter erases (a newtype) is represented
            // by its field's value; any other record needs two or more fields.
            let struct_idx = match (rec.struct_idx, fields.as_slice()) {
                (None, [only]) => self.heap_of(only),
                (Some(idx), fs) if fs.len() >= 2 => Some(idx),
                _ => None,
            };
            let Some(struct_idx) = struct_idx else {
                let reason = format!("record `{name}` has no struct representation");
                self.tids.remove(&key);
                self.failed.insert(key, reason.clone());
                return Err(reason);
            };
            self.table.records.push(PlanRecordDecl {
                tid,
                struct_idx,
                fields,
            });
            return Ok(PlanTy::Record(tid));
        }
        if let Some(sum) = layout.sum(name) {
            let key = format!("sum:{}", sum.key);
            if let Some(reason) = self.failed.get(&key) {
                return Err(reason.clone());
            }
            if let Some(t) = self.tids.get(&key) {
                return Ok(PlanTy::Sum(*t));
            }
            let (tid, _) = self.tid(key.clone());
            let mut ctors = Vec::new();
            for (idx, ftys) in &sum.ctors {
                let mut fields = Vec::new();
                for fty in ftys {
                    match self.ty(layout, fty) {
                        Ok(t) => fields.push(t),
                        Err(reason) => {
                            self.tids.remove(&key);
                            self.failed.insert(key, reason.clone());
                            return Err(reason);
                        }
                    }
                }
                ctors.push((*idx, fields));
            }
            self.table.sums.push(PlanSumDecl {
                tid,
                root: sum.root,
                ctors,
            });
            return Ok(PlanTy::Sum(tid));
        }
        Err(format!("type `{name}`"))
    }

    /// Declare the cons helper of `List<elem>` (the literal's canonical type
    /// `canonical`), which a non-empty literal calls once per item.
    fn list_cons(
        &mut self,
        layout: &dyn PlanLayout,
        canonical: &str,
        elem: &PlanTy,
    ) -> Result<(), String> {
        let f = layout
            .list_cons(canonical)
            .ok_or_else(|| format!("List (non-empty literal): `{canonical}` has no cons helper"))?;
        if !self.table.list_cons.iter().any(|l| &l.0 == elem) {
            self.table.list_cons.push((elem.clone(), f));
        }
        Ok(())
    }

    /// Declare the `role` helper of `List<elem>` (canonical type `canonical`)
    /// a List builtin calls, and `__aint_to_i64_sat` for a take / drop count.
    fn list_helper(
        &mut self,
        layout: &dyn PlanLayout,
        canonical: &str,
        elem: &PlanTy,
        role: PlanListRole,
    ) -> Result<(), String> {
        let f = layout
            .list_helper(canonical, role)
            .ok_or_else(|| format!("List helper ({role:?}): `{canonical}` has none"))?;
        if !self
            .table
            .list_helpers
            .iter()
            .any(|l| &l.0 == elem && l.1 == role)
        {
            self.table.list_helpers.push((elem.clone(), role, f));
        }
        // `concat` and `take` call the reverse helper of the same list.
        if matches!(role, PlanListRole::Concat | PlanListRole::Take) {
            self.list_helper(layout, canonical, elem, PlanListRole::Reverse)?;
        }
        if matches!(role, PlanListRole::Take | PlanListRole::Drop) && self.table.int_sat.is_none() {
            self.table.int_sat = Some(layout.int_sat().ok_or("__aint_to_i64_sat is not emitted")?);
        }
        Ok(())
    }

    /// The `Bytes` type at its packed array `arr`: one octet array per module.
    fn bytes_ty(&mut self, arr: u32) -> Result<PlanTy, String> {
        match self.table.bytes_arr {
            None => self.table.bytes_arr = Some(arr),
            Some(a) if a == arr => {}
            Some(_) => return Err("a second octet packed sequence type".into()),
        }
        Ok(PlanTy::Bytes)
    }

    /// Declare `__aint_to_i64_checked`, which `pack` and the construction of
    /// a word record call.
    fn int_chk(&mut self, layout: &dyn PlanLayout) -> Result<(), String> {
        if self.table.int_chk.is_none() {
            self.table.int_chk = Some(
                layout
                    .int_chk()
                    .ok_or("__aint_to_i64_checked is not emitted")?,
            );
        }
        Ok(())
    }

    /// Whether type id `tid` is a word record.
    fn is_word(&self, tid: u32) -> bool {
        self.table.words.contains(&tid)
    }

    /// Declare the `role` helper of the packed type `name`, the checked
    /// conversion `pack` calls, and `__aint_to_i64_sat` for a take / drop
    /// count.
    fn bytes_helper(
        &mut self,
        layout: &dyn PlanLayout,
        name: &str,
        role: PlanBytesRole,
    ) -> Result<(), String> {
        let f = layout
            .bytes_helper(name, role)
            .ok_or_else(|| format!("Bytes helper ({role:?}): `{name}` has none"))?;
        match self.table.bytes_helpers.iter().find(|x| x.0 == role) {
            None => self.table.bytes_helpers.push((role, f)),
            Some(x) if x.1 == f => {}
            Some(_) => return Err(format!("Bytes helper ({role:?}) at two indices")),
        }
        if role == PlanBytesRole::Pack {
            self.int_chk(layout)?;
        }
        if matches!(role, PlanBytesRole::Take | PlanBytesRole::Drop) && self.table.int_sat.is_none()
        {
            self.table.int_sat = Some(layout.int_sat().ok_or("__aint_to_i64_sat is not emitted")?);
        }
        Ok(())
    }

    /// Declare `String.fromInt`, which an `Int` interpolation part calls.
    fn str_from_int(&mut self, layout: &dyn PlanLayout) -> Result<(), String> {
        if self.table.str_from_int.is_none() {
            self.table.str_from_int = Some(
                layout
                    .str_from_int()
                    .ok_or("InterpolatedStr (an Int part without String.fromInt)")?,
            );
        }
        Ok(())
    }

    /// Declare the passive data segment holding a string literal's bytes.
    fn str_seg(&mut self, layout: &dyn PlanLayout, bytes: &[u8]) -> Result<(), String> {
        if self.table.str_segs.iter().any(|(b, _)| b == bytes) {
            return Ok(());
        }
        let seg = layout
            .string_segment(bytes)
            .ok_or("string literal without a data segment")?;
        self.table.str_segs.push((bytes.to_vec(), seg));
        Ok(())
    }

    fn sum_tid(&mut self, layout: &dyn PlanLayout, name: &str) -> Result<u32, String> {
        match self.named(layout, name)? {
            PlanTy::Sum(t) => Ok(t),
            _ => Err(format!("`{name}` is not a sum")),
        }
    }

    fn record_tid(
        &mut self,
        layout: &dyn PlanLayout,
        text: &str,
    ) -> Result<(u32, Vec<String>), String> {
        let tree = parse_ty(text).ok_or_else(|| format!("type `{text}` does not parse"))?;
        match self.ty_tree(layout, &tree)? {
            PlanTy::Record(t) => {
                let names = if tree.args.is_empty() {
                    layout
                        .record(&tree.head)
                        .map(|r| r.fields.into_iter().map(|f| f.0).collect())
                        .unwrap_or_default()
                } else {
                    Vec::new()
                };
                Ok((t, names))
            }
            _ => Err(format!("`{text}` is not a record")),
        }
    }
}

/// One function's printing context.
struct Printer<'a> {
    layout: &'a dyn PlanLayout,
    types: &'a mut TypeTableBuilder,
    /// The function's return type, which a `?` rebuilds its `Err` at
    /// (`emit_mir_try` reads `ctx.return_type`).
    ret: PlanTy,
    /// A `?` was printed: the body becomes the `scope` its early returns
    /// land in.
    tries: bool,
    /// The parameters holding a word record whose `.value` the emitter reads
    /// as the raw `i64` (`MirFnRepr::carrier_slots`).
    carrier_slots: &'a std::collections::HashSet<crate::ir::mir::LocalId>,
    /// The wasm local of each `IntWord` scratch local (`MirFnRepr::scratch`),
    /// as the emitter reserved them.
    scratch: &'a [Option<u32>],
}

fn stamped(expr: &Spanned<MirExpr>) -> Result<String, String> {
    expr.ty()
        .map(|t| t.display())
        .ok_or_else(|| format!("{} has no type stamp", node_name(&expr.node)))
}

fn node_name(expr: &MirExpr) -> &'static str {
    match expr {
        MirExpr::Literal(_) => "Literal",
        MirExpr::Local(_) => "Local",
        MirExpr::Let(_) => "Let",
        MirExpr::Call(_) => "Call",
        MirExpr::TailCall(_) => "TailCall",
        MirExpr::BinOp(_) => "BinOp",
        MirExpr::Neg(_) => "Neg",
        MirExpr::Match(_) => "Match",
        MirExpr::Construct(_) => "Construct",
        MirExpr::RecordCreate(_) => "RecordCreate",
        MirExpr::RecordUpdate(_) => "RecordUpdate",
        MirExpr::Project(_) => "Project",
        MirExpr::IfThenElse(_) => "IfThenElse",
        MirExpr::Try(_) => "Try",
        MirExpr::List(_) => "List",
        MirExpr::Tuple(_) => "Tuple",
        MirExpr::MapLiteral(_) => "MapLiteral",
        MirExpr::InterpolatedStr(_) => "InterpolatedStr",
        MirExpr::IndependentProduct(_) => "IndependentProduct",
        MirExpr::Return(_) => "Return",
        MirExpr::FnValue(_) => "FnValue",
        MirExpr::Box(_) => "Box",
        MirExpr::Unbox(_) => "Unbox",
        MirExpr::IntWord(_) => "IntWord",
    }
}

fn bin_op(op: &BinOp) -> Result<PlanBinOp, String> {
    Ok(match op {
        BinOp::Add => PlanBinOp::Add,
        BinOp::Sub => PlanBinOp::Sub,
        BinOp::Mul => PlanBinOp::Mul,
        BinOp::Div => return Err("BinOp Div".into()),
        BinOp::Eq => PlanBinOp::Eq,
        BinOp::Neq => PlanBinOp::Neq,
        BinOp::Lt => PlanBinOp::Lt,
        BinOp::Gt => PlanBinOp::Gt,
        BinOp::Lte => PlanBinOp::Lte,
        BinOp::Gte => PlanBinOp::Gte,
    })
}

fn builtin_ctor(bc: &BuiltinCtor) -> PlanCtor {
    match bc {
        BuiltinCtor::OptionSome => PlanCtor::Some,
        BuiltinCtor::OptionNone => PlanCtor::None,
        BuiltinCtor::ResultOk => PlanCtor::Ok,
        BuiltinCtor::ResultErr => PlanCtor::Err,
    }
}

impl Printer<'_> {
    fn ty(&mut self, text: &str) -> Result<PlanTy, String> {
        self.types.ty(self.layout, text)
    }

    fn ctor(&mut self, ctor: &MirCtor) -> Result<PlanCtor, String> {
        match ctor {
            MirCtor::Builtin(bc) => Ok(builtin_ctor(bc)),
            MirCtor::User(id) => {
                let (parent, index) = self
                    .layout
                    .user_ctor(*id)
                    .ok_or("Construct of a record constructor")?;
                let tid = self.types.sum_tid(self.layout, &parent)?;
                Ok(PlanCtor::User(tid, index))
            }
        }
    }

    fn exprs(&mut self, items: &[Spanned<MirExpr>]) -> Result<Vec<PlanExpr>, String> {
        items.iter().map(|e| self.expr(e)).collect()
    }

    fn pat(&mut self, pattern: &MirPattern) -> Result<PlanPat, String> {
        Ok(match pattern {
            MirPattern::Wildcard => PlanPat::Wild,
            MirPattern::Literal(Literal::Int(k)) => PlanPat::LitInt(*k),
            MirPattern::Literal(Literal::Bool(b)) => PlanPat::LitBool(*b),
            MirPattern::Literal(Literal::Str(s)) => {
                self.types.str_seg(self.layout, s.as_bytes())?;
                PlanPat::LitStr(s.as_bytes().to_vec())
            }
            MirPattern::Literal(_) => {
                return Err("Match pattern Literal (non Int/Bool/String)".into());
            }
            MirPattern::Bind(slot, _) => PlanPat::Bind(slot.0),
            MirPattern::Ctor { ctor, bindings, .. } => {
                PlanPat::Ctor(self.ctor(ctor)?, bindings.iter().map(|b| b.0).collect())
            }
            MirPattern::Tuple(items) => PlanPat::Tuple(
                items
                    .iter()
                    .map(|p| match p {
                        MirPattern::Bind(slot, _) => Ok(slot.0),
                        MirPattern::Wildcard => Ok(PLAN_NO_SLOT),
                        _ => Err("Match pattern Tuple (nested)".to_string()),
                    })
                    .collect::<Result<_, _>>()?,
            ),
            MirPattern::EmptyList => PlanPat::EmptyList,
            MirPattern::Cons { head, tail, .. } => PlanPat::Cons(head.0, tail.0),
        })
    }

    /// `Int.div(a, b)` / `Int.mod(a, b)` as a builtin call of two arguments.
    fn int_div_builtin(&self, e: &Spanned<MirExpr>) -> Option<PlanBuiltin> {
        let MirExpr::Call(c) = &e.node else {
            return None;
        };
        let MirCallee::Builtin(b) = &c.node.callee else {
            return None;
        };
        if c.node.args.len() != 2 {
            return None;
        }
        match self.layout.builtin_name(*b)?.as_str() {
            "Int.div" => Some(PlanBuiltin::IntDiv),
            "Int.mod" => Some(PlanBuiltin::IntMod),
            _ => None,
        }
    }

    /// The octet packed type a `Project` reads its carrier from: the base's
    /// packed array and the record's one field (`mir_packed_carrier_projection`).
    fn bytes_projection<'e>(
        &self,
        e: &'e Spanned<MirExpr>,
    ) -> Option<(&'e Spanned<MirExpr>, String, u32)> {
        let MirExpr::Project(p) = &e.node else {
            return None;
        };
        let base_ty = stamped(&p.node.base).ok()?;
        let arr = self.layout.bytes_array(&base_ty)?;
        let field = self.layout.record(&base_ty)?.fields.first()?.0.clone();
        (p.node.field == field).then_some((p.node.base.as_ref(), base_ty, arr))
    }

    fn builtin_of(&self, e: &Spanned<MirExpr>) -> Option<String> {
        let MirExpr::Call(c) = &e.node else {
            return None;
        };
        let MirCallee::Builtin(b) = &c.node.callee else {
            return None;
        };
        self.layout.builtin_name(*b)
    }

    /// `is_mir_packed_carrier_expr`: a carrier projection of the packed type
    /// `arr`, or `List.concat` / `take` / `drop` the emitter keeps packed.
    fn is_packed(&self, e: &Spanned<MirExpr>, arr: u32) -> bool {
        if let Some((_, _, a)) = self.bytes_projection(e) {
            return a == arr;
        }
        let MirExpr::Call(c) = &e.node else {
            return false;
        };
        match (self.builtin_of(e).as_deref(), c.node.args.as_slice()) {
            (Some("List.concat"), [l, r]) => self.is_packed(l, arr) && self.is_packed(r, arr),
            (Some("List.take" | "List.drop"), [src, _]) => self.is_packed(src, arr),
            _ => false,
        }
    }

    /// A packed carrier expression (`emit_mir_packed_carrier_expr`) as the
    /// `Bytes` builtins over the projections' bases.
    fn packed(&mut self, e: &Spanned<MirExpr>, name: &str) -> Result<PlanExpr, String> {
        if let Some((base, _, _)) = self.bytes_projection(e) {
            return self.expr(base);
        }
        let MirExpr::Call(c) = &e.node else {
            return Err("packed carrier expression lost its shape".into());
        };
        match (self.builtin_of(e).as_deref(), c.node.args.as_slice()) {
            (Some("List.concat"), [l, r]) => {
                self.types
                    .bytes_helper(self.layout, name, PlanBytesRole::Concat)?;
                Ok(PlanExpr::Call(
                    PlanCallee::Builtin(PlanBuiltin::BytesConcat),
                    vec![self.packed(l, name)?, self.packed(r, name)?],
                ))
            }
            (Some(op @ ("List.take" | "List.drop")), [src, n]) => {
                let (b, role) = if op == "List.take" {
                    (PlanBuiltin::BytesTake, PlanBytesRole::Take)
                } else {
                    (PlanBuiltin::BytesDrop, PlanBytesRole::Drop)
                };
                self.types.bytes_helper(self.layout, name, role)?;
                Ok(PlanExpr::Call(
                    PlanCallee::Builtin(b),
                    vec![self.packed(src, name)?, self.expr(n)?],
                ))
            }
            _ => Err("packed carrier expression lost its shape".into()),
        }
    }

    /// `T.update(base, f = v, …)` as `emit_mir_record_update` lowers it when
    /// the overrides follow the declared order: a new struct whose every
    /// field is the override, or `base` read again and that field taken
    /// from it (`struct.get`). That is the record built from the overrides
    /// and from projections of `base`, so it prints as one. Overrides out
    /// of declared order are parked in scratch locals first, which the
    /// grammar does not have; packed, newtype and word records take paths of
    /// their own.
    fn record_update(&mut self, u: &crate::ir::mir::MirRecordUpdate) -> Result<PlanExpr, String> {
        if self.layout.bytes_array(&u.type_name).is_some() {
            return Err("RecordUpdate of a packed record".into());
        }
        let (tid, declared) = self.types.record_tid(self.layout, &u.type_name)?;
        if self.types.is_word(tid) || declared.len() < 2 {
            return Err("RecordUpdate of a one-field record".into());
        }
        let mut at = Vec::with_capacity(u.updates.len());
        for f in &u.updates {
            let i = declared
                .iter()
                .position(|d| d == &f.name)
                .ok_or("RecordUpdate (field not declared)")?;
            if at.last().is_some_and(|&p| p >= i) {
                return Err("RecordUpdate (overrides not in declared order)".into());
            }
            at.push(i);
        }
        let mut fields = Vec::with_capacity(declared.len());
        for i in 0..declared.len() {
            fields.push(match at.iter().position(|&k| k == i) {
                Some(k) => self.expr(&u.updates[k].value)?,
                None => PlanExpr::Project(tid, i as u32, Box::new(self.expr(&u.base)?)),
            });
        }
        Ok(PlanExpr::RecordCreate(tid, fields))
    }

    /// `Bytes(values = v)` (`emit_mir_record_create`'s packed path): a packed
    /// carrier expression stays packed, any other value is packed by `pack`.
    fn bytes_create(
        &mut self,
        name: &str,
        arr: u32,
        fields: &[crate::ir::mir::MirRecordField],
    ) -> Result<PlanExpr, String> {
        self.types.bytes_ty(arr)?;
        let [field] = fields else {
            return Err("RecordCreate of a packed record without its one field".into());
        };
        if stamped(&field.value)?.trim() == crate::ir::INTERNAL_BYTE_PAYLOAD_TYPE {
            return Err("RecordCreate of a packed record from a byte payload".into());
        }
        if self.is_packed(&field.value, arr) {
            return self.packed(&field.value, name);
        }
        self.ty("List<Int>")?;
        self.types
            .bytes_helper(self.layout, name, PlanBytesRole::Pack)?;
        Ok(PlanExpr::Call(
            PlanCallee::Builtin(PlanBuiltin::BytesOfList),
            vec![self.expr(&field.value)?],
        ))
    }

    fn expr(&mut self, expr: &Spanned<MirExpr>) -> Result<PlanExpr, String> {
        Ok(match &expr.node {
            MirExpr::Literal(lit) => PlanExpr::Literal(match &lit.node {
                Literal::Int(k) => PlanLit::Int(*k),
                Literal::Bool(b) => PlanLit::Bool(*b),
                Literal::Float(f) => PlanLit::Float(f.to_bits()),
                Literal::Str(s) => {
                    self.types.str_seg(self.layout, s.as_bytes())?;
                    PlanLit::Str(s.as_bytes().to_vec())
                }
                Literal::BigInt(_) => return Err("Literal BigInt".into()),
                Literal::Unit => return Err("Literal Unit".into()),
            }),
            MirExpr::Local(local) => PlanExpr::Local(local.node.slot.0),
            MirExpr::IntWord(word) => {
                // The wall proves a tree's `Int` value and a comparison of
                // two trees; a machine word under an `Unbox` it does not.
                if matches!(word.node.kind, crate::ir::mir::IntWordKind::Word) {
                    return Err("IntWord machine word (not in the wall)".into());
                }
                let w = self.scratch_local(word.node.words)?;
                for k in 1..3 {
                    if self.scratch_local(word.node.words + k)? != w + k {
                        return Err("IntWord words not in a row".into());
                    }
                }
                let root = self.word_tree(&word.node.root)?;
                match &word.node.kind {
                    crate::ir::mir::IntWordKind::Compare { op, rhs, .. } => {
                        PlanExpr::IntCmp(bin_op(op)?, root, self.word_tree(rhs)?, w)
                    }
                    _ => PlanExpr::IntWord(root, w),
                }
            }
            MirExpr::Let(l) => {
                let l = &l.node;
                if l.binding_name.is_empty() {
                    return Err("Let (synthetic, unnamed)".into());
                }
                PlanExpr::Let(
                    l.binding.0,
                    Box::new(self.expr(&l.value)?),
                    Box::new(self.expr(&l.body)?),
                )
            }
            MirExpr::Call(c) => {
                let call = &c.node;
                match &call.callee {
                    MirCallee::Fn(f) => {
                        let idx = self
                            .layout
                            .fn_idx(*f)
                            .ok_or("Call Fn (callee has no wasm function)")?;
                        PlanExpr::Call(PlanCallee::Fn(idx), self.exprs(&call.args)?)
                    }
                    MirCallee::Builtin(b) => {
                        let name = self.layout.builtin_name(*b).unwrap_or_default();
                        // The passes keep a function unfused by this same
                        // list (`ir::cert_shape`); nothing outside it prints.
                        if !crate::ir::cert_shape::PRINTED_BUILTINS.contains(&name.as_str()) {
                            return Err(format!("Call Builtin({name})"));
                        }
                        let callee = match name.as_str() {
                            "Bool.and" => PlanCallee::Builtin(PlanBuiltin::BoolAnd),
                            "Bool.or" => PlanCallee::Builtin(PlanBuiltin::BoolOr),
                            "Bool.not" => PlanCallee::Builtin(PlanBuiltin::BoolNot),
                            "List.prepend" => PlanCallee::Builtin(PlanBuiltin::ListPrepend),
                            // `List.len(bytes.values)`: the emitter reads the
                            // packed array's length inline.
                            "List.len"
                                if call.args.len() == 1
                                    && self.bytes_projection(&call.args[0]).is_some() =>
                            {
                                let (base, _, arr) = self
                                    .bytes_projection(&call.args[0])
                                    .expect("checked by the guard");
                                self.types.bytes_ty(arr)?;
                                return Ok(PlanExpr::Call(
                                    PlanCallee::Builtin(PlanBuiltin::BytesLen),
                                    vec![self.expr(base)?],
                                ));
                            }
                            "List.len" | "List.reverse" | "List.concat" | "List.take"
                            | "List.drop" | "List.contains" => {
                                let b = match name.as_str() {
                                    "List.len" => PlanBuiltin::ListLen,
                                    "List.reverse" => PlanBuiltin::ListReverse,
                                    "List.concat" => PlanBuiltin::ListConcat,
                                    "List.take" => PlanBuiltin::ListTake,
                                    "List.drop" => PlanBuiltin::ListDrop,
                                    _ => PlanBuiltin::ListContains,
                                };
                                let first = call.args.first().ok_or_else(|| {
                                    format!("Call Builtin({name}) without arguments")
                                })?;
                                let text = stamped(first)?;
                                let PlanTy::List(elem) = self.ty(&text)? else {
                                    return Err(format!("Call Builtin({name}) over a non-List"));
                                };
                                let canonical =
                                    parse_ty(&text).map(|t| t.canonical()).ok_or_else(|| {
                                        format!("Call Builtin({name}) (stamp does not parse)")
                                    })?;
                                let role = b.list_role().expect("a List builtin has a helper");
                                self.types
                                    .list_helper(self.layout, &canonical, &elem, role)?;
                                PlanCallee::Builtin(b)
                            }
                            "Vector.get" => {
                                let result = stamped(expr)?;
                                if !matches!(self.ty(&result)?, PlanTy::Option(_)) {
                                    return Err(
                                        "Call Builtin(Vector.get) without Option result".into()
                                    );
                                }
                                PlanCallee::Builtin(PlanBuiltin::VecGet)
                            }
                            "Map.get" => {
                                let result = stamped(expr)?;
                                if !matches!(self.ty(&result)?, PlanTy::Option(_)) {
                                    return Err(
                                        "Call Builtin(Map.get) without Option result".into()
                                    );
                                }
                                PlanCallee::Builtin(PlanBuiltin::MapGet)
                            }
                            "Option.withDefault" => PlanCallee::Lazy(PlanLazy::OptWithDefault),
                            // The emitter's three-way compare, then the
                            // picked operand evaluated again.
                            "Int.min" => PlanCallee::Pick(PlanPick::IntMin),
                            "Int.max" => PlanCallee::Pick(PlanPick::IntMax),
                            // Both operands, the selector, `__aint_bitwise`.
                            "Bits.and" => PlanCallee::Bitwise(PlanBitwise::And),
                            "Bits.or" => PlanCallee::Bitwise(PlanBitwise::Or),
                            "Bits.xor" => PlanCallee::Bitwise(PlanBitwise::Xor),
                            "Result.withDefault" => {
                                // `Int.div` / `Int.mod` print only fused here.
                                if let [o, d] = call.args.as_slice()
                                    && let Some(op) = self.int_div_builtin(o)
                                {
                                    let MirExpr::Call(inner) = &o.node else {
                                        unreachable!("int_div_builtin matched a call")
                                    };
                                    if !matches!(&d.node, MirExpr::Literal(l)
                                        if matches!(l.node, Literal::Int(_)))
                                    {
                                        return Err(format!(
                                            "Call Builtin(Result.withDefault) over {} \
                                             with a default that is not an Int literal",
                                            if op == PlanBuiltin::IntDiv {
                                                "Int.div"
                                            } else {
                                                "Int.mod"
                                            }
                                        ));
                                    }
                                    let inner_args = self.exprs(&inner.node.args)?;
                                    return Ok(PlanExpr::Call(
                                        PlanCallee::Lazy(PlanLazy::ResWithDefault),
                                        vec![
                                            PlanExpr::Call(PlanCallee::Builtin(op), inner_args),
                                            self.expr(d)?,
                                        ],
                                    ));
                                }
                                PlanCallee::Lazy(PlanLazy::ResWithDefault)
                            }
                            other @ ("Int.div" | "Int.mod") => {
                                return Err(format!(
                                    "Call Builtin({other}) outside Result.withDefault (a Result<Int, String>)"
                                ));
                            }
                            other => return Err(format!("Call Builtin({other})")),
                        };
                        PlanExpr::Call(callee, self.exprs(&call.args)?)
                    }
                    MirCallee::Intrinsic(i) => {
                        let intrinsic = match i {
                            BuiltinIntrinsic::IntDivEuclid => PlanIntrinsic::IntDivEuclid,
                            BuiltinIntrinsic::IntModEuclid => PlanIntrinsic::IntModEuclid,
                            other => return Err(format!("Call Intrinsic({other:?})")),
                        };
                        PlanExpr::Call(PlanCallee::Intrinsic(intrinsic), self.exprs(&call.args)?)
                    }
                    MirCallee::LocalSlot { .. } => return Err("Call LocalSlot".into()),
                }
            }
            MirExpr::TailCall(tc) => {
                let idx = self
                    .layout
                    .fn_idx(tc.node.target)
                    .ok_or("TailCall (target has no wasm function)")?;
                PlanExpr::TailCall(idx, self.exprs(&tc.node.args)?)
            }
            MirExpr::BinOp(b) => PlanExpr::BinOp(
                bin_op(&b.node.op)?,
                Box::new(self.expr(&b.node.lhs)?),
                Box::new(self.expr(&b.node.rhs)?),
            ),
            MirExpr::Neg(_) => return Err("Neg (no Int negation helper template)".into()),
            MirExpr::IfThenElse(ite) => PlanExpr::If(
                Box::new(self.expr(&ite.node.cond)?),
                Box::new(self.expr(&ite.node.then_branch)?),
                Box::new(self.expr(&ite.node.else_branch)?),
            ),
            MirExpr::RecordCreate(r) => {
                let rec = &r.node;
                if let Some(arr) = self.layout.bytes_array(&rec.type_name) {
                    return self.bytes_create(&rec.type_name, arr, &rec.fields);
                }
                let (tid, declared) = self.types.record_tid(self.layout, &rec.type_name)?;
                if self.types.is_word(tid) {
                    // The emitter narrows the boxed value with
                    // `__aint_to_i64_checked`, which traps on a Big one. A
                    // value already raw (`Box`/`Unbox`) takes another path.
                    let [field] = rec.fields.as_slice() else {
                        return Err("RecordCreate of a word record (not one field)".into());
                    };
                    if matches!(field.value.node, MirExpr::Box(_) | MirExpr::Unbox(_)) {
                        return Err("RecordCreate of a word record (raw value)".into());
                    }
                    self.types.int_chk(self.layout)?;
                    return Ok(PlanExpr::RecordCreate(tid, vec![self.expr(&field.value)?]));
                }
                if declared.len() < 2 {
                    return Err("RecordCreate of a one-field record (newtype)".into());
                }
                let written: Vec<&str> = rec.fields.iter().map(|f| f.name.as_str()).collect();
                if written != declared.iter().map(String::as_str).collect::<Vec<_>>() {
                    return Err("RecordCreate (fields not in declared order)".into());
                }
                let values: Vec<Spanned<MirExpr>> =
                    rec.fields.iter().map(|f| f.value.clone()).collect();
                PlanExpr::RecordCreate(tid, self.exprs(&values)?)
            }
            MirExpr::RecordUpdate(u) => self.record_update(&u.node)?,
            MirExpr::Project(p) => {
                let base_ty = stamped(&p.node.base)?;
                if let Some(arr) = self.layout.bytes_array(&base_ty) {
                    // `bytes.values`: the emitter calls `unpack`.
                    self.types.bytes_ty(arr)?;
                    self.ty("List<Int>")?;
                    self.types
                        .bytes_helper(self.layout, &base_ty, PlanBytesRole::Unpack)?;
                    return Ok(PlanExpr::Call(
                        PlanCallee::Builtin(PlanBuiltin::BytesValues),
                        vec![self.expr(&p.node.base)?],
                    ));
                }
                let (tid, declared) = self.types.record_tid(self.layout, &base_ty)?;
                if self.types.is_word(tid) {
                    // Outside a `Box`, the emitter reads the word and boxes it
                    // only when the base is not already a raw word read.
                    if self.raw_word(&p.node.base) {
                        return Err("Project of a word record read as a raw i64".into());
                    }
                    return Ok(PlanExpr::Project(
                        tid,
                        0,
                        Box::new(self.expr(&p.node.base)?),
                    ));
                }
                if declared.len() < 2 {
                    return Err("Project of a one-field record (newtype)".into());
                }
                let field = declared
                    .iter()
                    .position(|f| f == &p.node.field)
                    .ok_or("Project (field not declared)")?;
                PlanExpr::Project(tid, field as u32, Box::new(self.expr(&p.node.base)?))
            }
            MirExpr::Match(m) => {
                let subject = self.expr(&m.node.subject)?;
                let mut arms = Vec::with_capacity(m.node.arms.len());
                for arm in &m.node.arms {
                    arms.push((self.pat(&arm.pattern)?, self.expr(&arm.body)?));
                }
                PlanExpr::Match(Box::new(subject), arms)
            }
            MirExpr::Construct(c) => {
                let ctor = self.ctor(&c.node.ctor)?;
                let ty = self.ty(&stamped(expr)?)?;
                PlanExpr::Construct(ctor, ty, self.exprs(&c.node.args)?)
            }
            MirExpr::InterpolatedStr(parts) => PlanExpr::Interp(
                parts
                    .iter()
                    .map(|part| match part {
                        MirStrPart::Literal(s) => {
                            self.types.str_seg(self.layout, s.as_bytes())?;
                            Ok(PlanExpr::Literal(PlanLit::Str(s.as_bytes().to_vec())))
                        }
                        MirStrPart::Expr(e) => match stamped(e)?.as_str() {
                            "String" => self.expr(e),
                            // `emit_mir_int_stringify`: the boxed carrier, then
                            // `String.fromInt`. Its raw shapes (a `Box`, an
                            // `Unbox`, a bare slot or carrier) do not print.
                            "Int" => {
                                self.types.str_from_int(self.layout)?;
                                Ok(PlanExpr::Call(
                                    PlanCallee::Builtin(PlanBuiltin::StrFromInt),
                                    vec![self.expr(e)?],
                                ))
                            }
                            _ => Err("InterpolatedStr (a part is not a String or an Int)".into()),
                        },
                    })
                    .collect::<Result<_, _>>()?,
            ),
            MirExpr::Try(inner) => {
                if !matches!(self.ret, PlanTy::Result(..)) {
                    return Err("Try in a function that does not return a Result".into());
                }
                let subject = stamped(inner)?;
                let tree =
                    parse_ty(&subject).ok_or_else(|| format!("type `{subject}` does not parse"))?;
                if tree.head != "Result" || tree.args.len() != 2 {
                    return Err("Try over a subject that is not a Result".into());
                }
                if tree.args[0].head == "Unit" {
                    return Err("Try over a Result<Unit, _>".into());
                }
                self.tries = true;
                PlanExpr::Try(Box::new(self.expr(inner)?), self.ret.clone())
            }
            MirExpr::List(items) => {
                let text = stamped(expr)?;
                let ty = self.ty(&text)?;
                let PlanTy::List(elem) = ty else {
                    return Err("List (stamp is not a List)".into());
                };
                if !items.is_empty() {
                    let canonical = parse_ty(&text)
                        .map(|t| t.canonical())
                        .ok_or("List (stamp does not parse)")?;
                    self.types.list_cons(self.layout, &canonical, &elem)?;
                }
                PlanExpr::List(*elem, self.exprs(items)?)
            }
            MirExpr::Box(inner) => {
                // `Box` over the raw read of a word record's value: the
                // emitter reads the word and boxes it, the same code as the
                // project's own read.
                let MirExpr::Project(p) = &inner.node else {
                    return Err("Box (not a word read)".into());
                };
                let base_ty = stamped(&p.node.base)?;
                let (tid, _) = self.types.record_tid(self.layout, &base_ty)?;
                if !self.types.is_word(tid) || !self.raw_word(&p.node.base) {
                    return Err("Box (not a raw word read)".into());
                }
                PlanExpr::Project(tid, 0, Box::new(self.expr(&p.node.base)?))
            }
            other => return Err(node_name(other).to_string()),
        })
    }

    /// Whether the emitter reads the `.value` of a word record held by `base`
    /// as the raw `i64` (`mir_base_renders_carrier_i64_raw`): a parameter in
    /// `carrier_slots`, or a field read whose type is a word record.
    fn raw_word(&self, base: &Spanned<MirExpr>) -> bool {
        match &base.node {
            MirExpr::Local(l) => self.carrier_slots.contains(&l.node.slot),
            MirExpr::Project(_) => true,
            _ => false,
        }
    }
}

impl Printer<'_> {
    /// The wasm local of `IntWord` scratch `k`.
    fn scratch_local(&self, k: u32) -> Result<u32, String> {
        self.scratch
            .get(k as usize)
            .copied()
            .flatten()
            .ok_or_else(|| "IntWord scratch local not reserved".into())
    }

    /// An `IntWord` tree as `Grammar.WTree`: a leaf read in place is a
    /// local, a leaf read ahead a field of a record held in a local.
    fn word_tree(&mut self, node: &IntWordNode) -> Result<PlanWTree, String> {
        Ok(match node {
            // The wall proves `+`, `-`, `*`, `Int.min` and `Int.max`; any
            // other operation is refused.
            IntWordNode::Op {
                op: op @ (IntWordOp::Min | IntWordOp::Max),
                args,
                ..
            } => {
                let [a, b] = args.as_slice() else {
                    return Err(format!("IntWord operation {op:?} (not in the wall)"));
                };
                let pick = if *op == IntWordOp::Min {
                    PlanPick::IntMin
                } else {
                    PlanPick::IntMax
                };
                PlanWTree::Pick(
                    pick,
                    Box::new(self.word_tree(a)?),
                    Box::new(self.word_tree(b)?),
                )
            }
            // A product by a literal (the emitter's range test): the
            // literal second unless only the first operand is one.
            IntWordNode::Op {
                op: IntWordOp::Mul,
                args,
                ..
            } if matches!(args.as_slice(), [a, b] if a.literal().is_some() || b.literal().is_some()) =>
            {
                let [a, b] = args.as_slice() else {
                    unreachable!("guarded: two operands")
                };
                match (a.literal(), b.literal()) {
                    (_, Some(k)) => PlanWTree::MulLit(k, false, Box::new(self.word_tree(a)?)),
                    (Some(k), None) => PlanWTree::MulLit(k, true, Box::new(self.word_tree(b)?)),
                    (None, None) => unreachable!("guarded: a literal operand"),
                }
            }
            // A quotient or remainder by a literal (`WTree.divLit` /
            // `modLit`): the MIR forms one only for a divisor the wall
            // computes that way.
            IntWordNode::Op {
                op: IntWordOp::Div(k),
                args,
                ..
            } if args.len() == 1 => PlanWTree::DivLit(*k, Box::new(self.word_tree(&args[0])?)),
            IntWordNode::Op {
                op: IntWordOp::Mod(k),
                args,
                ..
            } if args.len() == 1 => PlanWTree::ModLit(*k, Box::new(self.word_tree(&args[0])?)),
            IntWordNode::Op { op, args, .. } => {
                let (Some(bop), [a, b]) = (op.bin_op(), args.as_slice()) else {
                    return Err(format!("IntWord operation {op:?} (not in the wall)"));
                };
                PlanWTree::Op(
                    bin_op(&bop)?,
                    Box::new(self.word_tree(a)?),
                    Box::new(self.word_tree(b)?),
                )
            }
            IntWordNode::Lit(_) => match node.literal() {
                Some(k) => PlanWTree::Lit(k),
                None => return Err("IntWord literal leaf that is no Int literal".into()),
            },
            IntWordNode::Local(e) => match self.expr(e)? {
                PlanExpr::Local(i) => PlanWTree::Leaf(PlanWLeaf::Local(i)),
                _ => return Err("IntWord leaf read in place (not a local)".into()),
            },
            // A word record's field held as its `i64` (`WLeaf.word`).
            IntWordNode::Ahead(e, k, crate::ir::mir::IntWordHold::RawField) => {
                match self.expr(e)? {
                    PlanExpr::Project(tid, _, base) if self.types.is_word(tid) => {
                        let PlanExpr::Local(base) = *base else {
                            return Err("IntWord word leaf (not of a local)".into());
                        };
                        PlanWTree::Leaf(PlanWLeaf::Word {
                            tid,
                            base,
                            slot: self.scratch_local(*k)?,
                        })
                    }
                    _ => return Err("IntWord word leaf (not of a word record)".into()),
                }
            }
            IntWordNode::Ahead(_, _, hold) if *hold != crate::ir::mir::IntWordHold::Int => {
                return Err("IntWord leaf held as a raw word (not in the wall)".into());
            }
            IntWordNode::Ahead(e, k, _) => match self.expr(e)? {
                PlanExpr::Project(tid, field, base) if !self.types.is_word(tid) => {
                    let PlanExpr::Local(base) = *base else {
                        return Err("IntWord leaf read ahead (not a field of a local)".into());
                    };
                    PlanWTree::Leaf(PlanWLeaf::Field {
                        tid,
                        field,
                        base,
                        slot: self.scratch_local(*k)?,
                    })
                }
                _ => return Err("IntWord leaf read ahead (not a field of a local)".into()),
            },
        })
    }
}

/// Print one function. `extra_locals` is the emitter's declared locals vector
/// past the parameters, as the code entry declares it; `scratch` is the wasm
/// local the emitter reserved for each `IntWord` scratch local of the fn.
pub fn print_fn(
    mir_fn: &MirFn,
    rfd: &ResolvedFnDef,
    extra_locals: &[wasm_encoder::ValType],
    scratch: &[Option<u32>],
    layout: &dyn PlanLayout,
    types: &mut TypeTableBuilder,
) -> Result<FnPlan, String> {
    print_fn_inner(mir_fn, rfd, extra_locals, scratch, layout, types).map_err(clip)
}

fn print_fn_inner(
    mir_fn: &MirFn,
    rfd: &ResolvedFnDef,
    extra_locals: &[wasm_encoder::ValType],
    scratch: &[Option<u32>],
    layout: &dyn PlanLayout,
    types: &mut TypeTableBuilder,
) -> Result<FnPlan, String> {
    if !mir_fn.effects.is_empty() {
        return Err("fn declares effects".into());
    }
    let repr = &mir_fn.repr;
    if repr.bare_return || !repr.bare_slots.is_empty() || repr.bare_params.iter().any(|b| *b) {
        return Err("raw i64 slots (D5)".into());
    }
    for (i, param) in mir_fn.params.iter().enumerate() {
        if param.local.0 as usize != i {
            return Err("parameter slots are not 0..n".into());
        }
    }
    let resolution = rfd.resolution.as_ref().ok_or("fn has no slot resolution")?;
    // The slots a kept fn binds its tree leaves by follow the resolver's
    // (`MirFnRepr::leaf_slots`), as the emitter lays them out.
    let mut slot_types: Vec<crate::ast::Type> = resolution.local_slot_types.as_ref().to_vec();
    if let Some(last) = repr.leaf_slots.iter().map(|s| s.0 as usize).max() {
        while slot_types.len() <= last {
            let leaf = repr
                .leaf_slots
                .contains(&crate::ir::mir::LocalId(slot_types.len() as u32));
            slot_types.push(if leaf {
                crate::ast::Type::Int
            } else {
                crate::ast::Type::Invalid
            });
        }
    }
    let nparams = rfd.params.len();
    if nparams != mir_fn.params.len() || slot_types.len() < nparams {
        return Err("parameter count mismatch".into());
    }
    let mut printer = Printer {
        layout,
        types,
        ret: PlanTy::Bool,
        tries: false,
        carrier_slots: &repr.carrier_slots,
        scratch,
    };
    let params = rfd
        .params
        .iter()
        .map(|(_, t)| printer.ty(&t.display()))
        .collect::<Result<Vec<_>, _>>()?;
    let ret = printer.ty(&rfd.return_type.display())?;
    printer.ret = ret.clone();
    let nslots = slot_types.len();
    let mut locals = Vec::with_capacity(extra_locals.len());
    for (j, vt) in extra_locals.iter().enumerate() {
        let slot = nparams + j;
        let ty = if slot < nslots {
            let t = &slot_types[slot];
            let text = t.display();
            match text.as_str() {
                // An `i32` placeholder the emitter keeps for index alignment.
                "Unit" | "Invalid" => PlanTy::Bool,
                _ => printer.ty(&text)?,
            }
        } else {
            scratch_ty(vt, printer.types).ok_or("scratch local of an unprintable type")?
        };
        locals.push(ty);
    }
    let mut body = printer.expr(&mir_fn.body)?;
    if printer.tries {
        body = PlanExpr::Scope(Box::new(body));
    }
    Ok(FnPlan {
        params,
        ret,
        nslots: nslots as u32,
        self_loop: repr.self_tail_loop,
        locals,
        body,
    })
}

/// A scratch local (past the resolver slots) by its declared wasm type: the
/// subject scratch `eqref`, an Int carrier scratch, or an `i32`.
fn scratch_ty(vt: &wasm_encoder::ValType, types: &TypeTableBuilder) -> Option<PlanTy> {
    use wasm_encoder::{AbstractHeapType, HeapType, ValType};
    match vt {
        ValType::I32 => Some(PlanTy::Bool),
        ValType::I64 => Some(PlanTy::Word),
        ValType::F64 => Some(PlanTy::Float),
        ValType::Ref(rt) if rt.nullable => match rt.heap_type {
            HeapType::Abstract {
                ty: AbstractHeapType::Eq,
                shared: false,
            } => Some(PlanTy::Eqref),
            HeapType::Concrete(idx) if Some(idx) == types.table.carrier => Some(PlanTy::Int),
            HeapType::Concrete(idx) if Some(idx) == types.table.str_ => Some(PlanTy::Str),
            _ => None,
        },
        _ => None,
    }
}

/// One emitted user function as `print_module` reads it: its wasm function
/// index, its MIR (when it lowered), its resolved definition and its declared
/// extra locals.
pub type EmittedFn<'a> = (
    u32,
    Option<&'a MirFn>,
    &'a ResolvedFnDef,
    Option<&'a [wasm_encoder::ValType]>,
    &'a [Option<u32>],
);

/// Print every emitted user function, one `EmittedFn` per user function.
pub fn print_module(
    fns: &[EmittedFn<'_>],
    layout: &dyn PlanLayout,
    aint_eq_idx: Option<u32>,
) -> ModulePlans {
    let mut types = TypeTableBuilder::new(layout);
    let mut out = Vec::with_capacity(fns.len());
    for (func_idx, mir_fn, rfd, extra, scratch) in fns {
        let plan = match (mir_fn, extra) {
            (Some(mir_fn), Some(extra)) => {
                print_fn(mir_fn, rfd, extra, scratch, layout, &mut types)
            }
            _ => Err("fn has no MIR body (trap stub)".to_string()),
        };
        out.push(PlannedFn {
            name: rfd.name.clone(),
            func_idx: *func_idx,
            plan,
        });
    }
    ModulePlans {
        fns: out,
        types: types.finish(),
        aint_eq_idx,
        absent: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn type_strings_parse_into_trees() {
        let t = parse_ty("Result<Option<Int>, (Int, String)>").expect("parses");
        assert_eq!(t.canonical(), "Result<Option<Int>,Tuple<Int,String>>");
        assert_eq!(
            parse_ty("Map<String,Json.Json>").unwrap().canonical(),
            "Map<String,Json.Json>"
        );
        assert!(parse_ty("Option<Int").is_none());
        assert!(parse_ty("").is_none());
    }

    #[test]
    fn decline_reasons_stay_within_the_budget() {
        let long = "x".repeat(500);
        let clipped = clip(long);
        assert!(clipped.len() <= REASON_BUDGET);
        assert!(clipped.ends_with("..."));
        assert_eq!(clip("Neg".into()), "Neg");
    }

    /// Compile `src` through the real pipeline and return every user
    /// function's printed plan (or decline reason) by name.
    fn plans(src: &str) -> (HashMap<String, Result<FnPlan, String>>, PlanTypeTable) {
        let mut items = crate::source::parse_source(src).expect("parse");
        use crate::ir::{PipelineConfig, TypecheckMode};
        let result = crate::ir::pipeline::run(
            &mut items,
            PipelineConfig {
                typecheck: Some(TypecheckMode::Full { base_dir: None }),
                run_interp_lower: false,
                run_buffer_build: false,
                ..Default::default()
            },
        );
        if let Some(tc) = &result.typecheck {
            assert!(tc.errors.is_empty(), "typecheck: {:?}", tc.errors);
        }
        let out = crate::codegen::wasm_gc::compile_to_wasm_gc_with_handler_and_cert_plans(
            &items, None, None,
        )
        .expect("compile");
        let map = out
            .cert_plans
            .fns
            .into_iter()
            .map(|f| (f.name, f.plan))
            .collect();
        (map, out.cert_plans.types)
    }

    fn plan(map: &HashMap<String, Result<FnPlan, String>>, name: &str) -> FnPlan {
        map.get(name)
            .unwrap_or_else(|| panic!("no fn {name}"))
            .clone()
            .unwrap_or_else(|reason| panic!("{name} declined: {reason}"))
    }

    fn reason(map: &HashMap<String, Result<FnPlan, String>>, name: &str) -> String {
        match map.get(name).unwrap_or_else(|| panic!("no fn {name}")) {
            Ok(_) => panic!("{name} was printed"),
            Err(reason) => reason.clone(),
        }
    }

    #[test]
    fn released_callers_decline_plans_that_name_eliminated_callees() {
        let source = r#"
module Calls
    intent = "Callers of unplanned operations are released to normal optimization."
    exposes [load]

fn load() -> Vector<Int>
    build(0, [])

fn build(at: Int, done: List<Int>) -> Vector<Int>
    match at < 0
        true -> Vector.fromList(done)
        false -> build(at - 1, List.prepend(at, done))
"#;
        // An exported callee stays in the module, so its caller's plan can
        // still name it. The callee's unplanned operation prevents credit.
        let (map, _) = plans(&source.replace("exposes [load]", "exposes [load, build]"));
        assert!(matches!(
            plan(&map, "load").body,
            PlanExpr::Call(PlanCallee::Fn(_), _)
        ));
        assert!(reason(&map, "build").contains("Vector.fromList"));

        // Neither function can be certified. Releasing `load` lets it call
        // the optimized twin of `build`; the unexported original is dead.
        // Decline the stale plan instead of keeping that original alive.
        let (map, _) = plans(source);
        assert!(!map.contains_key("build"), "the original callee is dead");
        assert!(reason(&map, "load").contains("which the module does not contain"));
    }

    #[test]
    fn vector_get_prints_as_a_total_option_lookup() {
        let (map, types) = plans(
            r#"
module VectorRead
    intent = "A read-only Vector lookup returns Some in range and None outside it."
    exposes [at, atOr]

fn at(xs: Vector<Int>, i: Int) -> Option<Int>
    Vector.get(xs, i)

fn atOr(xs: Vector<Int>, i: Int) -> Int
    Option.withDefault(Vector.get(xs, i), 0)
"#,
        );
        let at = plan(&map, "at");
        assert_eq!(at.params, [PlanTy::Vec(Box::new(PlanTy::Int)), PlanTy::Int]);
        assert_eq!(at.ret, PlanTy::Option(Box::new(PlanTy::Int)));
        assert!(matches!(
            at.body,
            PlanExpr::Call(PlanCallee::Builtin(PlanBuiltin::VecGet), ref args)
                if args == &[PlanExpr::Local(0), PlanExpr::Local(1)]
        ));
        assert!(at.locals.contains(&PlanTy::Eqref));
        assert!(at.locals.contains(&PlanTy::Int));
        assert!(matches!(
            plan(&map, "atOr").body,
            PlanExpr::Call(PlanCallee::Lazy(PlanLazy::OptWithDefault), _)
        ));
        assert!(types.options.iter().any(|(t, _)| t == &PlanTy::Int));
    }

    const SRC: &str = r#"
module P
    intent = "printer probes"
    exposes [lit, add, cmpLit, andOr, named, pick, callee, caller, tail, mk, get, isNone, opt, shape, circle, area, greet, strMatch, intMatch, empty, pair, neg, divide, effectful, lst]
    effects [Console]

record Point
    x: Int
    y: Int

type Shape
    Circle(Int)
    Square(Int)

fn lit() -> Int
    7

fn add(a: Int, b: Int) -> Int
    a + b

fn cmpLit(a: Int) -> Bool
    a > 5

fn andOr(p: Bool, q: Bool) -> Bool
    Bool.or(Bool.and(p, q), Bool.not(p))

fn named(n: Int) -> Int
    m = n + 2
    m * m

fn pick(b: Bool, x: Int, y: Int) -> Int
    match b
        true -> x
        false -> y

fn callee(x: Int) -> Int
    x + 1

fn caller(x: Int) -> Int
    callee(callee(x))

fn tail(n: Int, acc: Int) -> Int
    match n <= 0
        true -> acc
        false -> tail(n - 1, acc + n)

fn mk(a: Int, b: Int) -> Point
    Point(x = a, y = b)

fn get(p: Point) -> Int
    p.y

fn isNone(o: Option<Int>) -> Bool
    match o
        Option.Some(_) -> false
        Option.None -> true

fn opt(o: Option<Int>) -> Int
    Option.withDefault(o, 0)

fn circle(r: Int) -> Shape
    Shape.Circle(r)

fn area(s: Shape) -> Int
    match s
        Shape.Circle(r) -> r * r
        Shape.Square(w) -> w * w

fn shape(s: Shape) -> Bool
    match s
        Shape.Circle(_) -> true
        _ -> false

fn greet(name: String) -> String
    "Hello, {name}"

fn strMatch(s: String) -> String
    match s
        "ab" -> "b"
        _ -> s

fn intMatch(n: Int) -> Int
    match n
        0 -> 10
        1 -> 11
        _ -> 12

fn empty() -> List<Int>
    []

fn pair(t: Tuple<Int, Int>) -> Int
    match t
        (a, _) -> a

fn neg(x: Int) -> Int
    -x

fn divide(a: Float, b: Float) -> Float
    a / b

fn effectful() -> Unit
    ! [Console.print]
    Console.print("x")

fn lst(xs: List<Int>) -> Int
    match xs
        [] -> 0
        [h, ..t] -> h
"#;

    #[test]
    fn every_admitted_node_prints_one_to_one() {
        let (map, types) = plans(SRC);
        use PlanExpr as E;
        let l = E::Local;
        let int = |k: i64| E::Literal(PlanLit::Int(k));
        let bin = |op, a, b| E::BinOp(op, Box::new(a), Box::new(b));
        assert_eq!(plan(&map, "lit").body, int(7));
        let add = plan(&map, "add");
        assert_eq!(add.params, [PlanTy::Int, PlanTy::Int]);
        // A tree of locals is computed on the machine word in a kept fn.
        assert!(matches!(
            add.body,
            E::IntWord(PlanWTree::Op(PlanBinOp::Add, _, _), _)
        ));
        assert_eq!(plan(&map, "cmpLit").body, bin(PlanBinOp::Gt, l(0), int(5)));
        assert!(matches!(
            plan(&map, "andOr").body,
            E::Call(PlanCallee::Builtin(PlanBuiltin::BoolOr), _)
        ));
        assert!(matches!(plan(&map, "named").body, E::Let(1, _, _)));
        assert!(matches!(plan(&map, "pick").body, E::If(..) | E::Match(..)));
        let caller = plan(&map, "caller");
        let E::Call(PlanCallee::Fn(callee_idx), args) = &caller.body else {
            panic!("caller body: {:?}", caller.body)
        };
        assert!(matches!(&args[0], E::Call(PlanCallee::Fn(i), _) if i == callee_idx));
        assert!(format!("{:?}", plan(&map, "tail").body).contains("TailCall"));
        assert!(matches!(plan(&map, "mk").body, E::RecordCreate(_, ref fs) if fs.len() == 2));
        assert!(matches!(plan(&map, "get").body, E::Project(_, 1, _)));
        assert!(matches!(
            plan(&map, "isNone").body,
            E::Match(_, ref arms) if matches!(arms[0].0, PlanPat::Ctor(PlanCtor::Some, _))
        ));
        assert!(matches!(
            plan(&map, "opt").body,
            E::Call(PlanCallee::Lazy(PlanLazy::OptWithDefault), _)
        ));
        assert!(matches!(
            plan(&map, "circle").body,
            E::Construct(PlanCtor::User(_, 0), PlanTy::Sum(_), _)
        ));
        let area = plan(&map, "area");
        assert!(matches!(area.body, E::Match(_, ref arms) if arms.len() == 2));
        assert!(
            area.locals.contains(&PlanTy::Eqref),
            "subject scratch declared"
        );
        assert!(matches!(
            plan(&map, "greet").body,
            E::Interp(ref parts) if parts.len() == 2
        ));
        assert!(matches!(
            plan(&map, "strMatch").body,
            E::Match(_, ref arms) if matches!(arms[0].0, PlanPat::LitStr(_))
        ));
        assert!(matches!(
            plan(&map, "intMatch").body,
            E::Match(_, ref arms) if arms[0].0 == PlanPat::LitInt(0) && arms[2].0 == PlanPat::Wild
        ));
        assert_eq!(plan(&map, "empty").body, E::List(PlanTy::Int, vec![]));
        assert!(matches!(
            plan(&map, "pair").body,
            E::Match(_, ref arms) if matches!(arms[0].0, PlanPat::Tuple(ref bs) if bs[1] == PLAN_NO_SLOT)
        ));
        // The type table names what the plans cite, from the emitter's registry.
        assert!(types.carrier.is_some() && types.str_.is_some());
        assert!(
            types
                .records
                .iter()
                .any(|r| r.fields == [PlanTy::Int, PlanTy::Int])
        );
        assert!(types.sums.iter().any(|s| s.ctors.len() == 2));
        assert!(types.str_segs.iter().any(|(b, _)| b == b"Hello, "));
    }

    const UPDATE_SRC: &str = r#"
module U
    intent = "record update printer probes"
    exposes [moveX, moveBoth, swapped]

record Box3
    x: Int
    y: Int
    z: Int

fn moveX(b: Box3, a: Int) -> Box3
    Box3.update(b, x = a)

fn moveBoth(b: Box3, a: Int) -> Box3
    Box3.update(b, x = a, z = a + 1)

fn swapped(b: Box3, a: Int) -> Box3
    Box3.update(b, z = a, x = a)
"#;

    /// `T.update` in declared order prints as the record built from the
    /// overrides and from projections of the base, as the emitter builds
    /// it; out of declared order it is refused.
    #[test]
    fn record_update_prints_as_create_from_base_fields() {
        let (map, _) = plans(UPDATE_SRC);
        use PlanExpr as E;
        let E::RecordCreate(tid, fs) = plan(&map, "moveX").body else {
            panic!("moveX: {:?}", plan(&map, "moveX").body)
        };
        assert_eq!(
            fs,
            vec![
                E::Local(1),
                E::Project(tid, 1, Box::new(E::Local(0))),
                E::Project(tid, 2, Box::new(E::Local(0))),
            ]
        );
        let E::RecordCreate(_, fs) = plan(&map, "moveBoth").body else {
            panic!("moveBoth")
        };
        assert!(matches!(
            fs.as_slice(),
            [E::Local(1), E::Project(_, 1, _), E::IntWord(..)]
        ));
        // Out of declared order the emitter parks the overrides in scratch
        // locals first; the function is refused.
        assert!(map["swapped"].is_err());
    }

    const DIV_SRC: &str = r#"
module D
    intent = "division printer probes"
    exposes [halve, low, guarded, guardedMod, unfused, notLiteral]

fn halve(p: Int) -> Int
    Int.div(p, 2)

fn low(v: Int) -> Int
    Int.mod(v, 256)

fn guarded(a: Int, d: Int) -> Int
    Result.withDefault(Int.div(a, d), 0)

fn guardedMod(a: Int, d: Int) -> Int
    Result.withDefault(Int.mod(a, d), 7)

fn unfused(a: Int, d: Int) -> Result<Int, String>
    Int.div(a, d)

fn notLiteral(a: Int, d: Int) -> Int
    Result.withDefault(Int.div(a, d), a)
"#;

    /// `Int.div` / `Int.mod` by a literal print as a node of the `Int` tree
    /// on the machine word; a variable divisor only fused under
    /// `Result.withDefault` with an Int literal default.
    #[test]
    fn division_prints_as_word_tree_or_fused_default() {
        let (map, _) = plans(DIV_SRC);
        use PlanExpr as E;
        let l = E::Local;
        let int = |k: i64| E::Literal(PlanLit::Int(k));
        let local = || Box::new(PlanWTree::Leaf(PlanWLeaf::Local(0)));
        let tree = |name: &str| match plan(&map, name).body {
            E::IntWord(t, _) => t,
            other => panic!("{name}: {other:?}"),
        };
        assert_eq!(tree("halve"), PlanWTree::DivLit(2, local()));
        assert_eq!(tree("low"), PlanWTree::ModLit(256, local()));
        let fused = |op, d| {
            E::Call(
                PlanCallee::Lazy(PlanLazy::ResWithDefault),
                vec![E::Call(PlanCallee::Builtin(op), vec![l(0), l(1)]), int(d)],
            )
        };
        assert_eq!(plan(&map, "guarded").body, fused(PlanBuiltin::IntDiv, 0));
        assert_eq!(plan(&map, "guardedMod").body, fused(PlanBuiltin::IntMod, 7));
        assert!(reason(&map, "unfused").contains("outside Result.withDefault"));
        assert!(reason(&map, "notLiteral").contains("not an Int literal"));
    }

    const PICK_SRC: &str = r#"
module P
    intent = "Int.min and Int.max printer probes"
    exposes [smaller, capped]

fn smaller(a: Int, b: Int) -> Int
    Int.min(a, b)

fn capped(i: Int) -> Int
    Int.max(i + 1, 0)
"#;

    /// `Int.min` / `Int.max` print as an operation of the `Int` tree the
    /// MIR marks for the machine word, literals as immediate leaves.
    #[test]
    fn min_and_max_print_in_the_word_tree() {
        let (map, _) = plans(PICK_SRC);
        use PlanWTree as T;
        let local = |i| Box::new(T::Leaf(PlanWLeaf::Local(i)));
        let PlanExpr::IntWord(t, _) = plan(&map, "smaller").body else {
            panic!("smaller: {:?}", plan(&map, "smaller").body)
        };
        assert_eq!(t, T::Pick(PlanPick::IntMin, local(0), local(1)));
        let PlanExpr::IntWord(t, _) = plan(&map, "capped").body else {
            panic!("capped: {:?}", plan(&map, "capped").body)
        };
        assert_eq!(
            t,
            T::Pick(
                PlanPick::IntMax,
                Box::new(T::Op(PlanBinOp::Add, local(0), Box::new(T::Lit(1)))),
                Box::new(T::Lit(0)),
            )
        );
    }

    /// A negation prints as the difference `0 - x` on the machine word: the
    /// printer has no negation template.
    #[test]
    fn a_negation_prints_as_a_difference_from_zero() {
        let (map, _) = plans(SRC);
        let PlanExpr::IntWord(t, _) = plan(&map, "neg").body else {
            panic!("neg: {:?}", plan(&map, "neg").body)
        };
        assert_eq!(
            t,
            PlanWTree::Op(
                PlanBinOp::Sub,
                Box::new(PlanWTree::Lit(0)),
                Box::new(PlanWTree::Leaf(PlanWLeaf::Local(0))),
            )
        );
    }

    const CMP_SRC: &str = r#"
module M
    intent = "t"
    exposes [below, atZero]

fn below(a: Int, b: Int) -> Bool
    a + 1 < b

fn atZero(a: Int) -> Bool
    a + 1 == 0
"#;

    /// A comparison of two trees, neither a literal, prints as one
    /// comparison node on the machine word; a literal side keeps the plain
    /// comparison (its tag test).
    #[test]
    fn a_comparison_of_two_trees_prints_as_one_node() {
        let (map, _) = plans(CMP_SRC);
        use PlanWTree as T;
        let local = |i| Box::new(T::Leaf(PlanWLeaf::Local(i)));
        let PlanExpr::IntCmp(op, a, b, _) = plan(&map, "below").body else {
            panic!("below: {:?}", plan(&map, "below").body)
        };
        assert_eq!(op, PlanBinOp::Lt);
        assert_eq!(a, T::Op(PlanBinOp::Add, local(0), Box::new(T::Lit(1))));
        assert_eq!(b, *local(1));
        assert!(matches!(
            plan(&map, "atZero").body,
            PlanExpr::BinOp(PlanBinOp::Eq, ..)
        ));
    }

    #[test]
    fn unadmitted_nodes_decline_by_name() {
        let (map, _) = plans(SRC);
        assert_eq!(reason(&map, "divide"), "BinOp Div");
        assert_eq!(reason(&map, "effectful"), "fn declares effects");
    }

    #[test]
    fn a_list_match_prints_its_two_arms() {
        let (map, _) = plans(SRC);
        let lst = plan(&map, "lst");
        let PlanExpr::Match(_, arms) = &lst.body else {
            panic!("lst body: {:?}", lst.body)
        };
        assert_eq!(arms[0].0, PlanPat::EmptyList);
        assert!(matches!(arms[1].0, PlanPat::Cons(h, t) if h != PLAN_NO_SLOT && h != t));
    }

    #[test]
    fn a_list_literal_prints_its_items_and_declares_its_cons_helper() {
        let (map, types) = plans(
            r#"
module L
    intent = "literal probes"
    exposes [three]

fn three(x: Int) -> List<Int>
    [x, 2, x]
"#,
        );
        let three = plan(&map, "three");
        let PlanExpr::List(PlanTy::Int, items) = &three.body else {
            panic!("three body: {:?}", three.body)
        };
        assert_eq!(items.len(), 3);
        assert!(types.list_cons.iter().any(|(t, _)| *t == PlanTy::Int));
    }

    #[test]
    fn a_try_prints_with_the_return_type_under_a_scope() {
        let (map, _) = plans(
            r#"
module T
    intent = "try probes"
    exposes [half, bumped, plain, unit, check]

fn half(n: Int) -> Result<Int, String>
    match n >= 0
        true -> Result.Ok(n)
        false -> Result.Err("negative")

fn bumped(n: Int) -> Result<Int, String>
    Result.Ok(half(n)? + 1)

fn plain(n: Int) -> Result<Int, String>
    half(n)

fn check(n: Int) -> Result<Unit, String>
    match n >= 0
        true -> Result.Ok(Unit)
        false -> Result.Err("negative")

fn unit(n: Int) -> Result<Int, String>
    _ok = check(n)?
    Result.Ok(n)
"#,
        );
        let ret = PlanTy::Result(Box::new(PlanTy::Int), Box::new(PlanTy::Str));
        let bumped = plan(&map, "bumped");
        let PlanExpr::Scope(inner) = &bumped.body else {
            panic!("bumped body: {:?}", bumped.body)
        };
        assert!(
            format!("{inner:?}").contains(&format!("Try(Call(Fn(")),
            "the `?` prints as a Try over the call: {inner:?}"
        );
        assert!(format!("{inner:?}").contains(&format!("{ret:?})")));
        // A body without `?` gets no scope.
        assert!(matches!(plan(&map, "plain").body, PlanExpr::Call(..)));
        assert_eq!(reason(&map, "unit"), "Try over a Result<Unit, _>");
    }

    #[test]
    fn an_int_interpolation_part_prints_as_the_formatter_call() {
        let (map, types) = plans(
            r#"
module I
    intent = "interpolation probes"
    exposes [show, flag]

fn show(n: Int) -> String
    "n = {n}"

fn flag(b: Bool) -> String
    "b = {b}"
"#,
        );
        let show = plan(&map, "show");
        let PlanExpr::Interp(parts) = &show.body else {
            panic!("show body: {:?}", show.body)
        };
        assert_eq!(
            parts[1],
            PlanExpr::Call(
                PlanCallee::Builtin(PlanBuiltin::StrFromInt),
                vec![PlanExpr::Local(0)]
            )
        );
        assert!(types.str_from_int.is_some(), "String.fromInt is declared");
        assert_eq!(
            reason(&map, "flag"),
            "InterpolatedStr (a part is not a String or an Int)"
        );
    }

    #[test]
    fn a_list_helper_call_prints_its_builtin_and_declares_its_helpers() {
        let (map, types) = plans(
            r#"
module L
    intent = "helper probes"
    exposes [front, size]

fn front(xs: List<String>, n: Int) -> List<String>
    List.take(xs, n)

fn size(xs: List<Int>) -> Int
    List.len(xs)
"#,
        );
        let front = plan(&map, "front");
        assert!(
            matches!(&front.body, PlanExpr::Call(PlanCallee::Builtin(PlanBuiltin::ListTake), args)
                if args.len() == 2),
            "front body: {:?}",
            front.body
        );
        let size = plan(&map, "size");
        assert!(matches!(
            &size.body,
            PlanExpr::Call(PlanCallee::Builtin(PlanBuiltin::ListLen), _)
        ));
        let has =
            |t: PlanTy, r: PlanListRole| types.list_helpers.iter().any(|x| x.0 == t && x.1 == r);
        assert!(has(PlanTy::Str, PlanListRole::Take));
        // `take` calls its instantiation's reverse helper, and its count goes
        // through `__aint_to_i64_sat`.
        assert!(has(PlanTy::Str, PlanListRole::Reverse));
        assert!(has(PlanTy::Int, PlanListRole::Len));
        assert!(types.int_sat.is_some());
    }
}
