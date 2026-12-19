//! Guarded WellFounded.fix models for the ordinary Lean backend.
//!
//! Every access and result obligation is re-proved by Lean. The wrappers have
//! the ordinary source names; helpers are the already emitted ordinary helpers.
//! No Aver verdict is imported as a Lean assumption.
use crate::ast::{BinOp, Literal, Type};
use crate::ir::proof_steps::{
    Def, LawRef, Proof, Script, ShrinkSpec,
    term::{self, Term},
};
use crate::ir::{
    FnId,
    hir::{ResolvedCallee, ResolvedCtor, ResolvedExpr, ResolvedPattern},
};
use std::collections::{BTreeMap, BTreeSet};

type Env = BTreeMap<String, String>;
pub(super) fn name(n: &str) -> String {
    let encoded = n
        .as_bytes()
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect::<String>();
    format!("__aver_src_{encoded}")
}
fn type_name(ctx: &crate::codegen::CodegenContext, id: crate::ir::TypeId) -> String {
    let key = &ctx.symbol_table.type_entry(id).key;
    let scope = key
        .scope_str()
        .map(super::syntax::aver_path_to_lean)
        .unwrap_or_else(|| super::lean_project_name(ctx));
    format!(
        "_root_.{scope}.{}",
        super::syntax::aver_path_to_lean(&key.name)
    )
}
fn ty(t: &Type, ctx: &crate::codegen::CodegenContext) -> Result<String, String> {
    Ok(match t {
        Type::Int => "Int".into(),
        Type::Bool => "Bool".into(),
        Type::Unit => "Unit".into(),
        Type::Str => "String".into(),
        Type::List(a) => format!("List ({})", ty(a, ctx)?),
        Type::Option(a) => format!("Option ({})", ty(a, ctx)?),
        Type::Named { id: Some(id), .. } => {
            let key = &ctx.symbol_table.type_entry(*id).key;
            if crate::codegen::proof_recognize::peano_type_named(ctx, &key.name).is_some() {
                "Nat".into()
            } else {
                type_name(ctx, *id)
            }
        }
        Type::Tuple(xs) if !xs.is_empty() => format!(
            "({})",
            xs.iter()
                .map(|t| ty(t, ctx))
                .collect::<Result<Vec<_>, _>>()?
                .join(" × ")
        ),
        _ => return Err(format!("joint Lean export does not yet support type {t:?}")),
    })
}
fn callees(t: &Term, out: &mut BTreeSet<FnId>) {
    if let ResolvedExpr::Call(ResolvedCallee::Fn(id), _) = t.node {
        out.insert(id);
    }
    let _ = term::map_children(t, &mut |c| {
        callees(c, out);
        Ok(c.clone())
    });
}
fn calls(d: &Def) -> BTreeSet<FnId> {
    let mut out = BTreeSet::new();
    callees(&d.body, &mut out);
    for (_, t) in &d.lets {
        callees(t, &mut out);
    }
    out
}
fn recursive(id: FnId, ds: &[Def]) -> bool {
    let mut todo: Vec<_> = ds
        .iter()
        .find(|d| d.fn_id == id)
        .map(calls)
        .unwrap_or_default()
        .into_iter()
        .collect();
    let mut seen = BTreeSet::new();
    while let Some(n) = todo.pop() {
        if n == id {
            return true;
        }
        if seen.insert(n) {
            if let Some(d) = ds.iter().find(|d| d.fn_id == n) {
                todo.extend(calls(d));
            }
        }
    }
    false
}

struct Export<'a> {
    s: &'a Script,
    results: &'a [LawRef],
    group: Vec<&'a Def>,
    ctx: &'a crate::codegen::CodegenContext,
    helpers: Vec<String>,
    fresh: usize,
}
impl Export<'_> {
    fn function(&self, id: FnId) -> String {
        super::joint::function_name(self.ctx, id)
    }

    fn def(&self, id: FnId) -> Result<&Def, String> {
        self.s
            .defs
            .iter()
            .find(|d| d.fn_id == id)
            .ok_or_else(|| "joint Lean export needs the called definition".into())
    }
    fn fresh(&mut self) -> String {
        self.fresh += 1;
        format!("j{}", self.fresh)
    }
    fn spec(&self, id: FnId) -> &ShrinkSpec {
        self.s
            .shrinks
            .iter()
            .find(|h| h.fn_id == id)
            .expect("member contract")
    }
    fn expr(&self, t: &Term, e: &Env) -> Result<String, String> {
        if let Some(i) = term::int_value(t) {
            return Ok(format!("({i} : Int)"));
        }
        let xs = |xs: &[Term]| {
            xs.iter()
                .map(|t| self.expr(t, e))
                .collect::<Result<Vec<_>, _>>()
        };
        Ok(match &t.node {
            ResolvedExpr::Ident(n) | ResolvedExpr::Resolved { name: n, .. } => {
                e.get(n).cloned().unwrap_or_else(|| name(n))
            }
            ResolvedExpr::Literal(Literal::Bool(b)) => b.to_string(),
            ResolvedExpr::Literal(Literal::Str(s)) => serde_json::to_string(s).unwrap(),
            ResolvedExpr::Call(ResolvedCallee::Fn(id), args) => {
                let head = self.function(*id);
                format!("({head} {})", xs(args)?.join(" "))
            }
            ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) => {
                let x = xs(args)?;
                match (b.as_str(), x.as_slice()) {
                    ("Bool.and", [a, b]) => format!("({a} && {b})"),
                    ("Bool.or", [a, b]) => format!("({a} || {b})"),
                    ("Bool.not", [a]) => format!("(!{a})"),
                    ("List.len", [a]) => format!("(({a}).length : Int)"),
                    ("List.prepend", [a, b]) => format!("({a} :: {b})"),
                    ("List.concat", [a, b]) => format!("({a} ++ {b})"),
                    _ => {
                        return Err(format!(
                            "joint Lean export does not yet support builtin {b}"
                        ));
                    }
                }
            }
            ResolvedExpr::BinOp(op, a, b) => {
                let (a, b) = (self.expr(a, e)?, self.expr(b, e)?);
                match op {
                    BinOp::Add => format!("({a} + {b})"),
                    BinOp::Sub => format!("({a} - {b})"),
                    BinOp::Mul => format!("({a} * {b})"),
                    BinOp::Lt => format!("decide ({a} < {b})"),
                    BinOp::Lte => format!("decide ({a} ≤ {b})"),
                    BinOp::Gt => format!("decide ({a} > {b})"),
                    BinOp::Gte => format!("decide ({a} ≥ {b})"),
                    BinOp::Eq => format!("decide ({a} = {b})"),
                    BinOp::Neq => format!("decide ({a} ≠ {b})"),
                    _ => return Err("joint Lean export does not yet support this operator".into()),
                }
            }
            ResolvedExpr::List(items) => format!("[{}]", xs(items)?.join(", ")),
            ResolvedExpr::Tuple(items) => format!("({})", xs(items)?.join(", ")),
            ResolvedExpr::Ctor(
                ResolvedCtor::User {
                    type_id,
                    name: variant,
                    ..
                },
                args,
            ) => {
                let values = xs(args)?;
                let source_type = &self.ctx.symbol_table.type_entry(*type_id).key.name;
                match crate::codegen::proof_recognize::peano_ctor_role(
                    self.ctx,
                    source_type,
                    variant,
                ) {
                    Some(crate::codegen::proof_recognize::PeanoCtor::Zero) => "0".into(),
                    Some(crate::codegen::proof_recognize::PeanoCtor::Succ) => {
                        format!("({} + 1)", values[0])
                    }
                    None => format!(
                        "({}.{} {})",
                        type_name(self.ctx, *type_id),
                        super::syntax::lean_ctor_name(variant),
                        values.join(" ")
                    ),
                }
            }
            ResolvedExpr::Match { subject, arms } => {
                if let [a, b] = arms.as_slice()
                    && let ResolvedPattern::Literal(Literal::Bool(first)) = &a.pattern
                    && (matches!(
                        b.pattern,
                        ResolvedPattern::Wildcard | ResolvedPattern::Ident(_)
                    ) || matches!(&b.pattern, ResolvedPattern::Literal(Literal::Bool(second)) if first != second))
                {
                    let value = self.expr(subject, e)?;
                    let condition = Self::truth(&value);
                    let condition = if *first {
                        condition
                    } else {
                        format!("¬ ({condition})")
                    };
                    let mut other = e.clone();
                    if let ResolvedPattern::Ident(n) = &b.pattern {
                        other.insert(n.clone(), value);
                    }
                    return Ok(format!(
                        "(if {condition} then {} else {})",
                        self.expr(&a.body, e)?,
                        self.expr(&b.body, &other)?
                    ));
                }
                let mut out = format!("(match {} with", self.expr(subject, e)?);
                for a in arms {
                    let (p, scope) = self.pattern(&a.pattern, e)?;
                    out.push_str(&format!(" | {p} => {}", self.expr(&a.body, &scope)?));
                }
                format!("{out})")
            }
            _ => return Err("joint Lean export does not yet support this expression".into()),
        })
    }
    fn prop(&self, t: &Term, e: &Env) -> Result<String, String> {
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node {
            match (b.as_str(), args.as_slice()) {
                ("Bool.and", [a, b]) => {
                    return Ok(format!("({} ∧ {})", self.prop(a, e)?, self.prop(b, e)?));
                }
                ("Bool.or", [a, b]) => {
                    return Ok(format!("({} ∨ {})", self.prop(a, e)?, self.prop(b, e)?));
                }
                ("Bool.not", [a]) => return Ok(format!("¬ ({})", self.prop(a, e)?)),
                _ => {}
            }
        }
        Ok(Self::truth(&self.expr(t, e)?))
    }
    fn truth(value: &str) -> String {
        match value {
            "true" => "True".into(),
            "false" => "False".into(),
            _ => value
                .strip_prefix("decide ")
                .map(str::to_string)
                .unwrap_or_else(|| format!("({value} : Bool) = true")),
        }
    }
    fn guard_prop(&self, d: &Def, e: &Env) -> Result<String, String> {
        self.spec(d.fn_id)
            .guard
            .as_ref()
            .map(|t| self.prop(t, e))
            .unwrap_or_else(|| Ok("True".into()))
    }
    fn atomic(t: &Term, h: &str, pad: &str) -> String {
        if let ResolvedExpr::Call(ResolvedCallee::Builtin(b), args) = &t.node {
            if b == "Bool.and" && args.len() == 2 {
                let a = format!("{h}_left");
                let z = format!("{h}_right");
                return format!(
                    "{pad}have {a} := {h}.1\n{pad}have {z} := {h}.2\n{}{}",
                    Self::atomic(&args[0], &a, pad),
                    Self::atomic(&args[1], &z, pad)
                );
            }
        }
        String::new()
    }
    fn pattern(&self, p: &ResolvedPattern, e: &Env) -> Result<(String, Env), String> {
        let mut env = e.clone();
        let mut bind = |n: &str| {
            if n == "_" {
                "_".into()
            } else {
                let v = name(n);
                env.insert(n.into(), v.clone());
                v
            }
        };
        let p = match p {
            ResolvedPattern::Wildcard => "_".into(),
            ResolvedPattern::Ident(n) => bind(n),
            ResolvedPattern::Literal(Literal::Bool(b)) => b.to_string(),
            ResolvedPattern::Literal(Literal::Int(i)) => i.to_string(),
            ResolvedPattern::EmptyList => "[]".into(),
            ResolvedPattern::Cons(h, t) => format!("{} :: {}", bind(h), bind(t)),
            ResolvedPattern::Ctor(ctor @ ResolvedCtor::User { .. }, bindings) => {
                let bindings = bindings.iter().map(|n| bind(n)).collect();
                super::pattern::emit_pattern(
                    &ResolvedPattern::Ctor(ctor.clone(), bindings),
                    self.ctx,
                )
            }
            ResolvedPattern::Tuple(items) if !items.is_empty() => {
                let mut patterns = Vec::new();
                for item in items {
                    let (pattern, scope) = self.pattern(item, &env)?;
                    patterns.push(pattern);
                    env = scope;
                }
                format!("({})", patterns.join(", "))
            }
            _ => return Err("joint Lean export does not yet support this pattern".into()),
        };
        Ok((p, env))
    }
    fn params(&self, d: &Def) -> Result<String, String> {
        d.params
            .iter()
            .zip(&d.param_types)
            .map(|(n, t)| Ok(format!("({} : {})", name(n), ty(t, self.ctx)?)))
            .collect::<Result<Vec<_>, String>>()
            .map(|p| p.join(" "))
    }
    fn args(&self, d: &Def) -> String {
        d.params
            .iter()
            .map(|n| name(n))
            .collect::<Vec<_>>()
            .join(" ")
    }
    fn ctor(&self, d: &Def) -> String {
        format!("Input.{}", name(&d.name))
    }
    fn guard(&self, d: &Def, e: &Env) -> Result<String, String> {
        match &self.spec(d.fn_id).guard {
            Some(t) => Ok(format!("({} : Bool) = true", self.expr(t, e)?)),
            None => Ok("True".into()),
        }
    }
    fn post(&self, d: &Def, e: &Env, r: &str) -> Result<String, String> {
        let call = crate::ast::Spanned::bare(ResolvedExpr::Call(
            ResolvedCallee::Fn(d.fn_id),
            d.params.iter().map(|n| term::var(n)).collect(),
        ));
        let mut env = e.clone();
        env.insert("__joint_answer".into(), r.into());
        let mut props = Vec::new();
        for law in self.results.iter().filter(|l| owns(&l.key, &d.name)) {
            let t = term::replace(&law.lhs, &call, &term::var("__joint_answer"))?;
            let q = self.prop(&t, &env)?;
            props.push(match &law.premise {
                Some(p) => format!("({} → {q})", self.prop(p, e)?),
                None => q,
            });
        }
        Ok(if props.is_empty() {
            "True".into()
        } else {
            props.join(" ∧ ")
        })
    }
    fn simp_defs(&self) -> String {
        let mut defs = vec![
            "Domain".into(),
            "Post".into(),
            "List.length_cons".into(),
            "List.length_nil".into(),
        ];
        defs.extend(self.helpers.clone());
        defs.extend(
            [
                "Bool.and_eq_true",
                "Bool.or_eq_true",
                "decide_eq_true_eq",
                "decide_eq_false_iff_not",
            ]
            .into_iter()
            .map(str::to_string),
        );
        defs.join(", ")
    }
    fn simplify_tactic(&self) -> String {
        format!("(try simp only [{}] at *)", self.simp_defs())
    }
    fn tactic(&self) -> String {
        format!(
            "first | ({} <;> ((try simp [*]) <;> omega)) | ((try simp_all [{}]) <;> (repeat' apply And.intro) <;> (first | exact decide_eq_true (by omega) | omega))",
            self.simplify_tactic(),
            self.simp_defs()
        )
    }
    fn decrease(&self, arity: usize) -> String {
        if arity == 1 {
            "omega".into()
        } else {
            format!(
                "first | (apply Prod.Lex.left; omega) | (apply Prod.Lex.right; {})",
                self.decrease(arity - 1)
            )
        }
    }
    // Evaluation-order continuation: each branch returns the requested Answer.
    fn walk(
        &mut self,
        t: &Term,
        e: &Env,
        indent: &str,
        mode: Mode,
        done: &dyn Fn(&mut Self, String, &str) -> Result<String, String>,
    ) -> Result<String, String> {
        if let ResolvedExpr::Match { subject, arms } = &t.node {
            return self.walk(subject, e, indent, mode, &|this, value, pad| {
                let eq = this.fresh();
                // Keep the failed literal tests in scope for the fallback.
                // A wildcard `match` arm alone does not give Lean those
                // exclusions when proving the original source equation.
                if let Some((fallback, literals)) = arms.split_last()
                    && !literals.is_empty()
                    && literals.iter().all(|a| matches!(a.pattern, ResolvedPattern::Literal(Literal::Int(_))))
                    && matches!(fallback.pattern, ResolvedPattern::Wildcard | ResolvedPattern::Ident(_))
                {
                    let mut out = String::new();
                    let mut branch_pad = pad.to_owned();
                    for arm in literals {
                        let ResolvedPattern::Literal(Literal::Int(i)) = &arm.pattern else { unreachable!() };
                        let test = this.fresh();
                        out.push_str(&format!("{branch_pad}by_cases {test} : {value} = ({i} : Int)\n{branch_pad}·\n"));
                        out.push_str(&this.walk(&arm.body, e, &format!("{branch_pad}  "), mode, done)?);
                        out.push_str(&format!("{branch_pad}·\n"));
                        branch_pad.push_str("  ");
                    }
                    let mut scope = e.clone();
                    if let ResolvedPattern::Ident(n) = &fallback.pattern {
                        scope.insert(n.clone(), value.clone());
                    }
                    out.push_str(&this.walk(&fallback.body, &scope, &branch_pad, mode, done)?);
                    return Ok(out);
                }
                // A proof-dependent Bool match cannot in general be rewritten
                // beneath its subtype result. A decidable proposition gives
                // the same branches and the standard dite reduction lemmas.
                if arms.len() == 2 {
                    let condition = match &arms[0].pattern {
                        ResolvedPattern::Literal(Literal::Bool(true)) => Some(Self::truth(&value)),
                        ResolvedPattern::Literal(Literal::Bool(false)) => Some(format!("¬ ({})", Self::truth(&value))),
                        ResolvedPattern::Literal(Literal::Int(i)) => Some(format!("{value} = ({i} : Int)")),
                        _ => None,
                    };
                    let fallback = matches!(arms[1].pattern, ResolvedPattern::Wildcard | ResolvedPattern::Ident(_))
                        || matches!((&arms[0].pattern, &arms[1].pattern),
                            (ResolvedPattern::Literal(Literal::Bool(a)), ResolvedPattern::Literal(Literal::Bool(b))) if a != b);
                    if let Some(condition) = condition.filter(|_| fallback) {
                        let mut out = format!("{pad}by_cases {eq} : {condition}\n");
                        for a in arms {
                            let mut scope = e.clone();
                            if let ResolvedPattern::Ident(n) = &a.pattern {
                                scope.insert(n.clone(), value.clone());
                            }
                            out.push_str(&format!("{pad}·\n"));
                            out.push_str(&this.walk(&a.body, &scope, &format!("{pad}  "), mode, done)?);
                        }
                        return Ok(out);
                    }
                }
                let cases = matches!(mode, Mode::Law)
                    && arms.iter().all(|a| matches!(a.pattern,
                        ResolvedPattern::Literal(Literal::Bool(_))
                        | ResolvedPattern::EmptyList | ResolvedPattern::Cons(_, _)));
                let command = if cases { "cases" } else { "match" };
                let mut out = format!("{pad}{command} {eq} : {value} with\n");
                for a in arms {
                    let (mut p, scope) = this.pattern(&a.pattern, e)?;
                    if cases {
                        p = match &a.pattern {
                            ResolvedPattern::EmptyList => "nil".into(),
                            ResolvedPattern::Cons(h, t) => format!("cons {} {}", name(h), name(t)),
                            _ => p,
                        };
                    }
                    out.push_str(&format!("{pad}| {p} =>\n"));
                    if let ResolvedPattern::Literal(Literal::Bool(b)) = &a.pattern {
                        let condition = Self::truth(&value);
                        let known = if *b {
                            condition
                        } else {
                            format!("¬ ({condition})")
                        };
                        out.push_str(&format!(
                            "{pad}  have {eq}_known : {known} := by simpa using {eq}\n"
                        ));
                    }
                    out.push_str(&this.walk(&a.body, &scope, &format!("{pad}  "), mode, done)?);
                }
                Ok(out)
            });
        }
        self.arguments(t, 0, e, indent, mode, done)
    }
    fn arguments(
        &mut self,
        t: &Term,
        k: usize,
        e: &Env,
        pad: &str,
        mode: Mode,
        done: &dyn Fn(&mut Self, String, &str) -> Result<String, String>,
    ) -> Result<String, String> {
        let children = term::children(t);
        if k < children.len() {
            return self.walk(children[k], e, pad, mode, &|this, v, pad| {
                let n = this.fresh();
                let mut scope = e.clone();
                scope.insert(n.clone(), v);
                let t = term::with_child(t, k, term::var(&n));
                this.arguments(&t, k + 1, &scope, pad, mode, done)
            });
        }
        if let ResolvedExpr::Call(ResolvedCallee::Fn(id), args) = &t.node {
            if self.group.iter().any(|d| d.fn_id == *id) {
                let d = self.def(*id)?.clone();
                let h = self.fresh();
                let r = self.fresh();
                let values = args
                    .iter()
                    .map(|a| self.expr(a, e))
                    .collect::<Result<Vec<_>, _>>()?;
                let at: Env = d
                    .params
                    .iter()
                    .cloned()
                    .zip(values.iter().cloned())
                    .collect();
                let guard = self.guard(&d, &at)?;
                let args = values.join(" ");
                let target = format!("({} {args})", self.ctor(&d));
                let mut out = format!("{pad}have {h} : {guard} := by {}\n", self.tactic());
                let guard_prop = self.guard_prop(&d, &at)?;
                out.push_str(&format!(
                    "{pad}have {h}_known : {guard_prop} := by simpa using {h}\n"
                ));
                if let Some(guard) = &self.spec(*id).guard {
                    out.push_str(&Self::atomic(guard, &format!("{h}_known"), pad));
                }
                let value = match mode {
                    Mode::Step => format!("{r}_value"),
                    Mode::Law => format!("({} {args})", self.function(d.fn_id)),
                };
                let predicate = self.post(&d, &at, &value)?;
                match mode {
                    Mode::Step => {
                        let arity = self.spec(*id).entries.len();
                        out.push_str(&format!("{pad}let {r} := rec ⟨{target}, {h}⟩ (by dsimp [Rel, rank, Prod.lex, Nat.lt_wfRel, measure, invImage, InvImage]; {} <;> ({}))\n",self.simplify_tactic(),self.decrease(arity)));
                        out.push_str(&format!("{pad}let {value} : {} := {r}.val\n{pad}have {value}_eq : {value} = {r}.val := rfl\n{pad}have {r}_post : {predicate} := {r}.property\n{pad}clear_value {value}\n",ty(&d.ret, self.ctx)?));
                    }
                    Mode::Law => {
                        out.push_str(&format!(
                            "{pad}have {r}_post : {predicate} := {} {args} {h}\n",
                            name(&format!("{}.post", d.name))
                        ));
                    }
                }
                let selected: Vec<_> = self
                    .results
                    .iter()
                    .filter(|l| owns(&l.key, &d.name))
                    .collect();
                for (i, law) in selected.iter().enumerate() {
                    // A stronger premise need not hold at this call. Retain
                    // its implication in r_post for simp/omega; do not ask
                    // term elaboration to manufacture an optional proof.
                    if law.premise.is_some() && law.premise != self.spec(*id).guard {
                        continue;
                    }
                    let projection = if selected.len() == 1 {
                        String::new()
                    } else {
                        format!(
                            "{}{}",
                            ".2".repeat(i),
                            if i + 1 < selected.len() { ".1" } else { "" }
                        )
                    };
                    let conditional = law.premise.is_some();
                    let premise = if conditional {
                        format!(" (by {})", self.tactic())
                    } else {
                        String::new()
                    };
                    out.push_str(&format!(
                        "{pad}have {r}_bound{i} := ({r}_post{projection}){premise}\n"
                    ));
                    out.push_str(&Self::atomic(&law.lhs, &format!("{r}_bound{i}"), pad));
                }
                out.push_str(&done(self, value, pad)?);
                return Ok(out);
            }
        }
        done(self, self.expr(t, e)?, pad)
    }
    fn body(
        &mut self,
        d: &Def,
        e: &Env,
        pad: &str,
        mode: Mode,
        done: &dyn Fn(&mut Self, String, &str) -> Result<String, String>,
    ) -> Result<String, String> {
        self.bindings(d, 0, e, pad, mode, done)
    }
    fn bindings(
        &mut self,
        d: &Def,
        i: usize,
        e: &Env,
        pad: &str,
        mode: Mode,
        done: &dyn Fn(&mut Self, String, &str) -> Result<String, String>,
    ) -> Result<String, String> {
        if let Some((n, v)) = d.lets.get(i) {
            self.walk(v, e, pad, mode, &|this, value, pad| {
                let fresh = this.fresh();
                let mut scope = e.clone();
                scope.insert(n.clone(), fresh.clone());
                Ok(format!(
                    "{pad}let {fresh} := {value}\n{}",
                    this.bindings(d, i + 1, &scope, pad, mode, done)?
                ))
            })
        } else {
            self.walk(&d.body, e, pad, mode, done)
        }
    }
}
#[derive(Copy, Clone)]
enum Mode {
    Step,
    Law,
}

/// One ordinary model per function and raw lemmas for every group publication.
pub(super) fn export(s: &Script, ctx: &crate::codegen::CodegenContext) -> Result<String, String> {
    let Proof::Joint { results, .. } = &s.proof else {
        return Err("not a joint proof".into());
    };
    let group: Vec<_> = s
        .shrinks
        .iter()
        .map(|h| {
            s.defs
                .iter()
                .find(|d| d.fn_id == h.fn_id)
                .ok_or("missing definition")
        })
        .collect::<Result<_, _>>()?;
    if group.is_empty() {
        return Err("empty joint group".into());
    }
    if !s.consts.is_empty() || !s.decls.recs.is_empty() {
        return Err("joint Lean export does not yet render records or constants".into());
    }
    let mut x = Export {
        s,
        results,
        group,
        ctx,
        helpers: Vec::new(),
        fresh: 0,
    };
    for d in &s.defs {
        if !x.group.iter().any(|g| g.fn_id == d.fn_id) && !recursive(d.fn_id, &s.defs) {
            x.helpers.push(x.function(d.fn_id));
        }
    }
    let namespace = super::joint::namespace(s);
    let mut out = format!(
        "namespace {namespace}\nset_option linter.unusedVariables false\nset_option linter.unusedSimpArgs false\nset_option maxRecDepth 8192\nset_option maxHeartbeats 2000000\n"
    );
    out.push_str("\ninductive Input where\n");
    for d in &x.group {
        out.push_str(&format!("  | {} {}\n", name(&d.name), x.params(d)?));
    }
    out.push_str("\nabbrev Domain : Input → Prop\n");
    for d in &x.group {
        out.push_str(&format!(
            "  | .{} {} => {}\n",
            name(&d.name),
            x.args(d),
            x.guard(d, &Env::new())?
        ));
    }
    out.push_str("\nabbrev Output : Input → Type\n");
    for d in &x.group {
        out.push_str(&format!(
            "  | .{} {} => {}\n",
            name(&d.name),
            x.args(d),
            ty(&d.ret, ctx)?
        ));
    }
    out.push_str("\nabbrev Post (i : Input) : Output i → Prop :=\n  match i with\n");
    for d in &x.group {
        out.push_str(&format!(
            "  | .{} {} => fun (answer : {}) => {}\n",
            name(&d.name),
            x.args(d),
            ty(&d.ret, ctx)?,
            x.post(d, &Env::new(), "answer")?
        ));
    }
    for law in results {
        let d = x
            .group
            .iter()
            .find(|d| owns(&law.key, &d.name))
            .ok_or("result has no group member")?;
        let premise = law
            .premise
            .as_ref()
            .map(|p| x.prop(p, &Env::new()))
            .transpose()?
            .unwrap_or_else(|| "True".into());
        out.push_str(&format!(
            "\ntheorem {} {} (h : {premise}) : Domain ({} {}) := by\n  {}\n",
            name(&format!("{}.guard", law.key)),
            x.params(d)?,
            x.ctor(d),
            x.args(d),
            x.tactic()
        ));
    }
    let arity = x.spec(x.group[0].fn_id).entries.len();
    let rankty = vec!["Nat"; arity].join(" × ");
    let mut relation = "(fun a b : Nat => a < b)".to_string();
    for _ in 1..arity {
        relation = format!("Prod.Lex (fun a b : Nat => a < b) ({relation})");
    }

    let mut rel = "Nat.lt_wfRel".to_string();
    for _ in 1..arity {
        rel = format!("Prod.lex Nat.lt_wfRel ({rel})");
    }
    out.push_str(&format!("\ndef rank : Input → {rankty}\n"));
    for d in &x.group {
        let es = x
            .spec(d.fn_id)
            .entries
            .iter()
            .map(|t| x.expr(t, &Env::new()).map(|e| format!("({e}).toNat")))
            .collect::<Result<Vec<_>, _>>()?;
        out.push_str(&format!(
            "  | .{} {} => ({})\n",
            name(&d.name),
            x.args(d),
            es.join(", ")
        ));
    }
    out.push_str(&format!(
        r#"
abbrev State := {{i : Input // Domain i}}
abbrev Answer (s : State) := {{r : Output s.val // Post s.val r}}
def Rel (a b : State) : Prop := ({relation}) (rank a.val) (rank b.val)
theorem wf : WellFounded (Rel) :=
  (invImage (fun s : State => rank s.val) ({rel})).wf

def step (s : State)
    (rec : (t : State) → Rel t s → Answer t) : Answer s := by
  rcases s with ⟨s, h⟩
  cases s with
"#
    ));
    for d in x.group.clone() {
        out.push_str(&format!(
            "  | {} {} =>\n    have initial_domain : {} := by simpa [Domain] using h\n    change {{r : {} // {}}}\n",
            name(&d.name),
            x.args(d),
            x.guard_prop(d, &Env::new())?,
            ty(&d.ret, ctx)?,
            x.post(d, &Env::new(), "r")?
        ));
        if let Some(guard) = &x.spec(d.fn_id).guard {
            out.push_str(&Export::atomic(guard, "initial_domain", "    "));
        }
        out.push_str(
            &x.body(d, &Env::new(), "    ", Mode::Step, &|this, value, pad| {
                Ok(format!("{pad}exact ⟨{value}, by {}⟩\n", this.tactic()))
            })?,
        );
    }
    out.push_str("\ndef checked : (s : State) → Answer s := WellFounded.fix (wf) (step)\ntheorem checked_eq (s : State) : checked s = step s (fun t _ => checked t) := WellFounded.fix_eq (wf) (step) s\n");
    for d in &x.group {
        let (f, ps, args, c) = (x.function(d.fn_id), x.params(d)?, x.args(d), x.ctor(d));
        let declared = super::aver_name_to_lean(&ctx.symbol_table.fn_entry(d.fn_id).key.name);
        out.push_str(&format!(
            r#"
opaque {outside} {ps} : {ret} := default

end {namespace}
open {namespace} in
def {declared} {ps} : {ret} :=
  if h : Domain ({c} {args}) then (checked ⟨{c} {args}, h⟩).val else {outside} {args}

namespace {namespace}
set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

theorem {at} {ps} (h : Domain ({c} {args})) :
    {f} {args} = (checked ⟨{c} {args}, h⟩).val := by unfold {f}; exact dite_eq_left h

theorem {value} {ps} (h : Domain ({c} {args})) :
    (checked ⟨{c} {args}, h⟩).val = {f} {args} := ({at} {args} h).symm

theorem {post} {ps} (h : Domain ({c} {args})) :
    Post ({c} {args}) ({f} {args}) := by
  rw [{at} {args} h]
  exact (checked ⟨{c} {args}, h⟩).property
"#,
            ret = ty(&d.ret, ctx)?,
            outside = name(&format!("{}.outside", d.name)),
            at = name(&format!("{}.at", d.name)),
            value = name(&format!("{}.value", d.name)),
            post = name(&format!("{}.post", d.name))
        ));
    }

    for d in x.group.clone() {
        let actual: Vec<_> = d.params.iter().map(|n| term::var(n)).collect();
        let body = term::subst(&d.body, &d.outer(&actual)?)?;
        let source = x.expr(&body, &Env::new())?;
        let (f, ps, args, c) = (x.function(d.fn_id), x.params(d)?, x.args(d), x.ctor(d));
        out.push_str(&format!("\ntheorem {eq} {ps} (h : Domain ({c} {args})) :\n    {f} {args} = {source} := by\n  rw [{at} {args} h, checked_eq]\n  dsimp only [step]\n", eq=name(&format!("{}.equation", d.name)), at=name(&format!("{}.at",d.name))));
        out.push_str(&x.body(d, &Env::new(), "  ", Mode::Law, &|this, _, pad| {
            let mut simp = vec!["step".into(), "Domain".into(), "Post".into(), "id".into()];
            simp.extend(this.helpers.clone());
            simp.extend(this.group.iter().map(|d| name(&format!("{}.value", d.name))));
            Ok(format!(
                "{pad}(try simp [{0}, *]) <;> (first | rfl | (split <;> (try simp_all [{0}]) <;> (first | rfl | omega)))\n",
                simp.join(", ")
            ))
        })?);
        out.push_str(&format!(
            "#print axioms {}\n",
            name(&format!("{}.equation", d.name))
        ));
    }

    for theorem in &ctx.proof_ir.law_theorems {
        if let Some(script) = &theorem.steps
            && matches!(&script.proof, Proof::Joint { .. })
            && script.shrinks == s.shrinks
        {
            out.push_str(&x.publication(script)?);
        }
    }
    out.push_str(&format!("\nend {namespace}\n"));
    Ok(out)
}

fn owns(key: &str, function: &str) -> bool {
    key.rsplit_once('.')
        .is_some_and(|(owner, _)| owner == function)
}

impl Export<'_> {
    fn publication(&mut self, s: &Script) -> Result<String, String> {
        let x = self;
        let ob = &s.obligation;
        let ps = ob
            .types
            .iter()
            .map(|(n, t)| Ok(format!("({} : {})", name(n), ty(t, x.ctx)?)))
            .collect::<Result<Vec<_>, String>>()?
            .join(" ");
        let premise = ob
            .premise
            .as_ref()
            .map(|p| {
                x.expr(p, &Env::new())
                    .map(|p| format!("(h : ({p} : Bool) = true)"))
            })
            .transpose()?
            .unwrap_or_default();
        let publication = name(&ob.key);
        let mut out = format!(
            "\n-- Original publication: {}\ntheorem {publication} {ps} {premise} :\n    ({} : Bool) = ({} : Bool) := by\n",
            ob.key,
            x.expr(&ob.lhs, &Env::new())?,
            x.expr(&ob.rhs, &Env::new())?
        );
        if let Some(id) = ob.ends {
            let d = x.def(id)?.clone();
            out.push_str(&x.body(&d, &Env::new(), "  ", Mode::Law, &|this, _, pad| {
                Ok(format!("{pad}{}\n", this.tactic()))
            })?);
        } else {
            let d = x
                .group
                .iter()
                .find(|d| owns(&ob.key, &d.name))
                .ok_or("publication has no member")?;
            out.push_str(&format!(
                "  have hp := {} {} ({} {} (by {}))\n  {}\n",
                name(&format!("{}.post", d.name)),
                x.args(d),
                name(&format!("{}.guard", ob.key)),
                x.args(d),
                x.tactic(),
                x.tactic()
            ));
        }
        out.push_str(&format!("\n#print axioms {publication}\n"));
        Ok(out)
    }
}
