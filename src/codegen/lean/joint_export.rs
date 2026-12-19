//! Independent, guarded WellFounded.fix model of a checked joint group.
//!
//! This export is deliberately separate from the ordinary Lean function emitter.
//! Every access and result obligation is re-proved by Lean; an unsupported term
//! fails the export. Outside recursive helpers are universally quantified fields,
//! with no equations. No Aver verdict is imported as a Lean axiom.
use crate::ast::{BinOp, Literal, Type};
use crate::ir::proof_steps::{
    Def, LawRef, Proof, Script, ShrinkSpec,
    term::{self, Term},
};
use crate::ir::{
    FnId,
    hir::{ResolvedCallee, ResolvedExpr, ResolvedPattern},
};
use std::collections::{BTreeMap, BTreeSet};

type Env = BTreeMap<String, String>;
fn name(n: &str) -> String {
    format!("«src.{}»", n.replace('»', "_"))
}
fn ty(t: &Type) -> Result<String, String> {
    Ok(match t {
        Type::Int => "Int".into(),
        Type::Bool => "Bool".into(),
        Type::Unit => "Unit".into(),
        Type::Str => "String".into(),
        Type::List(a) => format!("List ({})", ty(a)?),
        Type::Option(a) => format!("Option ({})", ty(a)?),
        Type::Tuple(xs) if !xs.is_empty() => xs
            .iter()
            .map(ty)
            .collect::<Result<Vec<_>, _>>()?
            .join(" × "),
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
    opaque: BTreeSet<FnId>,
    helpers: Vec<String>,
    fresh: usize,
}
impl Export<'_> {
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
                let d = self.def(*id)?;
                let head = if self.opaque.contains(id) {
                    format!("ctx.{}", name(&d.name))
                } else {
                    format!("{} ctx", name(&d.name))
                };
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
            ResolvedExpr::Match { subject, arms } => {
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
            _ => return Err("joint Lean export does not yet support this pattern".into()),
        };
        Ok((p, env))
    }
    fn params(&self, d: &Def) -> Result<String, String> {
        d.params
            .iter()
            .zip(&d.param_types)
            .map(|(n, t)| Ok(format!("({} : {})", name(n), ty(t)?)))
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
        for law in self
            .results
            .iter()
            .filter(|l| l.key.starts_with(&format!("{}.", d.name)))
        {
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
    fn tactic(&self) -> String {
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
        format!(
            "(try simp only [{}] at *) <;> ((try simp [*]) <;> omega)",
            defs.join(", ")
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
                    Mode::Law => format!("({} ctx {args})", name(&d.name)),
                };
                let predicate = self.post(&d, &at, &value)?;
                match mode {
                    Mode::Step => {
                        let arity = self.spec(*id).entries.len();
                        out.push_str(&format!("{pad}let {r} := rec ⟨{target}, {h}⟩ (by dsimp [Rel, rank, Prod.lex, Nat.lt_wfRel, measure, invImage, InvImage]; {} <;> ({}))\n",self.tactic().replace(" <;> ((try simp [*]) <;> omega)",""),self.decrease(arity)));
                        out.push_str(&format!("{pad}let {value} : {} := {r}.val\n{pad}have {value}_eq : {value} = {r}.val := rfl\n{pad}have {r}_post : {predicate} := {r}.property\n{pad}clear_value {value}\n",ty(&d.ret)?));
                    }
                    Mode::Law => {
                        out.push_str(&format!(
                            "{pad}have {r}_post : {predicate} := {} ctx {args} {h}\n",
                            name(&format!("{}.post", d.name))
                        ));
                    }
                }
                let selected: Vec<_> = self
                    .results
                    .iter()
                    .filter(|l| l.key.starts_with(&format!("{}.", d.name)))
                    .collect();
                for (i, law) in selected.iter().enumerate() {
                    let projection = if selected.len() == 1 {
                        String::new()
                    } else {
                        format!(
                            "{}{}",
                            ".2".repeat(i),
                            if i + 1 < selected.len() { ".1" } else { "" }
                        )
                    };
                    let premise = if law.premise.is_some() {
                        format!(" {h}_known")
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

/// A standalone Lean file for one original publication and all of its group.
/// Its `original` theorem has exactly that publication's Bool statement.
pub fn export(s: &Script) -> Result<String, String> {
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
    for law in results {
        let d = group
            .iter()
            .find(|d| law.key.starts_with(&format!("{}.", d.name)))
            .ok_or("result has no group member")?;
        let guard = &s
            .shrinks
            .iter()
            .find(|h| h.fn_id == d.fn_id)
            .expect("member")
            .guard;
        if &law.premise != guard {
            return Err(
                "joint Lean export currently needs each result premise to equal its member guard"
                    .into(),
            );
        }
    }
    if group.is_empty() {
        return Err("empty joint group".into());
    }
    if !s.consts.is_empty() || !s.decls.sums.is_empty() || !s.decls.recs.is_empty() {
        return Err(
            "joint standalone Lean export does not yet render declared types or constants".into(),
        );
    }
    let opaque = s
        .defs
        .iter()
        .filter(|d| !group.iter().any(|g| g.fn_id == d.fn_id) && recursive(d.fn_id, &s.defs))
        .map(|d| d.fn_id)
        .collect();
    let mut x = Export {
        s,
        results,
        group,
        opaque,
        helpers: Vec::new(),
        fresh: 0,
    };
    let mut out="import Lean\nset_option linter.unusedVariables false\nset_option linter.unusedSimpArgs false\nset_option maxRecDepth 8192\nset_option maxHeartbeats 2000000\nnamespace AverJoint\n\nstructure Context where\n".to_string();
    if x.opaque.is_empty() {
        out.push_str("  unit : Unit := ()\n");
    }
    for d in s.defs.iter().filter(|d| x.opaque.contains(&d.fn_id)) {
        let mut ts = d
            .param_types
            .iter()
            .map(ty)
            .collect::<Result<Vec<_>, _>>()?;
        ts.push(ty(&d.ret)?);
        out.push_str(&format!("  {} : {}\n", name(&d.name), ts.join(" → ")));
    }
    let mut todo: Vec<_> = s
        .defs
        .iter()
        .filter(|d| !x.group.iter().any(|g| g.fn_id == d.fn_id) && !x.opaque.contains(&d.fn_id))
        .collect();
    let mut emitted = x.opaque.clone();
    while !todo.is_empty() {
        let i = todo
            .iter()
            .position(|d| calls(d).iter().all(|id| emitted.contains(id)))
            .ok_or("outside helper depends on the joint group")?;
        let d = todo.remove(i);
        let mut env = Env::new();
        out.push_str(&format!(
            "\ndef {} (ctx : Context) {} : {} :=\n",
            name(&d.name),
            x.params(d)?,
            ty(&d.ret)?
        ));
        for (n, v) in &d.lets {
            out.push_str(&format!("  let {} := {}\n", name(n), x.expr(v, &env)?));
            env.insert(n.clone(), name(n));
        }
        out.push_str(&format!("  {}\n", x.expr(&d.body, &env)?));
        x.helpers.push(name(&d.name));
        emitted.insert(d.fn_id);
    }
    out.push_str("\ninductive Input where\n");
    for d in &x.group {
        out.push_str(&format!("  | {} {}\n", name(&d.name), x.params(d)?));
    }
    out.push_str("\nabbrev Domain (ctx : Context) : Input → Prop\n");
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
            ty(&d.ret)?
        ));
    }
    out.push_str(
        "\nabbrev Post (ctx : Context) (i : Input) : Output i → Prop :=\n  match i with\n",
    );
    for d in &x.group {
        out.push_str(&format!(
            "  | .{} {} => fun (answer : {}) => {}\n",
            name(&d.name),
            x.args(d),
            ty(&d.ret)?,
            x.post(d, &Env::new(), "answer")?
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
    out.push_str(&format!("\ndef rank (ctx : Context) : Input → {rankty}\n"));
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
abbrev State (ctx : Context) := {{i : Input // Domain ctx i}}
abbrev Answer (ctx : Context) (s : State ctx) := {{r : Output s.val // Post ctx s.val r}}
def Rel (ctx : Context) (a b : State ctx) : Prop := ({relation}) (rank ctx a.val) (rank ctx b.val)
theorem wf (ctx : Context) : WellFounded (Rel ctx) :=
  (invImage (fun s : State ctx => rank ctx s.val) ({rel})).wf

def step (ctx : Context) (s : State ctx)
    (rec : (t : State ctx) → Rel ctx t s → Answer ctx t) : Answer ctx s := by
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
            ty(&d.ret)?,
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
    out.push_str("\ndef checked (ctx : Context) : (s : State ctx) → Answer ctx s := WellFounded.fix (wf ctx) (step ctx)\ntheorem checked_eq (ctx : Context) (s : State ctx) : checked ctx s = step ctx s (fun t _ => checked ctx t) := WellFounded.fix_eq (wf ctx) (step ctx) s\n");
    for d in &x.group {
        let (f, ps, args, c) = (name(&d.name), x.params(d)?, x.args(d), x.ctor(d));
        out.push_str(&format!(
            r#"
def {f} (ctx : Context) {ps} : {ret} :=
  if h : Domain ctx ({c} {args}) then (checked ctx ⟨{c} {args}, h⟩).val else default

theorem {at} (ctx : Context) {ps} (h : Domain ctx ({c} {args})) :
    {f} ctx {args} = (checked ctx ⟨{c} {args}, h⟩).val := by unfold {f}; exact dite_eq_left h

theorem {value} (ctx : Context) {ps} (h : Domain ctx ({c} {args})) :
    (checked ctx ⟨{c} {args}, h⟩).val = {f} ctx {args} := ({at} ctx {args} h).symm

theorem {post} (ctx : Context) {ps} (h : Domain ctx ({c} {args})) :
    Post ctx ({c} {args}) ({f} ctx {args}) := by
  rw [{at} ctx {args} h]
  exact (checked ctx ⟨{c} {args}, h⟩).property
"#,
            ret = ty(&d.ret)?,
            at = name(&format!("{}.at", d.name)),
            value = name(&format!("{}.value", d.name)),
            post = name(&format!("{}.post", d.name))
        ));
    }

    for d in x.group.clone() {
        let actual: Vec<_> = d.params.iter().map(|n| term::var(n)).collect();
        let body = term::subst(&d.body, &d.outer(&actual)?)?;
        let source = x.expr(&body, &Env::new())?;
        let (f, ps, args, c) = (name(&d.name), x.params(d)?, x.args(d), x.ctor(d));
        out.push_str(&format!("\ntheorem {eq} (ctx : Context) {ps} (h : Domain ctx ({c} {args})) :\n    {f} ctx {args} = {source} := by\n  rw [{at} ctx {args} h, checked_eq]\n  dsimp only [step]\n", eq=name(&format!("{}.equation", d.name)), at=name(&format!("{}.at",d.name))));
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

    let ob = &s.obligation;
    let ps = ob
        .types
        .iter()
        .map(|(n, t)| Ok(format!("({} : {})", name(n), ty(t)?)))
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
    out.push_str(&format!("\n-- Original publication: {}\ntheorem original (ctx : Context) {ps} {premise} :\n    ({} : Bool) = ({} : Bool) := by\n",ob.key,x.expr(&ob.lhs,&Env::new())?,x.expr(&ob.rhs,&Env::new())?));
    if let Some(id) = ob.ends {
        let d = x.def(id)?.clone();
        out.push_str(&x.body(&d, &Env::new(), "  ", Mode::Law, &|this, _, pad| {
            Ok(format!("{pad}{}\n", this.tactic()))
        })?);
    } else {
        let d = x
            .group
            .iter()
            .find(|d| ob.key.starts_with(&format!("{}.", d.name)))
            .ok_or("publication has no member")?;
        out.push_str(&format!(
            "  have hp := {} ctx {} (by {})\n  {}\n",
            name(&format!("{}.post", d.name)),
            x.args(d),
            x.tactic(),
            x.tactic()
        ));
    }
    out.push_str("\n#print axioms original\nend AverJoint\n");
    Ok(out)
}
