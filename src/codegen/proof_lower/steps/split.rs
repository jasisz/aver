//! A split on a `match` subject: where evaluation stops at a call of a
//! definition whose body is a `match` on a subject that is not a
//! constructor or a literal yet, the proof goes on in one case per
//! constructor of the subject's sum or list type, with the subject stated
//! equal to it, or, where the arms are literals and a last catch-all, in one
//! case per arm: the subject equal to each literal, then different from all
//! of them. The cases are the ones the `match` itself reads, so nothing is
//! guessed.

use crate::ast::Type;
use crate::ir::hir::{ResolvedCallee, ResolvedCtor, ResolvedExpr, ResolvedPattern};
use crate::ir::identity::FnId;
use crate::ir::proof_steps::term::{self, Term, canon};
use crate::ir::proof_steps::{Eqn, Proof, SplitCase, SplitCtor};

use super::env::Env;

/// The names a constructor's fields take, with their types.
type Fields = Vec<(String, Option<Type>)>;

/// A subject to split on: the call whose `match` reads it, the subject at
/// that call, and each constructor with the names its fields take in the
/// arms (or `x`) and their types.
pub(crate) struct Stuck {
    /// The definition whose `match` reads the subject; `None` for a
    /// `match` that stands in a side as it is.
    fn_id: Option<FnId>,
    pub(crate) on: Term,
    ctors: Vec<(SplitCtor, Fields)>,
    /// Where `on` is a call of a recursive definition stopped at its own
    /// subject: the split on that subject, tried where this one does not
    /// close.
    opened: Option<Box<Stuck>>,
}

impl Stuck {
    /// A `match` standing in the term itself whose arms read literals.
    pub(super) fn is_literal_match(&self) -> bool {
        self.fn_id.is_none()
            && self.opened.is_none()
            && self
                .ctors
                .iter()
                .all(|(c, _)| matches!(c, SplitCtor::Lit(_) | SplitCtor::Other))
    }
}

fn mentions_any(t: &Term, names: &[String]) -> bool {
    let mut fv = Vec::new();
    term::free_vars(t, &mut fv);
    fv.iter().any(|n| names.contains(n))
}

/// Substitute a given everywhere, with one ordinary congruence step per
/// occurrence. Match binders shadow the given; capture is refused by subst.
fn replace_given_with_proof(
    t: &Term,
    var: &str,
    value: &Term,
    hyp: &str,
) -> Result<(Term, Proof), String> {
    fn first_hole(t: &Term, var: &str) -> Option<Term> {
        if matches!(&t.node, ResolvedExpr::Ident(n) if n == var) {
            return Some(term::hole());
        }
        let mut found = false;
        let mut index = 0;
        let context = term::map_children(t, &mut |child| {
            let shadowed = match &t.node {
                ResolvedExpr::Match { arms, .. } if index > 0 => {
                    term::pattern_binders(&arms[index - 1].pattern)
                        .iter()
                        .any(|n| n == var)
                }
                _ => false,
            };
            index += 1;
            if !found
                && !shadowed
                && let Some(ctx) = first_hole(child, var)
            {
                found = true;
                return Ok(ctx);
            }
            Ok(child.clone())
        })
        .ok()?;
        found.then_some(context)
    }
    // Validate capture before constructing any step, including occurrences in
    // arms that the normal evaluator has not selected yet.
    term::subst(t, &[(var.to_string(), value.clone())])?;
    let mut chain = super::chain::Chain::new(t);
    while let Some(ctx) = first_hole(chain.cur(), var) {
        let next = term::plug(&ctx, value);
        chain.push(
            Proof::Congr {
                ctx,
                inner: Box::new(Proof::Hyp(hyp.into())),
            },
            next,
        );
    }
    Ok(chain.finish())
}

/// Whether two constructors are the same one of the program.
fn same_ctor(a: &ResolvedCtor, b: &ResolvedCtor) -> bool {
    match (a, b) {
        (ResolvedCtor::User { ctor_id: x, .. }, ResolvedCtor::User { ctor_id: y, .. }) => x == y,
        (ResolvedCtor::Builtin(x), ResolvedCtor::Builtin(y)) => x == y,
        _ => false,
    }
}

/// `t` with the last arm of each `match` in it, where that arm is `_` and
/// the arms before it name every constructor of the subject's type but one,
/// written as that constructor over wildcard parts (`_ -> l` after `Param`,
/// `Succ`, `Max` and `IMax` is `Level.Zero -> l`; `_` after `[]` is
/// `[_, .._]`). The match selects the same arm for every value, and an
/// induction along the function then has one arm per constructor, which is
/// what its cases are.
pub(crate) fn name_last_arms(
    t: &Term,
    inputs: &crate::codegen::proof_lower::ProofLowerInputs,
) -> Term {
    let t =
        term::map_children(t, &mut |c| Ok(name_last_arms(c, inputs))).unwrap_or_else(|_| t.clone());
    let ResolvedExpr::Match { subject, arms } = &t.node else {
        return t;
    };
    let Some((last, named)) = arms.split_last() else {
        return t;
    };
    if !matches!(last.pattern, ResolvedPattern::Wildcard) || named.is_empty() {
        return t;
    }
    let list =
        |p: &ResolvedPattern| matches!(p, ResolvedPattern::EmptyList | ResolvedPattern::Cons(..));
    let pattern = if named.iter().all(|a| list(&a.pattern)) {
        let nil = named
            .iter()
            .any(|a| matches!(a.pattern, ResolvedPattern::EmptyList));
        let cons = named
            .iter()
            .any(|a| matches!(a.pattern, ResolvedPattern::Cons(..)));
        match (nil, cons) {
            (true, false) => ResolvedPattern::Cons("_".into(), "_".into()),
            (false, true) => ResolvedPattern::EmptyList,
            _ => return t,
        }
    } else {
        let mut seen: Vec<&ResolvedCtor> = Vec::new();
        for arm in named {
            match &arm.pattern {
                ResolvedPattern::Ctor(c @ ResolvedCtor::User { .. }, _) => seen.push(c),
                _ => return t,
            }
        }
        let Some(variants) = variants_of(inputs, seen[0], subject.ty()) else {
            return t;
        };
        let mut missing = variants
            .iter()
            .filter(|(c, _)| !seen.iter().any(|s| same_ctor(s, c)));
        let (Some((c, fields)), None) = (missing.next(), missing.next()) else {
            return t;
        };
        ResolvedPattern::Ctor(c.clone(), vec!["_".to_string(); fields.len()])
    };
    let mut arms: Vec<crate::ir::hir::ResolvedMatchArm> = named.to_vec();
    arms.push(crate::ir::hir::ResolvedMatchArm {
        pattern,
        body: last.body.clone(),
        binding_slots: std::sync::OnceLock::new(),
    });
    let out = crate::ast::Spanned::new(
        ResolvedExpr::Match {
            subject: subject.clone(),
            arms: crate::ast::shared::vec(arms),
        },
        t.line,
    );
    if let Some(ty) = t.ty() {
        out.set_ty(ty.clone());
    }
    out
}

/// Every constructor of the sum type `c` belongs to, as the program
/// declares it, with the types of its fields: in declaration order, and
/// for Option and Result in the order Lean declares them (`none` before
/// `some`, `error` before `ok`), their fields typed by `subject_ty` when
/// it is given. `None` for a record, a resource, or a type not found.
pub(crate) fn variants_of(
    inputs: &crate::codegen::proof_lower::ProofLowerInputs,
    c: &ResolvedCtor,
    subject_ty: Option<&Type>,
) -> Option<Vec<(ResolvedCtor, Vec<Option<Type>>)>> {
    use crate::ir::hir::BuiltinCtor;
    let builtin = |b: BuiltinCtor, fields: Vec<Option<Type>>| (ResolvedCtor::Builtin(b), fields);
    match c {
        ResolvedCtor::Builtin(BuiltinCtor::OptionNone | BuiltinCtor::OptionSome) => {
            let t = match subject_ty {
                Some(Type::Option(t)) => Some((**t).clone()),
                _ => None,
            };
            Some(vec![
                builtin(BuiltinCtor::OptionNone, Vec::new()),
                builtin(BuiltinCtor::OptionSome, vec![t]),
            ])
        }
        ResolvedCtor::Builtin(BuiltinCtor::ResultOk | BuiltinCtor::ResultErr) => {
            let (ok, err) = match subject_ty {
                Some(Type::Result(ok, err)) => (Some((**ok).clone()), Some((**err).clone())),
                _ => (None, None),
            };
            Some(vec![
                builtin(BuiltinCtor::ResultErr, vec![err]),
                builtin(BuiltinCtor::ResultOk, vec![ok]),
            ])
        }
        ResolvedCtor::User { type_id, .. } => {
            let symbols = inputs.symbol_table;
            let entry = symbols.type_entry_if_present(*type_id)?;
            if entry.is_product || entry.is_capability_resource {
                return None;
            }
            let crate::ast::TypeDef::Sum { variants, .. } =
                super::finite::type_def(inputs, entry.key.scope_str(), &entry.key.name)?
            else {
                return None;
            };
            if variants.len() != entry.variants.len() {
                return None;
            }
            Some(
                entry
                    .variants
                    .iter()
                    .zip(variants)
                    .map(|(id, v)| {
                        let ctor = ResolvedCtor::User {
                            ctor_id: *id,
                            type_id: *type_id,
                            name: symbols.ctor_entry(*id).name.clone(),
                        };
                        let types = v
                            .fields
                            .iter()
                            .map(|f| Some(crate::types::parse_type_str(f)))
                            .collect();
                        (ctor, types)
                    })
                    .collect(),
            )
        }
        _ => None,
    }
}

impl Env<'_> {
    /// Open a tuple given before evaluating a joint continuation. Its one
    /// constructor supplies the equality to every later occurrence, including
    /// projections outside the match that originally reads the tuple.
    pub(super) fn split_tuple_given(
        &mut self,
        typed: &[(String, Type)],
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Result<Proof, String>> {
        let (name, ty, fields) = typed.iter().find_map(|(name, ty)| {
            let Type::Tuple(fields) = ty else { return None };
            Some((name, ty, fields))
        })?;
        let on = term::var(name);
        on.set_ty(ty.clone());
        Some(self.split_once(
            Stuck {
                fn_id: None,
                on,
                ctors: vec![(SplitCtor::Tuple, fields.iter().enumerate()
                .map(|(i, ty)| (format!("{name}Part{i}"), Some(ty.clone())))
                .collect())],
                opened: None,
            },
            lhs,
            rhs,
            depth,
            true,
        ))
    }

    /// The cases a `match` with these arms splits its subject into: `[]`
    /// and `[h, ..t]` for a list pattern, every variant of the sum type of
    /// a constructor pattern, and one per arm for Int, text or Bool
    /// literals with a last catch-all, or the sole constructor of a tuple.
    /// `None` for a record or literals without a last catch-all.
    fn split_ctors(
        &self,
        arms: &[crate::ir::hir::ResolvedMatchArm],
        subject_ty: Option<&Type>,
    ) -> Option<Vec<(SplitCtor, Fields)>> {
        use crate::ast::Literal;
        use crate::ir::hir::BuiltinCtor;
        if let Some(Type::Tuple(fields)) = subject_ty {
            let parts = arms.iter().find_map(|arm| match &arm.pattern {
                ResolvedPattern::Tuple(parts) => Some(parts),
                _ => None,
            })?;
            if parts.len() != fields.len() {
                return None;
            }
            let fields = parts
                .iter()
                .zip(fields)
                .map(|(part, ty)| {
                    let name = match part {
                        ResolvedPattern::Ident(name) => name.clone(),
                        ResolvedPattern::Wildcard => "x".into(),
                        _ => return None,
                    };
                    Some((name, Some(ty.clone())))
                })
                .collect::<Option<Fields>>()?;
            return Some(vec![(SplitCtor::Tuple, fields)]);
        }
        if let [lits @ .., last] = arms
            && !lits.is_empty()
            && crate::ir::proof_steps::claim::is_catch_all(&last.pattern)
            && lits.iter().all(|a| {
                matches!(
                    &a.pattern,
                    ResolvedPattern::Literal(
                        Literal::Int(_) | Literal::BigInt(_) | Literal::Str(_) | Literal::Bool(_)
                    )
                )
            })
        {
            let mut out: Vec<(SplitCtor, Fields)> = lits
                .iter()
                .filter_map(|a| match &a.pattern {
                    ResolvedPattern::Literal(l) => Some((SplitCtor::Lit(l.clone()), Vec::new())),
                    _ => None,
                })
                .collect();
            out.push((SplitCtor::Other, Vec::new()));
            return Some(out);
        }
        let mut list = false;
        let mut sum = None;
        let mut builtin = None;
        for arm in arms {
            match &arm.pattern {
                ResolvedPattern::EmptyList | ResolvedPattern::Cons(..) => list = true,
                ResolvedPattern::Ctor(c @ ResolvedCtor::User { .. }, _) => sum = Some(c.clone()),
                ResolvedPattern::Ctor(ResolvedCtor::Builtin(b), _) => builtin = Some(*b),
                ResolvedPattern::Wildcard | ResolvedPattern::Ident(_) => {}
                _ => return None,
            }
        }
        let names_in = |pick: &dyn Fn(&ResolvedPattern) -> bool, n: usize| -> Vec<String> {
            arms.iter()
                .find(|a| pick(&a.pattern))
                .map(|a| match &a.pattern {
                    ResolvedPattern::Cons(h, t) => vec![h.clone(), t.clone()],
                    ResolvedPattern::Ctor(_, ns) => ns.clone(),
                    _ => Vec::new(),
                })
                .filter(|ns| ns.len() == n)
                .unwrap_or_else(|| vec!["_".to_string(); n])
                .into_iter()
                .map(|s| if s == "_" { "x".to_string() } else { s })
                .collect()
        };
        if list && (sum.is_some() || builtin.is_some()) {
            return None;
        }
        if list {
            let elem = match subject_ty {
                Some(Type::List(e)) => Some((**e).clone()),
                _ => None,
            };
            let cons = names_in(&|p| matches!(p, ResolvedPattern::Cons(..)), 2);
            return Some(vec![
                (SplitCtor::Nil, Vec::new()),
                (
                    SplitCtor::Cons,
                    vec![
                        (cons[0].clone(), elem),
                        (cons[1].clone(), subject_ty.cloned()),
                    ],
                ),
            ]);
        }
        // Option and Result take their fields' types from the subject's.
        let one = match (sum, builtin, subject_ty) {
            (Some(c), None, _) => c,
            (
                None,
                Some(b @ (BuiltinCtor::OptionSome | BuiltinCtor::OptionNone)),
                Some(Type::Option(_)),
            )
            | (
                None,
                Some(b @ (BuiltinCtor::ResultOk | BuiltinCtor::ResultErr)),
                Some(Type::Result(..)),
            ) => ResolvedCtor::Builtin(b),
            _ => return None,
        };
        let out = variants_of(self.inputs, &one, subject_ty)?
            .into_iter()
            .map(|(ctor, types)| {
                let names = names_in(
                    &|p| matches!(p, ResolvedPattern::Ctor(c, _) if same_ctor(c, &ctor)),
                    types.len(),
                );
                (
                    SplitCtor::Ctor(ctor),
                    names.into_iter().zip(types).collect(),
                )
            })
            .collect();
        Some(out)
    }

    /// The innermost call in `t` of a definition whose `match` stops at its
    /// subject as it stands (an argument's call before the call, the
    /// subject's own calls before the subject). A recursive definition only
    /// when `recursive`: in a goal, induction is the step for those.
    pub(crate) fn stuck_subject(&mut self, t: &Term, recursive: bool) -> Option<Stuck> {
        self.stuck_subject_for(t, recursive, false)
    }

    /// In structural induction a list candidate needs a checked size bound.
    /// Skip unrelated list parameters while walking arguments, so they do
    /// not hide a later container of children of the inductive value.
    pub(crate) fn structural_subject(&mut self, t: &Term) -> Option<Stuck> {
        self.stuck_subject_for(t, true, true)
    }

    fn stuck_subject_for(&mut self, t: &Term, recursive: bool, bounded: bool) -> Option<Stuck> {
        if let ResolvedExpr::Match { subject, arms } = &t.node {
            return self.stuck_match(subject, arms, recursive, bounded);
        }
        let idle = super::eval::idle_count(t);
        for (i, c) in term::children(t).into_iter().enumerate() {
            if idle && i > 0 {
                break;
            }
            if let Some(found) = self.stuck_subject_for(c, recursive, bounded) {
                return Some(found);
            }
        }
        let ResolvedExpr::Call(ResolvedCallee::Fn(id), args) = &t.node else {
            return None;
        };
        if !recursive && self.inputs.recursive_fns.contains(id) {
            return None;
        }
        let def = self.def(*id)?;
        let ResolvedExpr::Match { subject, arms } = &def.body.node else {
            return None;
        };
        let ctors = self.split_ctors(arms, subject.ty())?;
        let outer = def.outer(args).ok()?;
        let on = canon(&term::subst(subject, &outer).ok()?);
        // The subject's type, which a variable put in its place may lack.
        if on.ty().is_none()
            && let Some(ty) = subject.ty()
        {
            on.set_ty(ty.clone());
        }
        if let Some(inner) = self.stuck_subject_for(&on, recursive, bounded) {
            return Some(inner);
        }
        if bounded
            && matches!(on.ty(), Some(Type::List(_)))
            && self.structural_list_bound(&on).is_none()
        {
            return None;
        }
        // A subject that is a call of a recursive definition whose own
        // `match` stops at its subject: where the cases of the call's value
        // do not close, which know nothing of what the call was given, that
        // subject is split on, so the call opens in each case.
        let opened = match &on.node {
            ResolvedExpr::Call(ResolvedCallee::Fn(g), _)
                if !recursive && self.inputs.recursive_fns.contains(g) =>
            {
                self.met_recursive.set(true);
                self.open_recursive
                    .then(|| self.stuck_subject(&on, true))
                    .flatten()
                    .filter(|inner| inner.fn_id == Some(*g))
                    .map(Box::new)
            }
            _ => None,
        };
        // A given of a finite type, or a field of one, is split into every
        // value instead (see [`super::finite`]).
        let mut root = &on;
        while let ResolvedExpr::Attr(o, _) = &root.node {
            root = o;
        }
        let finite = matches!(&root.node, ResolvedExpr::Ident(n) if self.finite.contains(n));
        let nested_list = matches!(on.ty(), Some(Type::List(_)))
            && self
                .length_ih
                .as_ref()
                .is_some_and(|ih| ih.structural && ih.nested_lists.len() < 2);
        let tuple = matches!(on.ty(), Some(Type::Tuple(_)));
        let indexed = self.structural_indexed_read(&on);
        if (finite && !tuple)
            || (mentions_any(&on, &self.split_binders) && !nested_list && !tuple && !indexed)
            || self.hyp_for(&on).is_some()
        {
            return None;
        }
        let fuel = self.fuel;
        let ev = self.whnf(&on);
        self.fuel = fuel;
        let ev = ev.ok()?;
        // A subject that evaluates further is left to evaluation, unless it
        // is a call of a definition that does not recurse and stops at a call
        // of one that does, which no arm reads: then the subject as it stands
        // is split on (`x = parse(text)?` over a recursive parser).
        let recursive_call = |t: &Term| {
            matches!(&t.node, ResolvedExpr::Call(ResolvedCallee::Fn(f), _)
                if self.inputs.recursive_fns.contains(f))
        };
        let stops_at_recursion = || {
            matches!(&on.node, ResolvedExpr::Call(ResolvedCallee::Fn(_), _))
                && !recursive_call(&on)
                && recursive_call(ev.chain.cur())
                && super::eval::select_arm(arms, ev.chain.cur(), &self.hyps).is_none()
        };
        if (!ev.chain.is_empty() && !stops_at_recursion())
            || super::eval::select_arm(arms, &on, &self.hyps).is_some()
        {
            return None;
        }
        Some(Stuck {
            fn_id: Some(*id),
            on,
            ctors,
            opened,
        })
    }

    /// A `match` standing in a side (a definition opened at an arm whose
    /// body is itself a `match`), stopped at its subject as it stands: the
    /// subject's own calls first, then the subject.
    fn stuck_match(
        &mut self,
        subject: &Term,
        arms: &[crate::ir::hir::ResolvedMatchArm],
        recursive: bool,
        bounded: bool,
    ) -> Option<Stuck> {
        if let Some(inner) = self.stuck_subject_for(subject, recursive, bounded) {
            return Some(inner);
        }
        let on = canon(subject);
        if on.ty().is_none()
            && let Some(ty) = subject.ty()
        {
            on.set_ty(ty.clone());
        }
        // A list that mentions a name an earlier split bound is left to the
        // ordinary list search. Its variable split substitutes into the claim
        // AND the induction hypotheses; a constructor split here only adds an
        // equality, and can keep splitting the right-hand tail while hiding
        // the list builtin that blocks the left-hand side. Joint/nested goals
        // may still need that split here, and structural induction admits it
        // through its checked size bound. A plain list variable that mentions
        // no such name is still split here: refusing it too sends some goals
        // to the table, where matching can run for many minutes.
        let nested_list = matches!(on.ty(), Some(Type::List(_))) && (self.open_nested || bounded);
        // A typed subject, including a fresh result in a joint goal and
        // locals bound by an outer match. Literal splits carry inequalities
        // for the final catch-all, just as a definition's literal match does.
        // The type must be known: the Lean export reads the split by it.
        match on.ty() {
            Some(
                Type::Int
                | Type::Str
                | Type::Bool
                | Type::Named { .. }
                | Type::Tuple(_)
                | Type::Option(_)
                | Type::Result(_, _)
                | Type::List(_),
            ) => {}
            _ => return None,
        }
        if bounded
            && matches!(on.ty(), Some(Type::List(_)))
            && self.structural_list_bound(&on).is_none()
        {
            return None;
        }
        let ctors = self.split_ctors(arms, on.ty())?;
        // A primitive field bound by an outer constructor match can itself
        // select a literal arm. This is a finite case split, not descent
        // into another recursive field; the catch-all keeps every inequality.
        let literal_field = matches!(&on.node, ResolvedExpr::Ident(_))
            && ctors
                .iter()
                .all(|(ctor, _)| matches!(ctor, SplitCtor::Lit(_) | SplitCtor::Other));
        if (mentions_any(&on, &self.split_binders)
            && !matches!(on.ty(), Some(Type::Tuple(_)))
            && !nested_list
            && !literal_field
            && !self.structural_indexed_read(&on))
            || self.hyp_for(&on).is_some()
        {
            return None;
        }
        let fuel = self.fuel;
        let ev = self.whnf(&on);
        self.fuel = fuel;
        let ev = ev.ok()?;
        if !ev.chain.is_empty() || super::eval::select_arm(arms, &on, &self.hyps).is_some() {
            return None;
        }
        Some(Stuck {
            fn_id: None,
            on,
            ctors,
            opened: None,
        })
    }

    /// An indexed child introduced during size induction is another place
    /// to use the ordinary Option split. The successful branch still has
    /// to prove its strict size premise; a repeated subject is excluded by
    /// hyp_for and the normal depth/fuel budgets still apply.
    fn structural_indexed_read(&self, on: &Term) -> bool {
        self.length_ih.as_ref().is_some_and(|ih| ih.structural)
            && matches!(&on.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
                if b == "Vector.get" && xs.len() == 2)
    }

    /// `lhs = rhs` in one case per constructor of `st.on`, each under the
    /// hypothesis that `st.on` is that constructor applied to fresh names;
    /// where that does not close, by the split `st.opened`, with the script
    /// as it was.
    pub(crate) fn split_on(
        &mut self,
        mut st: Stuck,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Result<Proof, String> {
        let Some(opened) = st.opened.take() else {
            return self.split_once(st, lhs, rhs, depth, false);
        };
        let marks = (self.laws.len(), self.used.len(), self.used_consts.len());
        self.split_once(st, lhs, rhs, depth, false).or_else(|_| {
            self.laws.truncate(marks.0);
            self.used.truncate(marks.1);
            self.used_consts.truncate(marks.2);
            self.split_on(*opened, lhs, rhs, depth)
        })
    }

    /// With `replace_given`, `st.on` is a given and each case states the
    /// claim about its constructor, as a law about that form is stated.
    pub(super) fn split_once(
        &mut self,
        st: Stuck,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
        replace_given: bool,
    ) -> Result<Proof, String> {
        // The depth bounds the leaves. Opening a tuple makes one case out of
        // one, so in the second search it costs nothing.
        let opens_tuple = matches!(st.ctors.as_slice(), [(SplitCtor::Tuple, _)]);
        let deeper = if self.open_nested && opens_tuple {
            depth
        } else {
            depth - 1
        };
        let hyp = self.fresh_hyp();
        let mut taken = self.givens.clone();
        for t in [lhs, rhs, &st.on] {
            term::free_vars(t, &mut taken);
        }
        for (n, e) in &self.hyps {
            taken.push(n.clone());
            term::free_vars(&e.lhs, &mut taken);
            term::free_vars(&e.rhs, &mut taken);
        }
        taken.extend(self.split_binders.iter().cloned());
        let lits: Vec<Term> = st
            .ctors
            .iter()
            .filter_map(|(c, _)| match c {
                SplitCtor::Lit(l) => {
                    let k = canon(&crate::ast::Spanned::bare(ResolvedExpr::Literal(l.clone())));
                    if let Some(ty) = st.on.ty() {
                        k.set_ty(ty.clone());
                    }
                    Some(k)
                }
                _ => None,
            })
            .collect();
        let mut cases = Vec::new();
        for (ctor, fields) in st.ctors {
            let mut binders = Vec::new();
            // The catch-all case names one hypothesis per literal.
            if matches!(ctor, SplitCtor::Other) {
                binders = lits.iter().map(|_| self.fresh_hyp()).collect();
            }
            for (base, _) in &fields {
                let start = self.split_binders.len();
                let name = (0..)
                    .map(|k| format!("{base}_c{}", start + k))
                    .find(|c| !taken.contains(c) && self.constant(c).is_none())
                    .expect("an unused name");
                taken.push(name.clone());
                binders.push(name);
            }
            let case = SplitCase {
                ctor,
                binders: binders.clone(),
                proof: Proof::Refl(term::boolean(true)),
            };
            // A hypothesis that evaluated no further before may now.
            let saved = self.split_binders.len();
            let barren = std::mem::take(&mut self.barren);
            let base = self.hyps.len();
            let cuts = match case.value() {
                Some(value) => {
                    if let ResolvedExpr::Ctor(_, vars)
                    | ResolvedExpr::Call(_, vars)
                    | ResolvedExpr::Tuple(vars) = &value.node
                    {
                        for (v, (_, ty)) in vars.iter().zip(&fields) {
                            if let Some(ty) = ty {
                                v.set_ty(ty.clone());
                            }
                        }
                    }
                    if let Some(ty) = st.on.ty() {
                        value.set_ty(ty.clone());
                    }
                    self.split_binders.extend(binders.iter().cloned());
                    self.hyps
                        .push((hyp.clone(), Eqn::new(st.on.clone(), value.clone())));
                    // Each hypothesis about `st.on` is stated again about
                    // the constructor, so it still applies once evaluation
                    // has read `st.on` as it; then one stated before the
                    // split may evaluate to the other Bool, and the case
                    // cannot happen.
                    self.restated(&st.on, &hyp, &value)
                }
                None => {
                    for (name, k) in binders.iter().zip(&lits) {
                        self.hyps
                            .push((name.clone(), crate::ir::proof_steps::unequal(&st.on, k)));
                    }
                    Vec::new()
                }
            };
            for (name, fact, said, _, _) in &cuts {
                self.hyps
                    .push((name.clone(), Eqn::new(fact.clone(), term::boolean(*said))));
            }
            let finite: Vec<_> = binders
                .iter()
                .zip(&fields)
                .filter_map(|(name, (_, ty))| {
                    Some((
                        name.clone(),
                        super::finite::finite_of(
                            self.inputs,
                            ty.as_ref()?,
                            self.law_scope.as_deref(),
                            4,
                        )?,
                    ))
                })
                .collect();
            let attempt = self.mark();
            let transported = if replace_given {
                let ResolvedExpr::Ident(var) = &st.on.node else {
                    return Err("only a given is replaced by its cases".into());
                };
                let value = case
                    .value()
                    .ok_or("a case without a value replaces nothing")?;
                if let ResolvedExpr::Ctor(_, vars)
                | ResolvedExpr::Call(_, vars)
                | ResolvedExpr::Tuple(vars) = &value.node
                {
                    for (v, (_, ty)) in vars.iter().zip(&fields) {
                        if let Some(ty) = ty {
                            v.set_ty(ty.clone());
                        }
                    }
                }
                if let Some(ty) = st.on.ty() {
                    value.set_ty(ty.clone());
                }
                Some((
                    replace_given_with_proof(lhs, var, &value, &hyp)?,
                    replace_given_with_proof(rhs, var, &value, &hyp)?,
                ))
            } else {
                None
            };
            let (goal_lhs, goal_rhs) = transported
                .as_ref()
                .map(|((l, _), (r, _))| (l, r))
                .unwrap_or((lhs, rhs));
            let proof = match self.refute_a_hypothesis() {
                Ok(Some(contradiction)) => Ok(Proof::Absurd {
                    contradiction: Box::new(contradiction),
                    lhs: canon(goal_lhs),
                    rhs: canon(goal_rhs),
                }),
                Ok(None) => match case
                    .value()
                    .is_none()
                    .then(|| self.covered_by_literals(&st.on, &lits, goal_lhs, goal_rhs))
                    .flatten()
                {
                    Some(absurd) => Ok(absurd),
                    None => self.prove_by_evaluation(goal_lhs, goal_rhs, deeper),
                },
                Err(e) => Err(e),
            }
            .or_else(|why| {
                if finite.is_empty() {
                    return Err(why);
                }
                // The constructor has introduced typed local variables. The
                // existing enum step covers them just as it covers parameters.
                // Keep the ordinary proof first and the same finite-case cap.
                self.rewind(attempt);
                self.prove_by_cases(&finite, goal_lhs, goal_rhs, deeper)
            })
            .map(|body| match transported {
                Some(((l, lp), (r, rp))) => Proof::Trans {
                    terms: vec![canon(lhs), l, r, canon(rhs)],
                    steps: vec![lp, body, Proof::Symm(Box::new(rp))],
                },
                None => body,
            })
            .map(|body| {
                cuts.into_iter()
                    .rev()
                    .fold(body, |body, (name, fact, said, to_fact, from)| {
                        if said {
                            // `fact = e.lhs = true`.
                            return Proof::Have {
                                name,
                                proof: Box::new(Proof::Trans {
                                    terms: vec![fact.clone(), from.0.clone(), term::boolean(true)],
                                    steps: vec![Proof::Symm(Box::new(to_fact)), Proof::Hyp(from.1)],
                                }),
                                fact,
                                body: Box::new(body),
                            };
                        }
                        // A hypothesis stated false: where `fact` is true,
                        // `true = fact = e.lhs = false`.
                        let contradiction = Proof::Trans {
                            terms: vec![
                                term::boolean(true),
                                fact.clone(),
                                from.0.clone(),
                                term::boolean(false),
                            ],
                            steps: vec![
                                Proof::Symm(Box::new(Proof::Hyp(name.clone()))),
                                Proof::Symm(Box::new(to_fact)),
                                Proof::Hyp(from.1),
                            ],
                        };
                        Proof::Cases {
                            on: fact,
                            hyp: name,
                            if_true: Box::new(Proof::Absurd {
                                contradiction: Box::new(contradiction),
                                lhs: canon(lhs),
                                rhs: canon(rhs),
                            }),
                            if_false: Box::new(body),
                        }
                    })
            });
            self.hyps.truncate(base);
            self.split_binders.truncate(saved);
            self.barren = barren;
            cases.push(SplitCase {
                proof: proof?,
                ..case
            });
        }
        if let Some(id) = st.fn_id {
            self.mark_used(id);
        }
        Ok(Proof::Split {
            on: st.on,
            hyp,
            cases,
        })
    }

    /// `lhs = rhs` in the catch-all case of a split of the Int `on` on the
    /// literals `lits`, when the hypotheses bound `on` to those literals
    /// alone, so the case cannot happen: for each literal `k` in turn,
    /// from the smallest, `on <= k` is split on; where it holds, `on` is
    /// `k` by linear arithmetic over what is in scope, which the case
    /// states it is not, and where it does not, the next literal is
    /// taken; past the last one the bounds contradict. `None`, with the
    /// hypotheses as they were, when one step does not close.
    pub(crate) fn covered_by_literals(
        &mut self,
        on: &Term,
        lits: &[Term],
        lhs: &Term,
        rhs: &Term,
    ) -> Option<Proof> {
        if !matches!(on.ty(), Some(Type::Int)) {
            return None;
        }
        let mut ks: Vec<num_bigint::BigInt> = lits.iter().filter_map(term::int_value).collect();
        if ks.is_empty() || ks.len() != lits.len() {
            return None;
        }
        ks.sort();
        let named = self.next_hyp_count();
        // The lines of each conjunction stated true that read `on`, each a
        // hypothesis of its own, so the linear steps see the bounds.
        let mut reads = Vec::new();
        term::free_vars(on, &mut reads);
        let mut lines = Vec::new();
        for (name, e) in self.hyps.clone() {
            if term::bool_value(&e.rhs) == Some(true)
                && matches!(&e.lhs.node, ResolvedExpr::Call(ResolvedCallee::Builtin(b), _) if b == "Bool.and")
            {
                let mut found = Vec::new();
                super::split_and(&e.lhs, Proof::Hyp(name), &mut found);
                lines.extend(
                    found
                        .into_iter()
                        .filter(|(line, _)| mentions_any(line, &reads)),
                );
            }
        }
        let mut seen = Vec::new();
        lines.retain(|(line, _)| {
            let new = self.hyp_for(line).is_none() && !seen.contains(line);
            seen.push(line.clone());
            new
        });
        let level = self.hyps.len();
        let names: Vec<String> = lines.iter().map(|_| self.fresh_hyp()).collect();
        for (name, (line, _)) in names.iter().zip(&lines) {
            self.hyps
                .push((name.clone(), Eqn::new(line.clone(), term::boolean(true))));
        }
        let out = self.cover_from(on, &ks, lhs, rhs);
        self.hyps.truncate(level);
        let out = out.map(|body| {
            names
                .into_iter()
                .zip(lines)
                .rev()
                .fold(body, |body, (name, (fact, proof))| Proof::Have {
                    name,
                    fact,
                    proof: Box::new(proof),
                    body: Box::new(body),
                })
        });
        if out.is_none() {
            self.rewind_hyp_count(named);
        }
        out
    }

    fn cover_from(
        &mut self,
        on: &Term,
        ks: &[num_bigint::BigInt],
        lhs: &Term,
        rhs: &Term,
    ) -> Option<Proof> {
        let absurd = |contradiction: Proof| Proof::Absurd {
            contradiction: Box::new(contradiction),
            lhs: canon(lhs),
            rhs: canon(rhs),
        };
        let Some((k, rest)) = ks.split_first() else {
            return self.refute_linearly().map(absurd);
        };
        let g = canon(&term::binop(
            crate::ast::BinOp::Lte,
            on.clone(),
            term::int(k),
        ));
        let hyp = self.fresh_hyp();
        self.hyps
            .push((hyp.clone(), Eqn::new(g.clone(), term::boolean(true))));
        let at_most = self.refute_linearly();
        self.hyps.pop();
        let at_most = at_most?;
        self.hyps
            .push((hyp.clone(), Eqn::new(g.clone(), term::boolean(false))));
        let above = self.cover_from(on, rest, lhs, rhs);
        self.hyps.pop();
        Some(Proof::Cases {
            on: g,
            hyp,
            if_true: Box::new(absurd(at_most)),
            if_false: Box::new(above?),
        })
    }

    /// Each hypothesis with a Bool value whose left side holds `on`, with
    /// `on` read as `value` throughout: a fresh name, the restated fact, the
    /// value, the proof that the old left side equals the fact (one
    /// congruence step from `split : on = value` per place `on` stands),
    /// and the old left side with the hypothesis's name. A true one is cut
    /// in; a false one by a split on the fact, whose true case contradicts
    /// it.
    #[allow(clippy::type_complexity)]
    fn restated(
        &mut self,
        on: &Term,
        split: &str,
        value: &Term,
    ) -> Vec<(String, Term, bool, Proof, (Term, String))> {
        fn places(t: &Term, part: &Term, path: &mut Vec<usize>, out: &mut Vec<Vec<usize>>) {
            if *term::canon_ref(t) == *part {
                out.push(path.clone());
                return;
            }
            if matches!(t.node, ResolvedExpr::Match { .. }) {
                return;
            }
            for (i, c) in term::children(t).into_iter().enumerate() {
                path.push(i);
                places(c, part, path, out);
                path.pop();
            }
        }
        let mut out = Vec::new();
        for (name, e) in self.hyps.clone() {
            let Some(said) = term::bool_value(&e.rhs) else {
                continue;
            };
            if name == split {
                continue;
            }
            let mut at = Vec::new();
            places(&e.lhs, on, &mut Vec::new(), &mut at);
            if at.is_empty() {
                continue;
            }
            let mut terms = vec![canon(&e.lhs)];
            let mut steps = Vec::new();
            let mut cur = canon(&e.lhs);
            for path in &at {
                let ctx = term::context_at(&cur, path);
                cur = canon(&term::plug(&ctx, value));
                steps.push(Proof::Congr {
                    ctx,
                    inner: Box::new(Proof::Hyp(split.to_string())),
                });
                terms.push(cur.clone());
            }
            let mut to_fact = match steps.len() {
                1 => steps.pop().expect("one step"),
                _ => Proof::Trans { terms, steps },
            };
            // A comparison is evaluated as well, so linear arithmetic reads
            // its parts as the case has them.
            if matches!(e.lhs.node, ResolvedExpr::BinOp(..))
                && let Ok(ev) = self.whnf(&cur)
                && !ev.chain.is_empty()
                && term::bool_value(ev.chain.cur()).is_none()
            {
                let (to, chain) = ev.chain.finish();
                to_fact = Proof::Trans {
                    terms: vec![canon(&e.lhs), cur.clone(), canon(&to)],
                    steps: vec![to_fact, chain],
                };
                cur = canon(&to);
            }
            out.push((self.fresh_hyp(), cur, said, to_fact, (canon(&e.lhs), name)));
        }
        out
    }
}

/// The list variable a `match` in `t` stops at through a list builtin
/// that reads it from its front: the subject `List.concat(v, [x])` or
/// `List.reverse(v)` waits for `v` to be `[]` or a cell. Only a variable
/// of list type outside `taken`, and only where the arms read a list.
fn list_var_under_match(t: &Term, taken: &[String], bare: &[String]) -> Option<Term> {
    fn blocked_on(s: &Term) -> Option<&Term> {
        match &s.node {
            ResolvedExpr::Call(ResolvedCallee::Builtin(b), args)
                if matches!(
                    b.as_str(),
                    "List.concat" | "List.reverse" | "List.take" | "List.drop"
                ) && !args.is_empty() =>
            {
                let first = &args[0];
                if matches!(first.node, ResolvedExpr::Ident(_)) {
                    Some(first)
                } else {
                    blocked_on(first)
                }
            }
            _ => None,
        }
    }
    if let ResolvedExpr::Match { subject, arms } = &t.node {
        let reads_list = arms.iter().any(|a| {
            matches!(
                a.pattern,
                ResolvedPattern::EmptyList | ResolvedPattern::Cons(..)
            )
        });
        let subject = canon(subject);
        // The variable itself only where an induction in progress varies
        // it along another ([`Env::varied_lists`]): its recursion reads both
        // lists, and the claim holds at every value of this one.
        let on = match &subject.node {
            ResolvedExpr::Ident(n) if bare.contains(n) => Some(&subject),
            _ => blocked_on(&subject),
        };
        if reads_list
            && let Some(v) = on
            && let ResolvedExpr::Ident(n) = &v.node
            && matches!(v.ty(), Some(Type::List(_)))
            && !taken.contains(n)
        {
            return Some(v.clone());
        }
    }
    term::children(t)
        .into_iter()
        .find_map(|c| list_var_under_match(c, taken, bare))
}

impl Env<'_> {
    /// Where evaluation stops at a `match` whose subject a list builtin
    /// reads from a list variable `v` (see [`list_var_under_match`]), that
    /// variable in each of the two cases a list is, `[]` and a cell of
    /// fresh names, in the claim and in the hypotheses: the builtin then
    /// steps, and the `match` picks its arm. Nothing is guessed: the two
    /// cases are every list. A cell's names are not split again.
    pub(crate) fn split_list_var_under_match(
        &mut self,
        stopped: &[&Term],
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Proof> {
        let v = stopped
            .iter()
            .find_map(|t| list_var_under_match(t, &self.split_binders, &self.varied_lists))
            .or_else(|| stopped.iter().find_map(|t| self.varied_list_under_call(t)))?;
        self.split_list_var(&v, lhs, rhs, depth, true)
    }

    /// A call of a definition whose `match` reads, at the call's arguments,
    /// a list variable an induction in progress varies
    /// ([`Env::varied_lists`]): the call opens once that variable is `[]`
    /// or a cell, which a recursive definition does not do at a variable.
    fn varied_list_under_call(&mut self, t: &Term) -> Option<Term> {
        if let ResolvedExpr::Call(ResolvedCallee::Fn(id), args) = &t.node
            && let Some(def) = self.def(*id)
            && let ResolvedExpr::Match { subject, arms } = &def.body.node
            && arms.iter().any(|a| {
                matches!(
                    a.pattern,
                    ResolvedPattern::EmptyList | ResolvedPattern::Cons(..)
                )
            })
            && let Ok(outer) = def.outer(args)
            && let Ok(on) = term::subst(subject, &outer)
            && let ResolvedExpr::Ident(n) = &canon(&on).node
            && self.varied_lists.contains(n)
            && !self.split_binders.contains(n)
        {
            let v = term::var(n);
            v.set_ty(subject.ty()?.clone());
            return Some(v);
        }
        for c in term::children(t) {
            if let Some(v) = self.varied_list_under_call(c) {
                return Some(v);
            }
        }
        None
    }

    /// Where a hypothesis states whether a list variable `v` is empty
    /// (`(v == []) = false`, `(v != []) = true`, `(List.len(v) == 0) =
    /// true`, from a `when` or a case),
    /// that variable in each of the two cases a list is, as
    /// [`Self::split_list_var_under_match`] splits it: in one case the
    /// hypothesis evaluates to the other Bool, in the other the lengths and
    /// the evaluation read the cell. A cell's names are not split again.
    pub(crate) fn split_list_var_stated_empty(
        &mut self,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
    ) -> Option<Proof> {
        let nil_side = |t: &Term| matches!(&t.node, ResolvedExpr::List(xs) if xs.is_empty());
        // `List.len(v)` against zero, written `0` or `List.len([])` (what
        // a `when` about two lists of one length becomes where the other
        // is empty), says the same of `v`.
        let zero_side = |t: &Term| {
            term::int_value(t) == Some(0.into())
                || matches!(&t.node,
                    ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
                        if b == "List.len" && xs.len() == 1 && nil_side(&xs[0]))
        };
        let len_of = |t: &Term| match &t.node {
            ResolvedExpr::Call(ResolvedCallee::Builtin(b), xs)
                if b == "List.len" && xs.len() == 1 =>
            {
                Some(xs[0].clone())
            }
            _ => None,
        };
        let v = self.hyps.iter().rev().find_map(|(_, e)| {
            term::bool_value(&e.rhs)?;
            let ResolvedExpr::BinOp(crate::ast::BinOp::Eq | crate::ast::BinOp::Neq, a, b) =
                &e.lhs.node
            else {
                return None;
            };
            let measured = match (zero_side(a), zero_side(b)) {
                (false, true) => len_of(a),
                (true, false) => len_of(b),
                _ => None,
            };
            let v = match (&measured, nil_side(a), nil_side(b)) {
                (Some(l), _, _) => l,
                (_, false, true) => &**a,
                (_, true, false) => &**b,
                _ => return None,
            };
            match &v.node {
                ResolvedExpr::Ident(n)
                    if matches!(v.ty(), Some(Type::List(_))) && !self.split_binders.contains(n) =>
                {
                    Some(v.clone())
                }
                _ => None,
            }
        })?;
        self.split_list_var(&v, lhs, rhs, depth, true)
    }

    /// `lhs = rhs` with the list variable `v` as `[]` and as a cell of
    /// fresh names, in the claim and in the hypotheses. The cell's tail is
    /// not split again, nor its head with `head_too`.
    pub(crate) fn split_list_var(
        &mut self,
        v: &Term,
        lhs: &Term,
        rhs: &Term,
        depth: usize,
        head_too: bool,
    ) -> Option<Proof> {
        let ResolvedExpr::Ident(var) = &v.node else {
            return None;
        };
        let Some(Type::List(elem)) = v.ty().cloned() else {
            return None;
        };
        let mut taken = self.givens.clone();
        for t in [lhs, rhs] {
            term::free_vars(t, &mut taken);
        }
        for (n, e) in &self.hyps {
            taken.push(n.clone());
            term::free_vars(&e.lhs, &mut taken);
            term::free_vars(&e.rhs, &mut taken);
        }
        taken.extend(self.split_binders.iter().cloned());
        let fresh = |base: &str, taken: &[String]| {
            (0..)
                .map(|k| format!("{base}_l{k}"))
                .find(|c| !taken.contains(c))
                .expect("an unused name")
        };
        let head = fresh(&format!("{var}Head"), &taken);
        taken.push(head.clone());
        let tail = fresh(&format!("{var}Tail"), &taken);
        let (h, t) = (term::var(&head), term::var(&tail));
        h.set_ty((*elem).clone());
        t.set_ty(Type::List(elem.clone()));
        let nil = canon(&term::nil());
        nil.set_ty(Type::List(elem.clone()));
        let cell = term::builtin("List.prepend", vec![h, t], Some(Type::List(elem.clone())));
        let case = |env: &mut Self, value: &Term| -> Result<Proof, String> {
            let at = [(var.clone(), value.clone())];
            let saved = env.hyps.clone();
            let scoped: Result<Vec<(String, Eqn)>, String> = saved
                .iter()
                .map(|(n, e)| {
                    Ok((
                        n.clone(),
                        Eqn::new(term::subst(&e.lhs, &at)?, term::subst(&e.rhs, &at)?),
                    ))
                })
                .collect();
            env.hyps = scoped?;
            let condition = env.measure_at(&at)?;
            let marks = env.split_binders.len();
            if head_too {
                env.split_binders.push(head.clone());
            }
            env.split_binders.push(tail.clone());
            let out = (|| {
                let l = term::subst(lhs, &at)?;
                let r = term::subst(rhs, &at)?;
                env.prove_by_evaluation(&l, &r, depth - 1)
            })();
            env.split_binders.truncate(marks);
            env.hyps = saved;
            if let Some(ih) = env.measure_ih.as_mut() {
                ih.ends = condition;
            }
            out
        };
        // A case that does not close leaves the script as it was, for what
        // the caller tries next.
        let marks = (self.laws.len(), self.used.len(), self.used_consts.len());
        let proofs = case(self, &nil).and_then(|nil| Ok((nil, case(self, &cell)?)));
        let Ok((nil_proof, cons_proof)) = proofs else {
            self.laws.truncate(marks.0);
            self.used.truncate(marks.1);
            self.used_consts.truncate(marks.2);
            return None;
        };
        Some(Proof::ListCases {
            var: var.clone(),
            lhs: canon(lhs),
            rhs: canon(rhs),
            nil: Box::new(nil_proof),
            head,
            tail,
            cons: Box::new(cons_proof),
        })
    }
}
