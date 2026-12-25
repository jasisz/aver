/// Aver expressions → Lean 4 expression strings.
use super::builtins;
use super::pattern::emit_pattern;
use super::syntax::operand;
pub(crate) use super::syntax::{aver_name_to_lean, lean_name_to_aver};
use crate::ast::{BinOp, Literal, Spanned};
use crate::codegen::CodegenContext;
use crate::codegen::common::{is_user_type, resolve_module_call};
use crate::ir::hir::{
    BuiltinCtor, ResolvedCallee, ResolvedCtor, ResolvedExpr, ResolvedMatchArm, ResolvedPattern,
    ResolvedStrPart,
};

/// Put a map literal's entries into the order the map model iterates, or
/// report that it cannot be done positionally.
///
/// The model's canonical form is sorted by key with no duplicates, so a
/// literal has to be reordered before it is emitted as a plain list. This
/// mirrors `AverKeyOrder` in the Lean prelude, which in turn mirrors the
/// runtime's `compare_scalar_keys`: integers numerically, strings by
/// codepoint (Rust's `str` ordering is UTF-8 byte order, which is the same
/// ordering), `false` before `true`. A later entry wins over an earlier one
/// with the same key, matching the runtime's insert-into-a-`HashMap` fold.
///
/// Returns `None` when at least one key is not a scalar literal — a computed
/// key cannot be ordered at emit time, and a `Float` key cannot be ordered
/// faithfully at all (the runtime falls back to NaN bit patterns). Those go
/// through `AverMap.fromList` instead, which canonicalises inside the model.
#[allow(clippy::type_complexity)]
fn canonical_literal_key_order(
    entries: &[(Spanned<ResolvedExpr>, Spanned<ResolvedExpr>)],
) -> Option<Vec<&(Spanned<ResolvedExpr>, Spanned<ResolvedExpr>)>> {
    #[derive(PartialEq, Eq, PartialOrd, Ord)]
    enum LiteralKey<'a> {
        Bool(bool),
        Int(i64),
        Str(&'a str),
    }
    fn key_of(expr: &ResolvedExpr) -> Option<LiteralKey<'_>> {
        match expr {
            ResolvedExpr::Literal(Literal::Int(i)) => Some(LiteralKey::Int(*i)),
            ResolvedExpr::Literal(Literal::Str(s)) => Some(LiteralKey::Str(s.as_str())),
            ResolvedExpr::Literal(Literal::Bool(b)) => Some(LiteralKey::Bool(*b)),
            _ => None,
        }
    }
    let mut keyed: Vec<(LiteralKey, &(Spanned<ResolvedExpr>, Spanned<ResolvedExpr>))> =
        Vec::with_capacity(entries.len());
    for entry in entries {
        let key = key_of(&entry.0.node)?;
        // Ordering across two different literal kinds would be an ordering
        // between two different key types, which the runtime resolves by
        // printed form — not reproducible here, so decline.
        if let Some((first, _)) = keyed.first()
            && std::mem::discriminant(first) != std::mem::discriminant(&key)
        {
            return None;
        }
        // Last write wins, exactly as the runtime fold does.
        match keyed.iter().position(|(seen, _)| *seen == key) {
            Some(idx) => keyed[idx] = (key, entry),
            None => keyed.push((key, entry)),
        }
    }
    keyed.sort_by(|(a, _), (b, _)| a.cmp(b));
    Some(keyed.into_iter().map(|(_, entry)| entry).collect())
}

/// Empty list literals, including nested empty lists, carry no element-type
/// witness in Lean. Preserve the checked Aver type on comparisons where
/// neither operand can supply that witness (notably substituted law samples).
pub(super) fn typed_comparison_operands(
    op: &BinOp,
    left: &Spanned<ResolvedExpr>,
    right: &Spanned<ResolvedExpr>,
    mut l: String,
    r: String,
) -> (String, String) {
    fn only_empty_lists(expr: &Spanned<ResolvedExpr>) -> bool {
        matches!(&expr.node, ResolvedExpr::List(items) if items.iter().all(only_empty_lists))
    }
    if matches!(op, BinOp::Eq | BinOp::Neq)
        && only_empty_lists(left)
        && only_empty_lists(right)
        && let Some(ty @ crate::types::Type::List(_)) = left.ty().or_else(|| right.ty())
    {
        l = format!("({l} : {})", super::types::type_to_lean(ty));
    }
    (operand(&l), r)
}

/// Emit a Lean 4 expression from an Aver Expr.
pub fn emit_expr(expr: &Spanned<ResolvedExpr>, ctx: &CodegenContext) -> String {
    match &expr.node {
        ResolvedExpr::Literal(lit) => emit_literal(lit),
        // Synthetic ident injected by the proof-mode recursion lowerer
        // (`recursion::rewrite_native_guarded_calls`) to mark a position
        // where Lean needs an `(by omega)` proof obligation for the
        // recursive-call precondition. Stays a plain Aver `ResolvedExpr::Ident`
        // through the AST so the type checker (already done before codegen)
        // never sees it.
        ResolvedExpr::Ident(name) | ResolvedExpr::Resolved { name, .. }
            if name == crate::codegen::recursion::OMEGA_PROOF_SENTINEL =>
        {
            "(by omega)".to_string()
        }
        ResolvedExpr::Ident(name) | ResolvedExpr::Resolved { name, .. } => aver_name_to_lean(name),
        ResolvedExpr::Attr(obj, field) => {
            // Refinement-via-opaque records emit as Lean `Subtype`,
            // so the carrier field projects through `.val` instead
            // of the source-named `.carrier_field`. Detect by the
            // typechecker stamp on the host expression, then look
            // up the lifted-type decision the lowerer already made
            // in `ctx.proof_ir.refined_types`.
            if let Some(ty) = obj.ty()
                && let Some(decl) = crate::codegen::common::find_refined_type_for_named(ctx, ty)
                && field == &decl.carrier_field
            {
                let obj_str = emit_expr(obj, ctx);
                let needs_parens = !matches!(
                    &obj.node,
                    ResolvedExpr::Ident(_) | ResolvedExpr::Resolved { .. }
                );
                return if needs_parens {
                    format!("({obj_str}).val")
                } else {
                    format!("{obj_str}.val")
                };
            }
            if let ResolvedExpr::Ident(type_name) = &obj.node {
                // Option.None → Option.none. Spelled in full so a user
                // function named `none` in an opened module never makes the
                // bare alias ambiguous (patterns use the leading-dot form).
                if type_name == "Option" && field == "None" {
                    return "Option.none".to_string();
                }
                // Oracle v1: `BranchPath.Root` is a nullary value
                // constructor defined in the Lean prelude — emit
                // verbatim so the reference resolves to the prelude
                // definition.
                if type_name == "BranchPath" && field == "Root" {
                    return "BranchPath.Root".to_string();
                }
                // User-defined type variant access: Shape.Point
                if is_user_type(type_name, ctx) {
                    return format!(
                        "{}.{}",
                        aver_name_to_lean(type_name),
                        super::syntax::lean_ctor_name(field)
                    );
                }
            }
            // Check module-qualified reference
            if let Some(full_dotted) = crate::ir::hir::resolved_to_dotted(&expr.node)
                && let Some((prefix, bare)) = resolve_module_call(&full_dotted, ctx)
            {
                if let Some(dot_pos) = bare.find('.') {
                    let type_name = &bare[..dot_pos];
                    let variant = &bare[dot_pos + 1..];
                    if is_user_type(type_name, ctx) {
                        return format!(
                            "{}.{}",
                            aver_name_to_lean(type_name),
                            super::syntax::lean_ctor_name(variant)
                        );
                    }
                }
                let bare_lean = aver_name_to_lean(bare);
                if !ctx.modules.is_empty() {
                    return format!("{}.{}", super::syntax::aver_path_to_lean(prefix), bare_lean);
                }
                return bare_lean;
            }
            let obj_str = emit_expr(obj, ctx);
            let needs_parens =
                !matches!(&obj.node, ResolvedExpr::Ident(_) | ResolvedExpr::Attr(_, _));
            if needs_parens {
                format!("({}).{}", obj_str, aver_name_to_lean(field))
            } else {
                format!("{}.{}", obj_str, aver_name_to_lean(field))
            }
        }
        ResolvedExpr::Call(callee, args) => emit_fn_call(callee, args, ctx),
        ResolvedExpr::Neg(inner) => match bare_int_literal(inner) {
            // `-2` parses as a negation of `2`: one ascription covers both.
            Some(digits) => format!("(-{digits} : Int)"),
            None => format!("(-{})", emit_expr(inner, ctx)),
        },
        ResolvedExpr::BinOp(op, left, right) => {
            let (l, r) = if is_int_operand(left) || is_int_operand(right) {
                int_binop_operands(left, right, ctx)
            } else {
                typed_comparison_operands(
                    op,
                    left,
                    right,
                    emit_expr(left, ctx),
                    emit_expr(right, ctx),
                )
            };
            let op_str = match op {
                BinOp::Add => "+",
                BinOp::Sub => "-",
                BinOp::Mul => "*",
                BinOp::Div => "/",
                BinOp::Eq => "==",
                BinOp::Neq => "!=",
                BinOp::Lt => "<",
                BinOp::Gt => ">",
                BinOp::Lte => "<=",
                BinOp::Gte => ">=",
            };
            format!("({} {} {})", l, op_str, r)
        }
        ResolvedExpr::Match { subject, arms } => emit_match(subject, arms, expr.line, ctx),
        ResolvedExpr::Ctor(ctor, args) => emit_constructor(ctor, args, ctx),
        ResolvedExpr::ErrorProp(inner) => {
            let inner_str = emit_expr(inner, ctx);
            if ctx.lean_do_block.get() {
                format!("(<- {})", inner_str)
            } else {
                // Reached only where the emitted position is not an action a
                // bind could lift into — a `when` premise, a trace projection,
                // an auto-proof strategy re-emitting a subterm. Fn bodies,
                // verify cases and law statements all supply a `do` context.
                format!("(({}).withDefault default)", inner_str)
            }
        }
        ResolvedExpr::InterpolatedStr(parts) => emit_interpolated_str(parts, ctx),
        ResolvedExpr::List(elements) => {
            if elements.is_empty() {
                // A sampled empty given carries its checked element type even
                // when an enclosing polymorphic operation has no type stamp;
                // a user type in it is spelled by its owner, as a step term
                // of another module may carry it.
                match expr
                    .ty()
                    .filter(|ty| crate::types::checker::type_is_fully_concrete(ty))
                {
                    Some(ty) => format!("([] : {})", super::types::term_type_to_lean(ty)),
                    None => "[]".to_string(),
                }
            } else {
                // Lean gives every element the type of the first one it can
                // fix, so one `Int` term makes the other literals `Int` too.
                let mut pinned = elements.iter().any(anchors_int);
                let parts: Vec<String> = elements
                    .iter()
                    .map(|e| {
                        let text = if pinned {
                            emit_int_anchored(e, ctx)
                        } else {
                            emit_expr(e, ctx)
                        };
                        pinned |= pins_int(e);
                        // An order comparison is a Prop in Lean; an element
                        // is a value, so it is decided here. A long literal
                        // does not pass the element type down to coerce it.
                        if matches!(
                            &e.node,
                            ResolvedExpr::BinOp(
                                crate::ast::BinOp::Lt
                                    | crate::ast::BinOp::Lte
                                    | crate::ast::BinOp::Gt
                                    | crate::ast::BinOp::Gte,
                                _,
                                _
                            )
                        ) {
                            format!("(decide {text})")
                        } else {
                            text
                        }
                    })
                    .collect();
                format!("[{}]", parts.join(", "))
            }
        }
        ResolvedExpr::Tuple(items) | ResolvedExpr::IndependentProduct(items, _) => {
            // Oracle v1: passed through as a tuple; `?!` semantic fold
            // is deferred (coordinates with the outer `Result.Ok(...)`
            // wrapper the typechecker forces).
            let parts: Vec<String> = items.iter().map(|e| emit_expr(e, ctx)).collect();
            format!("({})", parts.join(", "))
        }
        ResolvedExpr::MapLiteral(entries) => {
            // A set-shaped map (`Map<T, Unit>`) used to branch off here into
            // `AverSet.ofList [...]`, which nothing defines — and it branched
            // off BEFORE the key ordering below, so even a defined `AverSet`
            // would have emitted a set literal in written order rather than
            // key order. Both go away by letting it fall through.
            if entries.is_empty() {
                // `{}` carries its checked key and value types, so a read of
                // it on its own (`Map.has({}, "a")`) still has a type in Lean.
                match expr
                    .ty()
                    .filter(|ty| crate::types::checker::type_is_fully_concrete(ty))
                {
                    Some(ty) => format!("([] : {})", super::types::type_to_lean(ty)),
                    None => "[]".to_string(),
                }
            } else {
                // The map model is a key-sorted association list, so a
                // literal written out of order (`{"z" => 1, "a" => 2}`)
                // cannot be emitted positionally — it would be a
                // non-canonical value that iterates differently from the
                // runtime and compares unequal to the same map built by
                // `Map.set`. Literal keys are ordered here so the emitted
                // Lean stays a plain list; anything else (a computed key)
                // goes through `AverMap.fromList`, which canonicalises
                // inside the model.
                let ordered = canonical_literal_key_order(entries);
                let pairs: Vec<&(Spanned<ResolvedExpr>, Spanned<ResolvedExpr>)> = match &ordered {
                    Some(ordered) => ordered.clone(),
                    None => entries.iter().collect(),
                };
                let parts: Vec<String> = pairs
                    .iter()
                    .map(|(k, v)| format!("({}, {})", emit_expr(k, ctx), emit_expr(v, ctx)))
                    .collect();
                match ordered {
                    Some(_) => format!("[{}]", parts.join(", ")),
                    None => format!("AverMap.fromList [{}]", parts.join(", ")),
                }
            }
        }
        ResolvedExpr::RecordCreate {
            type_id,
            type_name,
            fields,
        } => {
            // Refinement-via-opaque types emit as Lean `Subtype`,
            // so construction is `⟨value, proof⟩`. The proof
            // obligation is whatever predicate the smart
            // constructor branches on; we emit `by omega` because:
            //   * for `if h : pred then ⟨v, _⟩ else …` shapes the
            //     dependent-if binding `h` is in scope and omega
            //     picks it up automatically.
            //   * for literal sample positions (`⟨7, _⟩` in a
            //     theorem about `7 ≥ 0`) omega closes by constant
            //     evaluation.
            //   * a law that writes the record from a given of the
            //     carrier type (`given a: Int`, `Natural(value = a)`)
            //     gets the same ladder with nothing to read: the
            //     law's `when` is a premise of the statement, not a
            //     hypothesis in scope where the record is written,
            //     so the proof is not found and Lean refuses the
            //     statement. A law about values of the refined type
            //     says `given a: Natural` and writes no record.
            // Refinement records emit as Subtype only when the
            // carrier is `Int` (see emit_product_type for the
            // matching guard). Float-carrier records keep the
            // structure shape and a plain `{ value := … }` record
            // literal, so this fast-path is gated on the carrier
            // matching.
            //   * for a structural carrier the predicate is a
            //     recursive helper compiled by well-founded
            //     recursion, which `decide` cannot evaluate through
            //     the elaborator (see `crypto_model.lean`). Those
            //     goals need the helper's equation lemmas, so a
            //     final `simp [<predicate>]` rung is appended when
            //     the invariant's head is a nameable function — the
            //     name is read off the refinement's own invariant,
            //     never hardcoded. This is the rung that closes the
            //     literal smart-constructor discharge
            //     (`Bytes.fromList([0, 10, 255])` → `⟨[0, 10, 255],
            //     by … simp [Bytes.allInRange]⟩`): the emitted proof
            //     re-establishes, in Lean, exactly the fact the
            //     discharge gate claimed.
            // The anonymous constructor carries its type as an
            // ascription: a sample substituted into a law's `when`
            // (`(⟨0, …⟩ : Natural).val`) has no expected type to
            // elaborate against otherwise.
            if let Some(decl) = crate::codegen::common::find_refined_type(ctx, type_name)
                && fields.len() == 1
            {
                let lean_type_name = match type_id {
                    Some(type_id) => user_type_path(*type_id, ctx),
                    None => super::types::lean_named_type_name(type_name),
                };
                let (_, value_expr) = &fields[0];
                if let Some((value, evidence)) = packed_refinement_evidence(value_expr, decl, ctx) {
                    return format!("(⟨{value}, by exact {evidence}⟩ : {lean_type_name})");
                }
                let value_str = emit_expr(value_expr, ctx);
                // A literal value is checked by `decide` first. `omega` and
                // `simp_all` read every hypothesis in scope, so inside a law
                // statement their proof mentions the quantified variables, and
                // a sample `d = ⟨0, proof(d)⟩` can then never be substituted.
                let mut ladder = if matches!(value_expr.node, ResolvedExpr::Literal(_)) {
                    "first | decide | omega | (simp_all; omega) | assumption".to_string()
                } else {
                    "first | omega | decide | (simp_all; omega) | assumption".to_string()
                };
                let disjuncts = invariant_disjuncts(&decl.invariant.expr);
                if let [only] = disjuncts.as_slice() {
                    if let Some(predicate) = invariant_head_name(only, ctx) {
                        ladder.push_str(&format!(" | simp [{predicate}]"));
                    }
                } else {
                    // A type with several smart constructors: the invariant
                    // is the disjunction of their checks. Inside one of them
                    // the check it branched on is a hypothesis that rewrites
                    // its disjunct to `true`, which `simp_all` alone finishes
                    // (`simp_all; omega` then fails on no goals); a literal
                    // needs the predicates' equation lemmas, as above.
                    ladder.push_str(" | simp_all");
                    let heads: Vec<String> = disjuncts
                        .iter()
                        .filter_map(|disjunct| invariant_head_name(disjunct, ctx))
                        .collect();
                    if !heads.is_empty() {
                        ladder.push_str(&format!(" | simp [{}]", heads.join(", ")));
                    }
                }
                return format!("(⟨{value_str}, by {ladder}⟩ : {lean_type_name})");
            }
            let parts: Vec<String> = fields
                .iter()
                .map(|(name, expr)| {
                    format!(
                        "{} := {}",
                        aver_name_to_lean(name),
                        emit_int_anchored(expr, ctx)
                    )
                })
                .collect();
            // Builtin HOST carrier records (`Terminal.Size`,
            // `Tcp.Connection`, …) map to underscored Lean structure
            // names; a USER record is spelled by its owner module, bare
            // inside that module and path-qualified anywhere else.
            let lean_type_name = match type_id {
                Some(type_id) => user_type_path(*type_id, ctx),
                None => super::types::lean_named_type_name(type_name),
            };
            format!("{{ {} : {} }}", parts.join(", "), lean_type_name)
        }
        ResolvedExpr::RecordUpdate {
            type_name: _,
            base,
            updates,
            ..
        } => {
            let base_str = operand(&emit_expr(base, ctx));
            let parts: Vec<String> = updates
                .iter()
                .map(|(name, expr)| {
                    format!(
                        "{} := {}",
                        aver_name_to_lean(name),
                        emit_int_anchored(expr, ctx)
                    )
                })
                .collect();
            format!("{{ {} with {} }}", base_str, parts.join(", "))
        }
        ResolvedExpr::TailCall { target, args } => {
            // TailCall is an internal optimization — emit as regular call.
            // Resolve FnId → canonical name via the symbol table, then
            // strip the module prefix because Lean's emit doesn't
            // qualify intra-module recursive calls.
            let target_name = ctx.symbol_table.fn_entry(*target).key.name.clone();
            let parts: Vec<String> = args.iter().map(|a| emit_expr_atom(a, ctx)).collect();
            if parts.is_empty() {
                aver_name_to_lean(&target_name)
            } else {
                format!("{} {}", aver_name_to_lean(&target_name), parts.join(" "))
            }
        }
    }
}

/// Emit an expression wrapped in parens if it's a compound expression.
/// Whether `s` is a single bracketed group, and so already atomic where an
/// argument is expected.
///
/// Beginning with a bracket is not enough, which is what this used to test.
/// `List.take` emits `{receiver}.take (Int.toNat n)` and its receiver arrives
/// parenthesised, so the whole application began with `(` and was passed
/// through unwrapped — and `Except.ok (xs).take (Int.toNat 4)` is read by Lean
/// as `Except.ok` applied to two arguments, the first a partially applied
/// `List.take`. Every `receiver.method arg` builtin had the same hazard.
///
/// Deliberately conservative: anything this cannot see through — a bracket
/// inside a string literal, say — comes back `false` and gets wrapped, and a
/// redundant pair of parentheses costs nothing.
fn is_one_group(s: &str) -> bool {
    let Some(open) = s.chars().next() else {
        return false;
    };
    if open == '"' {
        return s.len() > 1 && s.ends_with('"');
    }
    let close = match open {
        '(' => ')',
        '[' => ']',
        '{' => '}',
        _ => return false,
    };
    let mut depth = 0usize;
    for (i, c) in s.char_indices() {
        if c == open {
            depth += 1;
        } else if c == close {
            depth -= 1;
            if depth == 0 {
                return i + c.len_utf8() == s.len();
            }
        }
    }
    false
}

fn emit_expr_atom(expr: &Spanned<ResolvedExpr>, ctx: &CodegenContext) -> String {
    let s = emit_expr(expr, ctx);
    match &expr.node {
        ResolvedExpr::Literal(Literal::Float(f)) if *f < 0.0 => format!("({})", s),
        ResolvedExpr::Literal(_)
        | ResolvedExpr::Ident(_)
        | ResolvedExpr::List(_)
        | ResolvedExpr::Tuple(_)
        | ResolvedExpr::IndependentProduct(_, _) => s,
        _ => {
            if is_one_group(&s) || !s.contains(' ') {
                s
            } else {
                format!("({})", s)
            }
        }
    }
}

/// Where Lean already elaborates an argument at `Int`, an `Int` literal is
/// emitted bare; anything else goes through [`emit_expr_atom`].
///
/// Only positions whose expected type Lean takes from a declaration are
/// anchored: the parameters of a user function or function value, the fields
/// of a user record or constructor, and an operand whose sibling is a
/// variable, field or call of type `Int` (Lean's `binop%` then lifts every
/// numeral of the tree to `Int`). Every other `Int` literal carries its
/// ascription, see [`emit_literal`].
fn emit_int_anchored_atom(expr: &Spanned<ResolvedExpr>, ctx: &CodegenContext) -> String {
    bare_int_literal(expr).unwrap_or_else(|| emit_expr_atom(expr, ctx))
}

/// The same as [`emit_int_anchored_atom`] for a position that needs no
/// parentheses, such as a record field after `:=` or the right side of
/// `x = …` where `x` is a typed binder.
pub(super) fn emit_int_anchored(expr: &Spanned<ResolvedExpr>, ctx: &CodegenContext) -> String {
    bare_int_literal(expr).unwrap_or_else(|| emit_expr(expr, ctx))
}

fn bare_int_literal(expr: &Spanned<ResolvedExpr>) -> Option<String> {
    match &expr.node {
        ResolvedExpr::Literal(Literal::Int(i)) if *i < 0 => Some(format!("({i})")),
        ResolvedExpr::Literal(Literal::Int(i)) => Some(i.to_string()),
        ResolvedExpr::Literal(Literal::BigInt(s)) => Some(s.clone()),
        ResolvedExpr::Neg(inner) => bare_int_literal(inner).map(|digits| format!("(-{digits})")),
        _ => None,
    }
}

/// Whether `expr` is emitted as a Lean term whose type Lean knows on its
/// own: a variable, a field, or a call of a user function or a function
/// value. Their types come from declarations, so next to an `Int` literal
/// (which Aver only allows next to another `Int`) they pin the tree to `Int`.
///
/// A missing type stamp does not disqualify: the proof-mode rewrites build
/// such idents without one, and the sibling literal already fixes the Aver
/// type. A stamp that says anything other than `Int` does.
fn anchors_int(expr: &Spanned<ResolvedExpr>) -> bool {
    matches!(expr.ty(), None | Some(crate::types::Type::Int))
        && match &expr.node {
            ResolvedExpr::Ident(name) | ResolvedExpr::Resolved { name, .. } => {
                name != crate::codegen::recursion::OMEGA_PROOF_SENTINEL
            }
            ResolvedExpr::Attr(..) => true,
            ResolvedExpr::Call(ResolvedCallee::Fn(_) | ResolvedCallee::LocalSlot { .. }, _) => true,
            _ => false,
        }
}

/// Whether the emitted `expr` is already an `Int` term in Lean, so an
/// arithmetic or comparison tree containing it elaborates at `Int`.
fn pins_int(expr: &Spanned<ResolvedExpr>) -> bool {
    match &expr.node {
        // `emit_literal` ascribes it.
        ResolvedExpr::Literal(Literal::Int(_) | Literal::BigInt(_)) => true,
        ResolvedExpr::Neg(inner) => pins_int(inner),
        ResolvedExpr::BinOp(op, l, r) if is_int_tree_op(op) => pins_int(l) || pins_int(r),
        _ => anchors_int(expr),
    }
}

fn is_int_tree_op(op: &BinOp) -> bool {
    !matches!(op, BinOp::Eq | BinOp::Neq)
}

fn is_int_operand(expr: &Spanned<ResolvedExpr>) -> bool {
    matches!(
        &expr.node,
        ResolvedExpr::Literal(Literal::Int(_) | Literal::BigInt(_))
    ) || matches!(expr.ty(), Some(crate::types::Type::Int))
}

/// Operands of an arithmetic or comparison node, typed so that Lean reads
/// the node at `Int`.
///
/// A literal next to an anchoring sibling, or right of a pinned left operand,
/// stays bare. When neither side can fix the type in Lean (two `match`
/// expressions with literal arms, say), the left operand is ascribed, because
/// Lean would otherwise default the whole tree to `Nat`, where `0 - 1 = 0`.
fn int_binop_operands(
    left: &Spanned<ResolvedExpr>,
    right: &Spanned<ResolvedExpr>,
    ctx: &CodegenContext,
) -> (String, String) {
    let mut l = if anchors_int(right) {
        emit_int_anchored(left, ctx)
    } else {
        emit_expr(left, ctx)
    };
    // The left operand is emitted first, so an ascribed left literal is
    // enough for the right one: `(0 : Int) - 1`.
    let r = if pins_int(left) {
        emit_int_anchored(right, ctx)
    } else {
        emit_expr(right, ctx)
    };
    if (is_int_operand(left) || is_int_operand(right)) && !pins_int(left) && !pins_int(right) {
        l = format!("({l} : Int)");
    }
    (operand(&l), r)
}

/// Lean text of a literal.
///
/// An Aver `Int` is ℤ. A bare Lean numeral with no expected type defaults to
/// `Nat`, where `0 - 1 = 0`, so a claim such as `(0 - 1) >= 0` in a sampled
/// law would state a different, true proposition. Every `Int` literal is
/// therefore ascribed; the positions where Lean already expects an `Int` emit
/// it bare through [`emit_int_anchored_atom`].
fn emit_literal(lit: &Literal) -> String {
    match lit {
        Literal::Int(i) => format!("({i} : Int)"),
        // Lean numerals are arbitrary-precision; the digits are the unsigned
        // magnitude (the sign is a separate `Neg`).
        Literal::BigInt(s) => format!("({s} : Int)"),
        Literal::Float(f) => {
            let s = f.to_string();
            if s.contains('.') {
                s
            } else {
                format!("{}.0", s)
            }
        }
        Literal::Str(s) => format!("\"{}\"", escape_lean_string(s)),
        Literal::Bool(b) => if *b { "true" } else { "false" }.to_string(),
        Literal::Unit => "()".to_string(),
    }
}

fn escape_lean_string(s: &str) -> String {
    crate::codegen::common::escape_string_literal(s)
}

/// Lean name of the function a refinement's invariant applies, when the
/// invariant is a single call (`allInRange xs`). Used to give the
/// Subtype-construction tactic ladder an unfolding rung for predicates
/// the elaborator cannot evaluate — structural helpers compiled by
/// well-founded recursion. A non-call invariant (a bare comparison such
/// as `n >= 0`) has no name to unfold and returns `None`; those goals
/// are already closed by `omega` / `decide`.
/// The checks a refinement's invariant is the disjunction of: one per
/// smart constructor (`common::RefinementInfo::invariant`), so a single
/// check is itself.
fn invariant_disjuncts(invariant: &Spanned<ResolvedExpr>) -> Vec<&Spanned<ResolvedExpr>> {
    match &invariant.node {
        ResolvedExpr::Call(ResolvedCallee::Builtin(name), args)
            if name == "Bool.or" && args.len() == 2 =>
        {
            let mut out = invariant_disjuncts(&args[0]);
            out.extend(invariant_disjuncts(&args[1]));
            out
        }
        _ => vec![invariant],
    }
}

pub(super) fn invariant_head_name(
    invariant: &Spanned<ResolvedExpr>,
    ctx: &CodegenContext,
) -> Option<String> {
    // Only a USER function has equation lemmas worth unfolding; a builtin
    // head (`Bool.and`, a comparison) is already in `simp`'s reach and
    // rendering one here would need its arguments anyway.
    let ResolvedExpr::Call(ResolvedCallee::Fn(fn_id), _) = &invariant.node else {
        return None;
    };
    let entry = ctx.symbol_table.fn_entry(*fn_id);
    let bare = aver_name_to_lean(entry.key.name.as_str());
    Some(match entry.key.scope_str() {
        Some(prefix) if !ctx.modules.is_empty() => {
            format!("{}.{}", super::syntax::aver_path_to_lean(prefix), bare)
        }
        _ => bare,
    })
}

pub(super) fn packed_refinement_lemma_stem(type_name: &str) -> String {
    format!("__averPacked{}", aver_name_to_lean(type_name))
}

/// Return the emitted carrier and a proof that it still satisfies the
/// structural refinement. This is deliberately the same narrow grammar as
/// the fail-closed layout scan: same-nominal carrier projections composed by
/// `List.concat`, `List.take`, and `List.drop`. No element-producing operation
/// can enter this path.
fn packed_refinement_evidence(
    expr: &Spanned<ResolvedExpr>,
    decl: &crate::ir::RefinedTypeDecl,
    ctx: &CodegenContext,
) -> Option<(String, String)> {
    if !ctx.packed_sequence_layouts.contains_key(&decl.name) {
        return None;
    }
    if let ResolvedExpr::Attr(base, field) = &expr.node
        && field == &decl.carrier_field
        && base
            .ty()
            .and_then(|ty| crate::codegen::common::find_refined_type_for_named(ctx, ty))
            .is_some_and(|base_decl| std::ptr::eq(base_decl, decl))
    {
        let base = emit_expr(base, ctx);
        return Some((emit_expr(expr, ctx), format!("({base}).property")));
    }
    let ResolvedExpr::Call(ResolvedCallee::Builtin(name), args) = &expr.node else {
        return None;
    };
    let stem = packed_refinement_lemma_stem(&decl.name);
    match (name.as_str(), args.as_slice()) {
        ("List.concat", [left, right]) => {
            let (left_value, left_evidence) = packed_refinement_evidence(left, decl, ctx)?;
            let (right_value, right_evidence) = packed_refinement_evidence(right, decl, ctx)?;
            Some((
                emit_expr(expr, ctx),
                format!(
                    "{stem}Append ({left_value}) ({right_value}) ({left_evidence}) ({right_evidence})"
                ),
            ))
        }
        ("List.take", [source, count]) => {
            let (source_value, source_evidence) = packed_refinement_evidence(source, decl, ctx)?;
            let count = emit_expr(count, ctx);
            Some((
                emit_expr(expr, ctx),
                format!("{stem}Take ({source_value}) (Int.toNat ({count})) ({source_evidence})"),
            ))
        }
        ("List.drop", [source, count]) => {
            let (source_value, source_evidence) = packed_refinement_evidence(source, decl, ctx)?;
            let count = emit_expr(count, ctx);
            Some((
                emit_expr(expr, ctx),
                format!("{stem}Drop ({source_value}) (Int.toNat ({count})) ({source_evidence})"),
            ))
        }
        _ => None,
    }
}

fn emit_fn_call(
    callee: &ResolvedCallee,
    args: &[Spanned<ResolvedExpr>],
    ctx: &CodegenContext,
) -> String {
    // Resolved-form classification — preserves the pre-Phase-E
    // dispatch order: builtin special-cases, Oracle BranchPath
    // hand-shapes, module-qualified, then plain ident.
    match callee {
        ResolvedCallee::Builtin(name) => {
            if name == "__proof_size" && args.len() == 1 {
                return format!(
                    "(Int.ofNat (_root_.SizeOf.sizeOf {}))",
                    emit_expr_atom(&args[0], ctx)
                );
            }
            if name == crate::ir::proof_steps::term::HAS_RUN && args.len() == 2 {
                return format!(
                    "(AverSteps.hasRun {} {})",
                    emit_expr_atom(&args[0], ctx),
                    emit_expr_atom(&args[1], ctx)
                );
            }
            if let Some(lean_code) = builtins::emit_builtin_call(name, args, ctx) {
                return lean_code;
            }
            // Oracle v1: BranchPath ctors render through structure
            // definitions in LEAN_PRELUDE_BRANCH_PATH.
            let arg_strs_owned: Vec<String> = args.iter().map(|a| emit_expr_atom(a, ctx)).collect();
            match name.as_str() {
                "BranchPath.child" if arg_strs_owned.len() == 2 => {
                    return format!(
                        "BranchPath.childResult {} {}",
                        arg_strs_owned[0], arg_strs_owned[1]
                    );
                }
                "BranchPath.parse" if arg_strs_owned.len() == 1 => {
                    return format!("BranchPath.parseResult {}", arg_strs_owned[0]);
                }
                _ => {}
            }
            // Generic builtin fallback: render dotted with each arg
            // as a Lean atom.
            if arg_strs_owned.is_empty() {
                aver_name_to_lean(name)
            } else {
                format!("{} {}", aver_name_to_lean(name), arg_strs_owned.join(" "))
            }
        }
        ResolvedCallee::Intrinsic(intr) => {
            use crate::ir::hir::BuiltinIntrinsic;
            let arg_strs: Vec<String> = args.iter().map(|a| emit_expr_atom(a, ctx)).collect();
            // Literal-divisor discharge: for a nonzero literal divisor
            // `Int.div` / `Int.mod` are total, and Lean's `/` / `%` are
            // Euclidean on `Int` (`Int.ediv` / `Int.emod` — matching the
            // runtime for every sign combination), so render the bare op.
            // The HIR resolver produces these intrinsics for every
            // discharged source call.
            match intr {
                BuiltinIntrinsic::IntDivEuclid if args.len() == 2 => {
                    let (l, r) = int_binop_operands(&args[0], &args[1], ctx);
                    format!("({l} / {r})")
                }
                BuiltinIntrinsic::IntModEuclid if args.len() == 2 => {
                    let (l, r) = int_binop_operands(&args[0], &args[1], ctx);
                    format!("({l} % {r})")
                }
                // Literal-count discharge: shift-left and low use a bounded
                // non-negative literal; shift-right accepts every
                // non-negative literal because it never grows the value.
                // Render the bare prelude definition with no `Except` wrap.
                // The HIR resolver produces these intrinsics for every
                // discharged source call.
                BuiltinIntrinsic::BitsShiftLeft if arg_strs.len() == 2 => {
                    format!("(AverBits.shiftLeft {} {})", arg_strs[0], arg_strs[1])
                }
                BuiltinIntrinsic::BitsShiftRight if arg_strs.len() == 2 => {
                    format!("(AverBits.shiftRight {} {})", arg_strs[0], arg_strs[1])
                }
                BuiltinIntrinsic::BitsLow if arg_strs.len() == 2 => {
                    format!("(AverBits.low {} {})", arg_strs[0], arg_strs[1])
                }
                BuiltinIntrinsic::BitsPopCount if arg_strs.len() == 2 => {
                    format!("(AverBitCount.popCount {} {})", arg_strs[0], arg_strs[1])
                }
                BuiltinIntrinsic::VectorNew if arg_strs.len() == 2 => format!(
                    "(Array.replicate (Int.toNat {}) {})",
                    arg_strs[0], arg_strs[1]
                ),
                BuiltinIntrinsic::BranchPathChild if arg_strs.len() == 2 => format!(
                    "(BranchPath.child {} {})",
                    arg_strs[0],
                    emit_int_anchored_atom(&args[1], ctx)
                ),
                BuiltinIntrinsic::BranchPathParse if arg_strs.len() == 1 => {
                    format!("(BranchPath.parse {})", arg_strs[0])
                }
                BuiltinIntrinsic::ResultProven if arg_strs.len() == 1 => {
                    format!("(Except.proven {})", arg_strs[0])
                }
                // Compiler-synthesised `__buf_*` / `__to_str` intrinsics
                // don't reach the Lean backend in practice (Lean emit
                // doesn't see post-interp-lower buffer shapes), but the
                // resolver carries them through; render as bare-name
                // call so the diagnostic stays traceable.
                _ if arg_strs.is_empty() => intr.name().to_string(),
                _ => format!("{} {}", intr.name(), arg_strs.join(" ")),
            }
        }
        ResolvedCallee::Fn(fn_id) => {
            let arg_strs: Vec<String> = args
                .iter()
                .map(|a| emit_int_anchored_atom(a, ctx))
                .collect();
            let func = user_fn_path(*fn_id, ctx);
            if arg_strs.is_empty() {
                func
            } else {
                format!("{} {}", func, arg_strs.join(" "))
            }
        }
        ResolvedCallee::LocalSlot { name, .. } => {
            // First-class fn value bound to a local — curry application.
            let arg_strs: Vec<String> = args
                .iter()
                .map(|a| emit_int_anchored_atom(a, ctx))
                .collect();
            let func = aver_name_to_lean(name);
            if arg_strs.is_empty() {
                func
            } else {
                format!("{} {}", func, arg_strs.join(" "))
            }
        }
        ResolvedCallee::Unresolved { callee: inner } => {
            // Typecheck-rejected callee — render the source-faithful
            // expression as a curry'd call so the surrounding Lean
            // proof still typechecks (verify driver surfaces the
            // missing target separately).
            //
            // The effect lifter's oracle calls (`rnd_Random_int path 0 1 6`)
            // arrive here too: a bare name bound as a parameter whose Lean
            // type spells every argument, so their literals stay bare.
            let func = emit_expr(inner, ctx);
            let bare_name = matches!(
                &inner.node,
                ResolvedExpr::Ident(_) | ResolvedExpr::Resolved { .. }
            );
            let arg_strs: Vec<String> = args
                .iter()
                .map(|a| {
                    if bare_name {
                        emit_int_anchored_atom(a, ctx)
                    } else {
                        emit_expr_atom(a, ctx)
                    }
                })
                .collect();
            if arg_strs.is_empty() {
                func
            } else {
                format!("{} {}", operand(&func), arg_strs.join(" "))
            }
        }
    }
}

/// Canonical Lean spelling for a resolved user function. Every renderer with
/// an `FnId` (ordinary expressions and ProofIR support declarations alike)
/// uses this path instead of reconstructing module qualification locally.
pub(crate) fn user_fn_path(fn_id: crate::ir::FnId, ctx: &CodegenContext) -> String {
    let entry = ctx.symbol_table.fn_entry(fn_id);
    let bare = aver_name_to_lean(&entry.key.name);
    match entry.key.scope_str() {
        Some(prefix) if !ctx.modules.is_empty() => {
            format!("{}.{}", super::syntax::aver_path_to_lean(prefix), bare)
        }
        _ => bare,
    }
}

/// Lean path of a user type at the emit site: the bare name inside the
/// module that declares it, the owner-qualified path (`A.Shape`) anywhere
/// else. Same rule as `types::type_to_lean` applies to type annotations.
fn user_type_path(type_id: crate::ir::TypeId, ctx: &CodegenContext) -> String {
    let key = &ctx.symbol_table.type_entry(type_id).key;
    if key.scope_str() == ctx.active_module_scope().as_deref() {
        super::syntax::aver_path_to_lean(&key.name)
    } else {
        super::syntax::aver_path_to_lean(&key.canonical())
    }
}

fn emit_constructor(
    ctor: &ResolvedCtor,
    args: &[Spanned<ResolvedExpr>],
    ctx: &CodegenContext,
) -> String {
    let inner_str = || -> String {
        args.first()
            .map(|a| emit_expr_atom(a, ctx))
            .unwrap_or_else(|| "()".to_string())
    };
    match ctor {
        ResolvedCtor::Builtin(BuiltinCtor::ResultOk) => format!("Except.ok {}", inner_str()),
        ResolvedCtor::Builtin(BuiltinCtor::ResultErr) => {
            format!("Except.error {}", inner_str())
        }
        // Option constructors are spelled in full: `some` / `none` are
        // root aliases, and an opened user module that declares a function
        // of either name turns the bare alias into an ambiguous term.
        ResolvedCtor::Builtin(BuiltinCtor::OptionSome) => {
            format!("Option.some {}", inner_str())
        }
        ResolvedCtor::Builtin(BuiltinCtor::OptionNone) => "Option.none".to_string(),
        ResolvedCtor::User { type_id, name, .. } => {
            let type_name = ctx.symbol_table.type_entry(*type_id).key.name.clone();
            // Canonical Peano type lifted to builtin `Nat`: `Z` → `0`, `S(e)` → `(e + 1)`.
            if let Some(role) =
                crate::codegen::proof_recognize::peano_ctor_role(ctx, &type_name, name)
            {
                return match role {
                    crate::codegen::proof_recognize::PeanoCtor::Zero => "0".to_string(),
                    crate::codegen::proof_recognize::PeanoCtor::Succ => {
                        format!("({} + 1)", inner_str())
                    }
                };
            }
            // User ctor: `Type.variant` in Lean, the type spelled by its
            // owner module so the constructor resolves without an `open`
            // and never to a same-named type of another module. Lean
            // convention is lowercase variant names; every segment passes
            // through the reserved-token guard (`Type` / `Match` are legal
            // Aver names).
            let type_name = user_type_path(*type_id, ctx);
            let variant = super::syntax::lean_ctor_name(name);
            let arg_strs: Vec<String> = args
                .iter()
                .map(|a| emit_int_anchored_atom(a, ctx))
                .collect();
            if arg_strs.is_empty() {
                format!("{}.{}", type_name, variant)
            } else {
                format!("{}.{} {}", type_name, variant, arg_strs.join(" "))
            }
        }
        ResolvedCtor::Unresolved { name } => {
            // Typecheck-rejected ctor — surface the source name as a
            // call expression so the surrounding emit still produces
            // a parseable Lean term.
            format!("{} {}", name, inner_str())
        }
    }
}

fn emit_interpolated_str(parts: &[ResolvedStrPart], ctx: &CodegenContext) -> String {
    if parts.is_empty() {
        return "\"\"".to_string();
    }

    let mut result = String::new();
    result.push_str("s!\"");
    for part in parts {
        match part {
            ResolvedStrPart::Literal(s) => {
                result.push_str(&escape_lean_string(s));
            }
            ResolvedStrPart::Parsed(expr) => {
                result.push('{');
                result.push_str(&emit_expr(expr, ctx));
                result.push('}');
            }
        }
    }
    result.push('"');
    result
}

fn emit_match(
    subject: &Spanned<ResolvedExpr>,
    arms: &[ResolvedMatchArm],
    line: usize,
    ctx: &CodegenContext,
) -> String {
    // Bool match → if/then/else (avoids Lean dependent elimination issues)
    if let Some((true_body, false_body)) = extract_bool_arms(arms) {
        let monadify_arms = ctx.lean_do_block.get()
            && (resolved_expr_contains_error_prop(true_body)
                || resolved_expr_contains_error_prop(false_body));
        let cond = operand(&emit_expr(subject, ctx));
        let mut t = emit_expr(true_body, ctx);
        let mut f = emit_expr(false_body, ctx);
        if monadify_arms {
            t = format!("(do pure ({t}))");
            f = format!("(do pure ({f}))");
        }
        // Dependent `if h : cond then T else F` ONLY when the true
        // branch contains a refinement-Subtype constructor — those
        // need the predicate as a hypothesis in scope to discharge
        // their `by omega` proof obligation. Plain `if` everywhere
        // else keeps spec-equivalence and other auto-provers (which
        // pattern-match on the plain `if`-shape) working.
        // Parenthesize: an `if/then/else` is greedy, so an unwrapped
        // emission breaks in two places the Bool-match path actually
        // hits — a NESTED match (`if c1 then (if c2 …) else …`, where the
        // inner `else` would otherwise be swallowed) and an appended
        // operator (a `when` premise gets `= true` appended, and
        // `else f = true` would parse as `else (f = true)`). Wrapping is
        // transparent to Lean's elaborator and tactics (same `ite`).
        if true_body_uses_refinement_subtype(true_body, ctx) {
            let hyp = format!("h_{line}");
            if monadify_arms {
                // Lean's `do` notation is layout-sensitive: `if` and `else`
                // must align and remain strictly inside the nested action.
                return format!("(<- (do\n     if {hyp} : {cond} then {t}\n     else {f}))");
            }
            return format!("(if {hyp} : {cond} then {t}\n  else {f})");
        }
        if monadify_arms {
            return format!("(<- (do\n     if {cond} then {t}\n     else {f}))");
        }
        return format!("(if {cond} then {t}\n  else {f})");
    }
    let monadify_arms = ctx.lean_do_block.get()
        && arms
            .iter()
            .any(|arm| resolved_expr_contains_error_prop(&arm.body));
    let subj = operand(&emit_expr(subject, ctx));
    let mut arm_strs = Vec::new();
    for arm in arms {
        let pat = emit_pattern(&arm.pattern, ctx);
        let mut body = emit_expr(&arm.body, ctx);
        if monadify_arms {
            body = format!("(do pure ({body}))");
        }
        if body.contains('\n') {
            let body_lines: Vec<&str> = body.lines().collect();
            let mut rendered = vec![format!("  | {} => {}", pat, body_lines[0])];
            rendered.extend(
                body_lines
                    .iter()
                    .skip(1)
                    .map(|line| format!("    {}", line)),
            );
            arm_strs.push(rendered.join("\n"));
        } else {
            arm_strs.push(format!("  | {} => {}", pat, body));
        }
    }
    // Nonrecursive bodies never carry named equations: a dependent matcher
    // around a helper result can prevent simp from reducing its nested
    // observations, and a body must not change because a law was stated
    // about it (#1404) — only recursive bodies retain the equations their
    // termination proofs consume. A constructor-case proof that needs the
    // equation asks the tactic for it (`split` names one per branch).
    // Use `match h_NN : <ident> with …` (named form) only when the
    // subject is a local ident — that's where Lean's wf elaboration
    // needs the equation `h_NN : ident = pattern` to relate the
    // outer match's pattern-binder to the inner match's wildcard
    // binder during decreasing-tactic resolution. Concretely: a
    // `ListStructural` fn like `showListIntInner` with nested
    // `match xs / match tail` loses the `tail = x✝` equation under
    // plain `match`, and `decreasing_tactic` can't prove the rec-arg
    // measure decrease.
    //
    // Wrapper-return matches (e.g. `match foo() with | .ok x => ...
    // | .error e => ...`) keep the plain form — their subject is an
    // `Expr::FnCall` whose match equation is opaque to the
    // wf elaborator anyway, and `simp [foo]` still needs to reduce
    // `if`-inside-match cleanly in the auto-proof tactic chain.
    // Three fuel-helper emitters still call `strip_match_eq_binders`;
    // with this guard the strip only fires for the ident path,
    // preserving wrapper-return emit untouched.
    // A slice's constructor equation also relates a matched tail to the
    // original list. Retain it for the checked non-growing slice measure.
    let slice = matches!(&subject.node,
        ResolvedExpr::Call(ResolvedCallee::Builtin(name), _) if matches!(name.as_str(), "List.drop" | "List.take"));
    // A successful read's equation is the membership evidence for the
    // element's strict structural size bound in the recursive call.
    let indexed = matches!(&subject.node,
        ResolvedExpr::Call(ResolvedCallee::Builtin(name), _) if name == "Vector.get");
    // An irrefutable binding introduces no constructor information. Giving
    // every alias a named equation makes later matches depend on duplicate
    // equality proofs, inflating the recursive equation and its induction IH.
    let alias = matches!(arms, [arm] if matches!(arm.pattern, ResolvedPattern::Ident(_) | ResolvedPattern::Wildcard));
    let needs_eq_binder = ctx.lean_match_equations.get()
        && !alias
        && (slice
            || indexed
            || matches!(
                &subject.node,
                ResolvedExpr::Ident(_) | ResolvedExpr::Resolved { .. } | ResolvedExpr::Attr(_, _)
            ));
    let fixed = if ctx.lean_match_fixed.get() {
        "(generalizing := false) "
    } else {
        ""
    };
    let emitted_match = if needs_eq_binder {
        let eq_name = format!("h_{}", line);
        format!(
            "match {fixed}{} : {} with\n{}",
            eq_name,
            subj,
            arm_strs.join("\n")
        )
    } else {
        format!("match {fixed}{} with\n{}", subj, arm_strs.join("\n"))
    };
    if monadify_arms {
        let nested_match = emitted_match
            .lines()
            .map(|line| format!("     {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        format!("(<- (do\n{nested_match}))")
    } else {
        emitted_match
    }
}

pub(super) fn resolved_expr_contains_error_prop(expr: &Spanned<ResolvedExpr>) -> bool {
    match &expr.node {
        ResolvedExpr::ErrorProp(_) => true,
        ResolvedExpr::Attr(obj, _) => resolved_expr_contains_error_prop(obj),
        ResolvedExpr::Call(callee, args) => {
            let callee_contains = match callee {
                ResolvedCallee::Unresolved { callee } => resolved_expr_contains_error_prop(callee),
                _ => false,
            };
            callee_contains || args.iter().any(resolved_expr_contains_error_prop)
        }
        ResolvedExpr::BinOp(_, left, right) => {
            resolved_expr_contains_error_prop(left) || resolved_expr_contains_error_prop(right)
        }
        ResolvedExpr::Neg(inner) => resolved_expr_contains_error_prop(inner),
        ResolvedExpr::Match { subject, arms } => {
            resolved_expr_contains_error_prop(subject)
                || arms
                    .iter()
                    .any(|arm| resolved_expr_contains_error_prop(&arm.body))
        }
        ResolvedExpr::Ctor(_, args) => args.iter().any(resolved_expr_contains_error_prop),
        ResolvedExpr::InterpolatedStr(parts) => parts.iter().any(|part| match part {
            ResolvedStrPart::Parsed(expr) => resolved_expr_contains_error_prop(expr),
            ResolvedStrPart::Literal(_) => false,
        }),
        ResolvedExpr::List(items)
        | ResolvedExpr::Tuple(items)
        | ResolvedExpr::IndependentProduct(items, _) => {
            items.iter().any(resolved_expr_contains_error_prop)
        }
        ResolvedExpr::MapLiteral(entries) => entries.iter().any(|(key, value)| {
            resolved_expr_contains_error_prop(key) || resolved_expr_contains_error_prop(value)
        }),
        ResolvedExpr::RecordCreate { fields, .. } => fields
            .iter()
            .any(|(_, value)| resolved_expr_contains_error_prop(value)),
        ResolvedExpr::RecordUpdate { base, updates, .. } => {
            resolved_expr_contains_error_prop(base)
                || updates
                    .iter()
                    .any(|(_, value)| resolved_expr_contains_error_prop(value))
        }
        ResolvedExpr::TailCall { args, .. } => args.iter().any(resolved_expr_contains_error_prop),
        ResolvedExpr::Literal(_) | ResolvedExpr::Ident(_) | ResolvedExpr::Resolved { .. } => false,
    }
}

/// True iff `expr` (recursively) contains a `RecordCreate` whose
/// type is a refinement record — i.e. one we'll emit
/// as a Lean Subtype constructor `⟨val, by omega⟩` that needs the
/// surrounding `if`'s predicate as a hypothesis. Used to decide
/// when the enclosing Bool match should emit dependent-`if h :
/// cond then …`.
fn true_body_uses_refinement_subtype(expr: &Spanned<ResolvedExpr>, ctx: &CodegenContext) -> bool {
    match &expr.node {
        ResolvedExpr::RecordCreate { type_name, .. } => {
            crate::codegen::common::find_refined_type(ctx, type_name).is_some()
        }
        ResolvedExpr::Call(_, args) => args
            .iter()
            .any(|a| true_body_uses_refinement_subtype(a, ctx)),
        ResolvedExpr::Ctor(_, args) => args
            .iter()
            .any(|a| true_body_uses_refinement_subtype(a, ctx)),
        ResolvedExpr::Attr(o, _) => true_body_uses_refinement_subtype(o, ctx),
        ResolvedExpr::Match { arms, .. } => arms
            .iter()
            .any(|arm| true_body_uses_refinement_subtype(&arm.body, ctx)),
        _ => false,
    }
}

/// If all arms are `true -> expr` and `false -> expr`, return (true_body, false_body).
fn extract_bool_arms(
    arms: &[ResolvedMatchArm],
) -> Option<(&Spanned<ResolvedExpr>, &Spanned<ResolvedExpr>)> {
    if arms.len() != 2 {
        return None;
    }
    let mut true_body = None;
    let mut false_body = None;
    for arm in arms {
        match &arm.pattern {
            ResolvedPattern::Literal(Literal::Bool(true)) => true_body = Some(arm.body.as_ref()),
            ResolvedPattern::Literal(Literal::Bool(false)) => false_body = Some(arm.body.as_ref()),
            _ => return None,
        }
    }
    Some((true_body?, false_body?))
}

/// Resolve the completed output of a proof/source-shape rewrite before it
/// crosses into the Lean renderer. Syntax discovery may stay on AST, but the
/// renderer receives only the returned resolved HIR expression.
pub fn resolve_rewrite_output(
    expr: &crate::ast::Spanned<crate::ast::Expr>,
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> Spanned<ResolvedExpr> {
    let active = ctx.active_module_scope();
    let effective = scope.or(active.as_deref());
    ctx.resolve_expr(expr, effective)
}

#[cfg(test)]
mod tests {
    use super::escape_lean_string;

    #[test]
    fn escape_lean_string_escapes_control_chars() {
        assert_eq!(escape_lean_string("\u{0008}\u{000C}"), "\\x08\\x0c");
        assert_eq!(escape_lean_string("a\n\t\"\\z"), "a\\n\\t\\\"\\\\z");
        // Guillemets are emitted raw inside the string literal; the context-aware
        // certificate scanner treats them as inert string bytes, not as an
        // identifier delimiter, so no escaping is needed.
        assert_eq!(escape_lean_string("«ok»"), "«ok»");
    }
}
