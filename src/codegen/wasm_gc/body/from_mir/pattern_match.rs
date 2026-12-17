//! Pattern-match lowering: `MirExpr::Match` over primitive, carrier
//! (`Option`/`Result`/`List`), and user-variant subjects. Mirrors
//! `emit_match` and its per-shape helpers in `super::super::emit`.

use super::*;
use crate::codegen::wasm_gc::twins::TwinKind;
use crate::ir::mir::LocalId;

/// ETAP-2 SLICE 2b: the raw-result colour an arm body must carry, derived
/// from the match's already-computed `block_ty`. A bare-`i64` match (a
/// `bare_return` Int fn's tail, or a bare slot's `let` value) declares its
/// block result as `BlockType::Result(I64)` in `emit_mir_match` — this is
/// the SINGLE source of truth for "the arms produce a raw `i64`". The
/// carrier helpers (`Result` / `Option` / `List` / variant / tuple-ctor /
/// map-get-fused) emit their arm bodies AFTER the `emit_mir_match` entry
/// take-and-clear cleared the colour, so each arm-body emit must re-derive
/// and re-set it — exactly as the `Bool` / int-cascade paths thread their
/// `result_raw` bool. Reading it off `block_ty` avoids threading the bool
/// through every (recursive) cascade signature and CANNOT desync from the
/// declared block type: a boxed Int match declares `Result($AverInt ref)`
/// under bignum (never `I64`), so `I64` here is unambiguously the raw path.
/// (With bignum OFF an Int match also declares `I64`, but there the raw and
/// boxed Int emits are byte-identical `i64.const`, so setting it raw is a
/// harmless no-op.)
fn block_ty_is_raw_i64(block_ty: wasm_encoder::BlockType) -> bool {
    matches!(block_ty, wasm_encoder::BlockType::Result(ValType::I64))
}

/// Fabricating passes run after typecheck, so their new call nodes do not carry
/// a `Spanned::ty` stamp. Their intrinsic contract is nevertheless closed and
/// explicit; use it only at the match-dispatch seam that otherwise reads the
/// subject stamp. Ordinary source expressions remain fail-closed through
/// `aver_type_str_of`.
fn fabricated_subject_type(subject: &Spanned<MirExpr>) -> Option<&'static str> {
    use crate::ir::hir::BuiltinIntrinsic;
    let MirExpr::Call(call) = &subject.node else {
        return None;
    };
    let MirCallee::Intrinsic(intrinsic) = call.node.callee else {
        return None;
    };
    match intrinsic {
        BuiltinIntrinsic::StrCursorEnd => Some("Bool"),
        BuiltinIntrinsic::StrCursorHead => Some("String"),
        BuiltinIntrinsic::StrCursorNext
        | BuiltinIntrinsic::StrCode1
        | BuiltinIntrinsic::StrCode1Lower
        | BuiltinIntrinsic::StrCode1Upper
        | BuiltinIntrinsic::StrCursorCode
        | BuiltinIntrinsic::StrFoldLower
        | BuiltinIntrinsic::StrFoldUpper
        | BuiltinIntrinsic::StrIndexCodeAt
        | BuiltinIntrinsic::StrIndexLen
        | BuiltinIntrinsic::PackedByteAt => Some("Int"),
        _ => None,
    }
}

/// Mirror of `emit_match` (emit.rs) for the primitive-subject shapes:
/// `Bool` (a single `if`/`else`) and `Int` (an `i64.eq` cascade). An
/// arm carrying a constructor or list pattern is routed to the carrier
/// / list / variant paths below; a single-arm flat tuple destructure
/// goes to `emit_mir_tuple_match` and any other tuple shape falls back.
/// `String`-subject matches go to
/// `emit_mir_string_match` below (which uses the reserved subject
/// scratch + `__wasmgc_string_eq`); any other subject type falls back.
/// Shapes `emit_match` rejects
/// outright (a `Bool` match without exactly 2 true/false/wildcard arms,
/// an `Int` match without a wildcard, a bind pattern on a primitive
/// subject) return `Ok(None)` here — the `ResolvedExpr` emitter then
/// reproduces `emit_match`'s exact error, so behavior is unchanged.
pub(crate) fn emit_mir_match(
    func: &mut Function,
    m: &MirMatch,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<bool>, WasmGcError> {
    if m.arms.is_empty() {
        return Err(WasmGcError::Validation("match has no arms".into()));
    }
    // ETAP-2 SLICE 2b: read the raw-result colour the caller (`emit_mir_expr`)
    // cleared at entry — it is passed through this `EmitCtx` flag (the match
    // is reached from the `MirExpr::Match` arm, which re-set it for the match
    // tail). A raw result means the arm bodies produce an `i64`, so the block
    // type is `i64`, not `$AverInt`, and the arm bodies are emitted in raw
    // context. Take-and-clear here too so the subject (a value position)
    // stays boxed; each arm-body emit re-sets it below / in the cascade.
    let result_raw = ctx.int_result_raw.replace(false);
    // Result/block type — mirror of `emit_match`. The first arm's body
    // type is the match's type (typecheck proved all arms agree); a
    // `Unit` match lowers to `BlockType::Empty` and produces no value.
    let block_ty = if result_raw {
        wasm_encoder::BlockType::Result(ValType::I64)
    } else {
        let result_ty_str = aver_type_canonical(&m.arms[0].body, ctx.return_type, ctx.registry);
        match aver_to_wasm(&result_ty_str, Some(ctx.registry))? {
            Some(v) => wasm_encoder::BlockType::Result(v),
            None => wasm_encoder::BlockType::Empty,
        }
    };
    let produces = !matches!(block_ty, wasm_encoder::BlockType::Empty);
    let fabricated_type = fabricated_subject_type(&m.subject);
    let subject_type = fabricated_type
        .map(str::to_owned)
        .unwrap_or_else(|| aver_type_str_of(&m.subject));

    // Fusion passes express a compiler-local binding as an irrefutable
    // one-arm match because the expression AST has no `let`. Lower only that
    // fabricated shape as a store followed by the body, leaving source-level
    // matches on their byte-stable established path. Cursor peeling synthesises
    // both a String head binding and an Int next-offset binding. The latter
    // follows the MIR bare-i64 decision for its slot; every other representation
    // is emitted normally.
    if fabricated_type.is_some()
        && subject_type.trim() != "Unit"
        && m.arms.len() == 1
        && let MirPattern::Bind(slot, _) = &m.arms[0].pattern
    {
        let held = twin::held(slot.0).is_some();
        let emitted = if held {
            twin::bind(func, slot.0, &m.subject, slots, ctx)?
        } else if subject_type.trim() == "Int" && ctx.slot_is_bare(slot.0) {
            emit_mir_int_raw(func, &m.subject, slots, ctx)?
        } else {
            emit_mir_expr(func, &m.subject, slots, ctx)?
        };
        if emitted.is_none() {
            return Ok(None);
        }
        if slot.0 == u32::from(u16::MAX) {
            func.instruction(&Instruction::Drop);
        } else if !held {
            func.instruction(&Instruction::LocalSet(slot.0));
        }
        ctx.int_result_raw.set(result_raw);
        return emit_mir_expr(func, &m.arms[0].body, slots, ctx);
    }

    // An irrefutable first arm (`_ -> body` or `x -> body`) is the whole
    // match: every later arm is unreachable, so there is nothing to test.
    // The subject is evaluated for its effects, or into the binder's slot,
    // and the body is the match's value. `Int` keeps its own path below,
    // which knows the bare-`i64` slot colouring, and a `Unit` subject has
    // no wasm value to store.
    if !matches!(subject_type.trim(), "Int" | "Unit")
        && let Some(first) = m.arms.first()
        && matches!(first.pattern, MirPattern::Wildcard | MirPattern::Bind(..))
    {
        let bind_slot = match &first.pattern {
            MirPattern::Bind(slot, _) if slot.0 != u32::from(u16::MAX) => Some(slot.0),
            _ => None,
        };
        if bind_slot.is_some() || !is_pure_read(&m.subject.node) {
            ctx.int_result_raw.set(false);
            match emit_mir_expr(func, &m.subject, slots, ctx)? {
                None => return Ok(None),
                Some(true) => match bind_slot {
                    Some(slot) => func.instruction(&Instruction::LocalSet(slot)),
                    None => func.instruction(&Instruction::Drop),
                },
                Some(false) => func,
            };
        }
        ctx.int_result_raw.set(result_raw);
        return emit_mir_expr(func, &first.body, slots, ctx);
    }

    // Tuple arms. The single-arm flat destructure `(a, b, …) -> body`
    // (every component a `Bind` or `Wildcard`) goes to `emit_mir_tuple_match`
    // — mirror of `emit_match`'s `arms.len() == 1 && Tuple && items >= 2`
    // branch. A multi-arm tuple match whose elements test their field
    // (`(Result.Ok(a), Result.Err(e)) -> …`, `([], 0) -> …`,
    // `(Option.Some(v), true) -> …`) goes to
    // `emit_mir_tuple_constructor_match`, which falls back (`Ok(None)`)
    // for any element shape outside `tuple_element_admitted`'s set.
    if m.arms
        .iter()
        .any(|a| matches!(a.pattern, MirPattern::Tuple(_)))
    {
        if m.arms.len() == 1
            && let MirPattern::Tuple(items) = &m.arms[0].pattern
            && items.len() >= 2
            && items
                .iter()
                .all(|p| matches!(p, MirPattern::Bind(..) | MirPattern::Wildcard))
        {
            return emit_mir_tuple_match(func, &m.subject, &m.arms[0], result_raw, slots, ctx);
        }
        return Ok(
            emit_mir_tuple_constructor_match(func, m, block_ty, slots, ctx)?.map(|()| produces),
        );
    }

    // List match (`[] -> …; [head, ..tail] -> …`). `emit_match` checks
    // this before Result/Option, so mirror that order.
    if m.arms
        .iter()
        .any(|a| matches!(a.pattern, MirPattern::EmptyList | MirPattern::Cons { .. }))
    {
        return Ok(emit_mir_list_match(func, m, block_ty, slots, ctx)?.map(|()| produces));
    }

    // Built-in `Result<T,E>` / `Option<T>` matches — tag-based dispatch.
    // `emit_match` checks Result before Option; mirror that order. An
    // Option match whose subject is `Map.get(m, k)` takes `emit_match`'s
    // fused (no-Option-alloc) path — defer that optimization, fall back.
    if let Some((call, twin)) = super::twin::callee(&m.subject, ctx)
        && matches!(twin.kind, TwinKind::Fields { .. })
        && m.arms
            .iter()
            .any(|a| arm_is_mir_result_ctor(a) || arm_is_mir_option_ctor(a))
        && !m
            .arms
            .iter()
            .any(|a| matches!(a.pattern, MirPattern::Bind(..)))
    {
        return Ok(emit_twin_match(func, m, block_ty, call, &twin, slots, ctx)?.map(|()| produces));
    }
    if m.arms.iter().any(arm_is_mir_result_ctor) {
        return Ok(emit_mir_result_match(func, m, block_ty, slots, ctx)?.map(|()| produces));
    }
    if m.arms.iter().any(arm_is_mir_option_ctor) {
        if !ctx.registry.cert_sum_layout
            && subject_is_map_get(&m.subject, ctx)
            && !m
                .arms
                .iter()
                .any(|a| matches!(a.pattern, MirPattern::Bind(..)))
        {
            return Ok(
                emit_mir_map_get_match_fused(func, m, block_ty, slots, ctx)?.map(|()| produces)
            );
        }
        return Ok(emit_mir_option_match(func, m, block_ty, slots, ctx)?.map(|()| produces));
    }

    // User-variant (sum type) matches. `emit_match` routes a single
    // `Ctor` arm to `emit_single_variant_match` (direct cast, no test)
    // and a multi-arm match to `emit_variant_dispatch` (a `ref.test`
    // cascade) — mirror that split.
    if m.arms.iter().any(|a| {
        matches!(
            a.pattern,
            MirPattern::Ctor {
                ctor: MirCtor::User(_),
                ..
            }
        )
    }) {
        // The wall lowers every user sum through the same scratch-held
        // constructor dispatch, including an irrefutable final arm. Keep
        // that lowering in certified builds rather than the direct unwrap.
        if m.arms.len() == 1 && !ctx.registry.cert_sum_layout {
            return Ok(emit_mir_single_variant_match(
                func, &m.subject, &m.arms[0], result_raw, slots, ctx,
            )?
            .map(|()| produces));
        }
        return Ok(emit_mir_variant_dispatch(func, m, block_ty, slots, ctx)?.map(|()| produces));
    }

    match subject_type.trim() {
        "Bool" => {
            // Mirror of `emit_match`'s Bool special-case: a single
            // `if subject { true_body } else { false_body }`.
            if m.arms.len() != 2 {
                return unsupported(format!("a `Bool` match with {} arms", m.arms.len()));
            }
            let mut true_body: Option<&Spanned<MirExpr>> = None;
            let mut false_body: Option<&Spanned<MirExpr>> = None;
            for arm in &m.arms {
                match &arm.pattern {
                    MirPattern::Literal(Literal::Bool(true)) => true_body = Some(&arm.body),
                    MirPattern::Literal(Literal::Bool(false)) => false_body = Some(&arm.body),
                    MirPattern::Wildcard => {
                        if true_body.is_none() {
                            true_body = Some(&arm.body);
                        } else {
                            false_body = Some(&arm.body);
                        }
                    }
                    other => {
                        return unsupported(format!("a `{other:?}` arm in a `Bool` match"));
                    }
                }
            }
            let (Some(t), Some(f)) = (true_body, false_body) else {
                return unsupported("a `Bool` match without both `true` and `false`");
            };
            if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
                return Ok(None);
            }
            func.instruction(&Instruction::If(block_ty));
            // ETAP-2 SLICE 2b: the two bodies are result tails — colour them
            // raw when the match result is raw (block type is then `i64`).
            ctx.int_result_raw.set(result_raw);
            if emit_mir_expr(func, t, slots, ctx)?.is_none() {
                return Ok(None);
            }
            func.instruction(&Instruction::Else);
            ctx.int_result_raw.set(result_raw);
            if emit_mir_expr(func, f, slots, ctx)?.is_none() {
                return Ok(None);
            }
            func.instruction(&Instruction::End);
            Ok(Some(produces))
        }
        "Int" => {
            // Mirror of `emit_match`'s Int path + `emit_int_match_cascade`:
            // first-applicable wins, wildcard required.
            let mut fallback: Option<(&Spanned<MirExpr>, Option<LocalId>)> = None;
            let mut typed_arms: Vec<(i64, &Spanned<MirExpr>)> = Vec::new();
            for arm in &m.arms {
                match &arm.pattern {
                    MirPattern::Literal(Literal::Int(n)) if fallback.is_none() => {
                        typed_arms.push((*n, &arm.body));
                    }
                    MirPattern::Wildcard if fallback.is_none() => {
                        fallback = Some((&arm.body, None));
                    }
                    MirPattern::Bind(slot, _) if fallback.is_none() => {
                        fallback = Some((&arm.body, Some(*slot)));
                    }
                    // First catch-all wins; later arms are unreachable.
                    _ if fallback.is_some() => break,
                    other => {
                        return unsupported(format!("a `{other:?}` arm in an `Int` match"));
                    }
                }
            }
            let Some((fallback_body, fallback_slot)) = fallback else {
                return unsupported("an `Int` match without a catch-all arm");
            };
            // A wildcard alone binds nothing, but `match say(x) _ -> …` still
            // performs `say`: the cascade emits the subject only where a
            // literal compares against it or a binder captures it, so with
            // neither the subject is evaluated here and its value dropped,
            // as the VM and the Rust backend do. A pure read is skipped.
            if typed_arms.is_empty() && fallback_slot.is_none() && !is_pure_read(&m.subject.node) {
                ctx.int_result_raw.set(false);
                match emit_mir_expr(func, &m.subject, slots, ctx)? {
                    None => return Ok(None),
                    Some(true) => func.instruction(&Instruction::Drop),
                    Some(false) => func,
                };
            }
            // A computed subject tested against literals is evaluated once
            // into its own local, in the representation its tests read; a
            // slot read is simply read again per test.
            let stash = if !typed_arms.is_empty()
                && fallback_slot.is_none()
                && super::int_tree::allowed()
                && super::int_tree::makes_word(&m.subject)
            {
                // An `Int` tree tested against literals and bound by no arm:
                // held as its machine word, each literal an `i64` immediate.
                // A Big value equals no literal, so its word is a value no
                // arm tests.
                let Some(local) = stash_word(func, &m.subject, &typed_arms, slots, ctx)? else {
                    return Ok(None);
                };
                Some(IntSubjectStash { local, raw: true })
            } else if !typed_arms.is_empty() && !is_pure_read(&m.subject.node) {
                let raw = super::mir_renders_raw_i64(&m.subject.node, ctx);
                ctx.int_result_raw.set(false);
                if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
                    return Ok(None);
                }
                let ty = if raw {
                    ValType::I64
                } else {
                    aver_to_wasm("Int", Some(ctx.registry))?.unwrap_or(ValType::I64)
                };
                let local = slots.match_subject_local(ty);
                func.instruction(&Instruction::LocalSet(local));
                Some(IntSubjectStash { local, raw })
            } else {
                None
            };
            if emit_mir_int_cascade(
                func,
                &m.subject,
                stash,
                &typed_arms,
                fallback_body,
                fallback_slot,
                block_ty,
                result_raw,
                slots,
                ctx,
            )?
            .is_none()
            {
                return Ok(None);
            }
            Ok(Some(produces))
        }
        "Float" => {
            if emit_mir_float_match(func, m, block_ty, slots, ctx)?.is_none() {
                return Ok(None);
            }
            Ok(Some(produces))
        }
        "String" => {
            if emit_mir_string_match(func, m, block_ty, slots, ctx)?.is_none() {
                return Ok(None);
            }
            Ok(Some(produces))
        }
        "Unit" => {
            // A `Unit` subject (`match u { _ -> body }` / `match u { x -> body
            // }`) is irrefutable: `Unit` has a single inhabitant, so the first
            // arm always fires. There is no tag to test and no branch block,
            // and the subject carries no wasm value (`aver_to_wasm("Unit") ==
            // None`).
            //
            // Take the shortcut — emit ONLY the arm body — only for a PURE
            // subject (a slot read, field projection, or literal). Emitting
            // such a subject would `local.get` the i32 PLACEHOLDER slot the
            // `SlotTable` reserves for a `Unit` local and leave a stray value
            // on the stack; a pure read has no effects, so skipping it is both
            // required for validity and behaviour-preserving. An EFFECTFUL
            // `Unit` subject — a `Unit`-returning call used directly as the
            // subject, which is how a process performs something in place
            // before it goes on (`match say(x) _ -> …`) — is evaluated for
            // its effect, and whatever value it left is dropped; the arm
            // binds a `Unit` at most, whose slot is a placeholder nothing
            // reads. No branch block ⇒ the body inherits `result_raw`
            // directly, like `emit_mir_tuple_match`.
            if !is_pure_read(&m.subject.node) {
                ctx.int_result_raw.set(false);
                match emit_mir_expr(func, &m.subject, slots, ctx)? {
                    None => return Ok(None),
                    Some(true) => func.instruction(&Instruction::Drop),
                    Some(false) => func,
                };
            }
            ctx.int_result_raw.set(result_raw);
            if emit_mir_expr(func, &m.arms[0].body, slots, ctx)?.is_none() {
                return Ok(None);
            }
            Ok(Some(produces))
        }
        // Non-primitive subjects. The irrefutable single-arm binder
        // `match subj { v -> body }` is a rename: store the subject into
        // the binder's slot and emit the body — no tag to test, no branch
        // block, so the body inherits `result_raw` directly, like
        // `emit_mir_tuple_match`. This shape used to fall through to the
        // trap stub, which made a bare-ident binder over a `Vector` a
        // trapping program (#953 follow-up). Scoped to non-primitive
        // subjects: their locals are always refs, so the `LocalSet` type
        // matches; a primitive binder would have to reckon with per-slot
        // int unboxing and keeps its (loud) trap-stub fallback.
        _ => {
            if m.arms.len() == 1
                && let MirPattern::Bind(slot, _) = &m.arms[0].pattern
            {
                if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
                    return Ok(None);
                }
                if slot.0 == u32::from(u16::MAX) {
                    // A wildcard-position binder binds nothing; the
                    // subject was emitted for its effects only.
                    func.instruction(&Instruction::Drop);
                } else {
                    func.instruction(&Instruction::LocalSet(slot.0));
                }
                ctx.int_result_raw.set(result_raw);
                let Some(body_produces) = emit_mir_expr(func, &m.arms[0].body, slots, ctx)? else {
                    return Ok(None);
                };
                return Ok(Some(body_produces));
            }
            unsupported(format!(
                "a match on `{}` with these arms",
                subject_type.trim()
            ))
        }
    }
}

/// Mirror of `emit_tuple_match` (emit.rs): the single-arm flat tuple
/// destructure `match pair { (a, b, …) -> body }`. Stash the subject in
/// the reserved scratch, then for each `Bind` component `struct.get` the
/// field into its resolver-allocated slot (a `Wildcard` component binds
/// nothing, exactly as the oracle skips non-`Ident` items); finally emit
/// the arm body, whose value is the match's value. Variadic arity
/// (any N >= 2). Returns `None` (whole-fn fallback) if the subject type
/// has no registered `Tuple<…>` slot, the scratch is missing, or a
/// subtree is unsupported.
fn emit_mir_tuple_match(
    func: &mut Function,
    subject: &Spanned<MirExpr>,
    arm: &MirMatchArm,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<bool>, WasmGcError> {
    let MirPattern::Tuple(items) = &arm.pattern else {
        return Ok(None);
    };
    let subj_ty = aver_type_str_of(subject);
    let canonical: String = subj_ty.chars().filter(|c| !c.is_whitespace()).collect();
    let tuple_idx = ctx
        .registry
        .tuple_type_idx(&canonical)
        .ok_or(WasmGcError::Validation(format!(
            "Tuple match: subject type `{subj_ty}` is not a registered Tuple<A,B>"
        )))?;
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "Tuple match needs a subject scratch slot but none was reserved".into(),
    ))?;
    if emit_mir_expr(func, subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));
    // Each `Bind` field is extracted into its slot; the MIR `Bind`
    // slot is seeded from the resolver's `binding_slots`, so it matches
    // the oracle's `arm_slots` entry. An ignored binding (`u16::MAX`)
    // and a `Wildcard` component both extract nothing.
    for (field_idx, pat) in items.iter().enumerate() {
        if let MirPattern::Bind(slot, _) = pat
            && slot.0 != u32::from(u16::MAX)
        {
            func.instruction(&Instruction::LocalGet(scratch));
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(tuple_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: tuple_idx,
                field_index: field_idx as u32,
            });
            func.instruction(&Instruction::LocalSet(slot.0));
        }
    }
    // The arm body's value is the match's value, left on the stack — a
    // result tail, so colour it raw when the match result is raw (ETAP-2
    // SLICE 2b). There is no branch block here, so the body inherits the
    // colour the caller computed (`result_raw`) directly rather than via a
    // block type.
    ctx.int_result_raw.set(result_raw);
    let Some(produces) = emit_mir_expr(func, &arm.body, slots, ctx)? else {
        return Ok(None);
    };
    Ok(Some(produces))
}

/// Mirror of `emit_tuple_constructor_match` + `emit_tuple_constructor_arm_cascade`
/// (emit.rs): a multi-arm match on a tuple whose elements carry a test —
/// e.g. `match r { (Result.Ok(a), Result.Err(e)) -> …; _ -> … }` or
/// `match (tasks, running) { ([], 0) -> …; _ -> … }` — lowered to a
/// nested `if`/`else` cascade. Each arm AND's together one test per
/// element ([`tuple_element_admitted`] says which shapes it admits); on the
/// matching branch it writes each element's binds into their slots and
/// emits the body; the failure branch recurses into the remaining arms;
/// a trailing `Wildcard` / `Bind` arm closes the cascade. A pre-pass
/// rejects (returns `Ok(None)` → whole-fn trap stub) any shape the
/// cascade doesn't emit — an element shape outside the accepted set, an
/// element with no registered type slot, an arity mismatch, or a
/// non-tuple/bind/wildcard arm — so the emit pass can't half-write then
/// bail.
fn emit_mir_tuple_constructor_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let subject_ty = aver_type_str_of(&m.subject);
    let canonical: String = subject_ty.chars().filter(|c| !c.is_whitespace()).collect();
    let (Some(tuple_idx), Some(elems)) = (
        ctx.registry.tuple_type_idx(&canonical),
        TypeRegistry::tuple_elements(&canonical),
    ) else {
        return unsupported(format!(
            "a match on `{subject_ty}`, which has no tuple layout"
        ));
    };
    let elems: Vec<String> = elems
        .into_iter()
        .map(|s| s.chars().filter(|c| !c.is_whitespace()).collect())
        .collect();

    // Pre-pass: only emit when every arm is a shape the cascade fully
    // supports, so the emit pass can't half-write then bail. An arm with
    // no testing element is taken unconditionally, so a match whose arms
    // carry only binds and wildcards (`(a, b) -> …; _ -> …`) cascades too:
    // its first such arm is the one reached, as on the VM.
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::Wildcard | MirPattern::Bind(..) => {}
            MirPattern::Tuple(items) => {
                if items.len() != elems.len() {
                    return unsupported(format!(
                        "a {}-element pattern over `{subject_ty}`",
                        items.len()
                    ));
                }
                for (pat, elem) in items.iter().zip(&elems) {
                    if !tuple_element_admitted(pat, elem, ctx) {
                        return unsupported(format!(
                            "the element pattern `{pat:?}` over `{elem}` in a tuple match"
                        ));
                    }
                }
            }
            other => {
                return unsupported(format!("a `{other:?}` arm in a match on `{subject_ty}`"));
            }
        }
    }

    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "multi-arm tuple match needs a subject scratch slot but none was reserved".into(),
    ))?;
    if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));
    emit_mir_tuple_constructor_arm_cascade(
        func, scratch, tuple_idx, &elems, &m.arms, block_ty, slots, ctx,
    )
}

/// The pre-pass verdict for one element pattern of a tuple arm against
/// its element type `elem` (whitespace-free canonical): a bind or a
/// wildcard takes the field as it is, and a `Result` or `Option` tag, a
/// user variant, a list's emptiness, an `Int`, `Bool`, `String` or `Float`
/// literal, or a nested tuple of these tests it before the arm is taken.
/// `false` is an element whose type has no registered slot or a helper the
/// module did not register. Every registry lookup the emit pass makes
/// is made here first, so the cascade cannot fail half-way through.
fn tuple_element_admitted(pat: &MirPattern, elem: &str, ctx: &EmitCtx<'_>) -> bool {
    match pat {
        MirPattern::Bind(..) | MirPattern::Wildcard => true,
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(BuiltinCtor::ResultOk | BuiltinCtor::ResultErr),
            ..
        } => ctx.registry.result_type_idx(elem).is_some(),
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(BuiltinCtor::OptionSome | BuiltinCtor::OptionNone),
            ..
        } => ctx.registry.option_type_idx(elem).is_some(),
        MirPattern::EmptyList | MirPattern::Cons { .. } => {
            ctx.registry.list_type_idx(elem).is_some()
        }
        // A user variant tests its field with `ref.test` against the
        // variant's struct, as the plain variant cascade does. A newtype
        // variant is the whole type, so it tests nothing; a carrier newtype
        // lifts its native `i64` field into the binding's `$AverInt`, which
        // needs `__aint_from_i64` under bignum.
        MirPattern::Ctor {
            ctor: MirCtor::User(ctor_id),
            bindings,
            ..
        } => match mir_user_variant_info(*ctor_id, ctx) {
            Ok(info) => {
                !(ctx.registry.newtype_underlying(&info.parent).is_some()
                    && bindings.len() == 1
                    && ctx.registry.is_eligible_carrier(&info.parent)
                    && ctx.registry.bignum
                    && !ctx.fn_map.builtins.contains_key("__aint_from_i64"))
            }
            Err(_) => false,
        },
        MirPattern::Literal(Literal::Bool(_)) => elem == "Bool",
        MirPattern::Literal(Literal::Str(_)) => elem == "String" && tuple_string_eq(ctx).is_some(),
        MirPattern::Literal(Literal::Float(_)) => elem == "Float",
        MirPattern::Tuple(items) => nested_tuple_layout(elem, ctx).is_some_and(|(_, inner)| {
            items.len() == inner.len()
                && items
                    .iter()
                    .zip(&inner)
                    .all(|(sub, sub_elem)| tuple_element_admitted(sub, sub_elem, ctx))
        }),
        // A boxed `$AverInt` field compares through the two helpers the
        // Int-literal cascade uses; both must be registered.
        MirPattern::Literal(Literal::Int(_)) => {
            elem == "Int"
                && (!ctx.registry.bignum
                    || (ctx.fn_map.builtins.contains_key("__aint_from_i64")
                        && ctx.fn_map.builtins.contains_key("__aint_eq")))
        }
        _ => false,
    }
}

/// The `__wasmgc_string_eq` helper and the `String` array type a `String`
/// literal element compares with.
fn tuple_string_eq(ctx: &EmitCtx<'_>) -> Option<(u32, u32)> {
    let eq_idx = ctx.fn_map.builtins.get("__wasmgc_string_eq").copied()?;
    Some((eq_idx, ctx.registry.string_array_type_idx?))
}

/// `local.get scratch`, then `ref.cast $tuple; struct.get $tuple i` for
/// each `(tuple, i)` step of `path` — the element of the scratch-held
/// subject a (possibly nested) tuple pattern addresses, left on the stack.
fn emit_tuple_field(func: &mut Function, scratch: u32, path: &[(u32, u32)]) {
    func.instruction(&Instruction::LocalGet(scratch));
    for &(tuple_idx, field_index) in path {
        func.instruction(&Instruction::RefCastNonNull(
            wasm_encoder::HeapType::Concrete(tuple_idx),
        ));
        func.instruction(&Instruction::StructGet {
            struct_type_index: tuple_idx,
            field_index,
        });
    }
}

/// The element types of a nested tuple element `elem` and its registry
/// slot, whitespace-free like the outer tuple's.
fn nested_tuple_layout(elem: &str, ctx: &EmitCtx<'_>) -> Option<(u32, Vec<String>)> {
    let idx = ctx.registry.tuple_type_idx(elem)?;
    let elems = TypeRegistry::tuple_elements(elem)?
        .into_iter()
        .map(|s| s.chars().filter(|c| !c.is_whitespace()).collect())
        .collect();
    Some((idx, elems))
}

/// `path` extended by one step into field `i` of the tuple `tuple_idx`.
fn tuple_path_step(path: &[(u32, u32)], tuple_idx: u32, i: usize) -> Vec<(u32, u32)> {
    let mut next = path.to_vec();
    next.push((tuple_idx, i as u32));
    next
}

/// The registry slot of a carrier element (`Result<..>`, `Option<..>`,
/// `List<..>`) the pre-pass already found; a miss here is a bug in the
/// pre-pass, reported as a validation error rather than a half-written body.
fn tuple_element_type_idx(lookup: Option<u32>, what: &str) -> Result<u32, WasmGcError> {
    lookup.ok_or_else(|| {
        WasmGcError::Validation(format!(
            "tuple match: element is not a registered {what} (the pre-pass admitted it)"
        ))
    })
}

/// Emit one element's test — an `i32` verdict left on the stack — for a
/// shape [`tuple_element_admitted`] admits that tests its field.
/// Returns `false` for an irrefutable element, which emits nothing.
fn emit_tuple_element_test(
    func: &mut Function,
    scratch: u32,
    path: &[(u32, u32)],
    pat: &MirPattern,
    elem: &str,
    ctx: &EmitCtx<'_>,
) -> Result<bool, WasmGcError> {
    match pat {
        // A nested tuple ANDs its own elements' tests.
        MirPattern::Tuple(items) => {
            let (inner_idx, inner_elems) = nested_tuple_layout(elem, ctx).ok_or_else(|| {
                WasmGcError::Validation(format!(
                    "tuple match: element `{elem}` is not a registered tuple (the pre-pass admitted it)"
                ))
            })?;
            let mut tests = 0u32;
            for (j, (sub, sub_elem)) in items.iter().zip(&inner_elems).enumerate() {
                let sub_path = tuple_path_step(path, inner_idx, j);
                if emit_tuple_element_test(func, scratch, &sub_path, sub, sub_elem, ctx)? {
                    if tests > 0 {
                        func.instruction(&Instruction::I32And);
                    }
                    tests += 1;
                }
            }
            return Ok(tests > 0);
        }
        // A `String` literal compares through `__wasmgc_string_eq`, as the
        // `String` match cascade does.
        MirPattern::Literal(Literal::Str(lit)) => {
            let (eq_idx, s_idx) = tuple_string_eq(ctx).ok_or_else(|| {
                WasmGcError::Validation(
                    "tuple match: a String literal element needs __wasmgc_string_eq (the pre-pass admitted it)"
                        .into(),
                )
            })?;
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefCastNullable(
                wasm_encoder::HeapType::Concrete(s_idx),
            ));
            emit_string_literal_bytes(func, lit.as_bytes(), ctx)?;
            func.instruction(&Instruction::Call(eq_idx));
        }
        MirPattern::Literal(Literal::Float(f)) => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::F64Const((*f).into()));
            func.instruction(&Instruction::F64Eq);
        }
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(bc @ (BuiltinCtor::ResultOk | BuiltinCtor::ResultErr)),
            ..
        } => {
            let res_idx = tuple_element_type_idx(ctx.registry.result_type_idx(elem), "Result")?;
            let expected_tag = if matches!(bc, BuiltinCtor::ResultOk) {
                RESULT_OK_TAG
            } else {
                RESULT_ERR_TAG
            };
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(res_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: res_idx,
                field_index: 0,
            });
            func.instruction(&Instruction::I32Const(expected_tag));
            func.instruction(&Instruction::I32Eq);
        }
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(bc @ (BuiltinCtor::OptionSome | BuiltinCtor::OptionNone)),
            ..
        } => {
            let opt_idx = tuple_element_type_idx(ctx.registry.option_type_idx(elem), "Option")?;
            let expected_tag = if matches!(bc, BuiltinCtor::OptionSome) {
                OPTION_SOME_TAG
            } else {
                OPTION_NONE_TAG
            };
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(opt_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: opt_idx,
                field_index: 0,
            });
            func.instruction(&Instruction::I32Const(expected_tag));
            func.instruction(&Instruction::I32Eq);
        }
        MirPattern::Ctor {
            ctor: MirCtor::User(ctor_id),
            bindings,
            ..
        } => {
            let info = mir_user_variant_info(*ctor_id, ctx)?;
            if ctx.registry.newtype_underlying(&info.parent).is_some() && bindings.len() == 1 {
                return Ok(false);
            }
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefTestNonNull(
                wasm_encoder::HeapType::Concrete(info.type_idx),
            ));
        }
        // A list is null when empty (mirror of `emit_mir_list_match`).
        MirPattern::EmptyList => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefIsNull);
        }
        MirPattern::Cons { .. } => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::RefIsNull);
            func.instruction(&Instruction::I32Eqz);
        }
        MirPattern::Literal(Literal::Bool(b)) => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::I32Const(i32::from(*b)));
            func.instruction(&Instruction::I32Eq);
        }
        // The field is a boxed `$AverInt` under bignum, so the literal is
        // lifted and compared with `__aint_eq`, as the Int-literal cascade
        // does for a boxed subject; with bignum off the field is a scalar
        // `i64`.
        MirPattern::Literal(Literal::Int(n)) => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::I64Const(*n));
            if ctx.registry.bignum {
                let from_i64 = ctx.fn_map.builtins.get("__aint_from_i64").copied().ok_or(
                    WasmGcError::Validation(
                        "bignum active but __aint_from_i64 helper not registered".into(),
                    ),
                )?;
                let eq = ctx.fn_map.builtins.get("__aint_eq").copied().ok_or(
                    WasmGcError::Validation(
                        "bignum active but __aint_eq helper not registered".into(),
                    ),
                )?;
                func.instruction(&Instruction::Call(from_i64));
                func.instruction(&Instruction::Call(eq));
            } else {
                func.instruction(&Instruction::I64Eq);
            }
        }
        _ => return Ok(false),
    }
    Ok(true)
}

/// Write one element's binds into their slots on the taken arm: a direct
/// `Bind` captures the whole field, a `Result`/`Option` ctor its payload, a
/// `Cons` its head and tail. An ignored bind (`u16::MAX`) writes nothing.
fn emit_tuple_element_binds(
    func: &mut Function,
    scratch: u32,
    path: &[(u32, u32)],
    pat: &MirPattern,
    elem: &str,
    ctx: &EmitCtx<'_>,
) -> Result<(), WasmGcError> {
    const NO_SLOT: u32 = u16::MAX as u32;
    match pat {
        MirPattern::Tuple(items) => {
            let (inner_idx, inner_elems) = nested_tuple_layout(elem, ctx).ok_or_else(|| {
                WasmGcError::Validation(format!(
                    "tuple match: element `{elem}` is not a registered tuple (the pre-pass admitted it)"
                ))
            })?;
            for (j, (sub, sub_elem)) in items.iter().zip(&inner_elems).enumerate() {
                let sub_path = tuple_path_step(path, inner_idx, j);
                emit_tuple_element_binds(func, scratch, &sub_path, sub, sub_elem, ctx)?;
            }
        }
        MirPattern::Bind(slot, _) if slot.0 != NO_SLOT => {
            emit_tuple_field(func, scratch, path);
            func.instruction(&Instruction::LocalSet(slot.0));
        }
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(bc @ (BuiltinCtor::ResultOk | BuiltinCtor::ResultErr)),
            bindings,
            ..
        } => {
            let res_idx = tuple_element_type_idx(ctx.registry.result_type_idx(elem), "Result")?;
            let payload_field: u32 = if matches!(bc, BuiltinCtor::ResultOk) {
                1
            } else {
                2
            };
            for binding in bindings {
                if binding.0 == NO_SLOT {
                    continue;
                }
                emit_tuple_field(func, scratch, path);
                func.instruction(&Instruction::RefCastNonNull(
                    wasm_encoder::HeapType::Concrete(res_idx),
                ));
                func.instruction(&Instruction::StructGet {
                    struct_type_index: res_idx,
                    field_index: payload_field,
                });
                func.instruction(&Instruction::LocalSet(binding.0));
            }
        }
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(BuiltinCtor::OptionSome),
            bindings,
            ..
        } => {
            let opt_idx = tuple_element_type_idx(ctx.registry.option_type_idx(elem), "Option")?;
            for binding in bindings {
                if binding.0 == NO_SLOT {
                    continue;
                }
                emit_tuple_field(func, scratch, path);
                func.instruction(&Instruction::RefCastNonNull(
                    wasm_encoder::HeapType::Concrete(opt_idx),
                ));
                func.instruction(&Instruction::StructGet {
                    struct_type_index: opt_idx,
                    field_index: 1,
                });
                func.instruction(&Instruction::LocalSet(binding.0));
            }
        }
        // Mirror of `emit_mir_arm_body`: a newtype binds the field itself
        // (lifting a carrier's native `i64`), any other variant casts the
        // field and reads each bound payload.
        MirPattern::Ctor {
            ctor: MirCtor::User(ctor_id),
            bindings,
            ..
        } => {
            let info = mir_user_variant_info(*ctor_id, ctx)?;
            if ctx.registry.newtype_underlying(&info.parent).is_some() && bindings.len() == 1 {
                if bindings[0].0 != NO_SLOT {
                    emit_tuple_field(func, scratch, path);
                    if ctx.registry.is_eligible_carrier(&info.parent) {
                        super::emit_carrier_project_bridge(func, ctx)?;
                    }
                    func.instruction(&Instruction::LocalSet(bindings[0].0));
                }
                return Ok(());
            }
            for (field_index, binding) in bindings.iter().enumerate() {
                if binding.0 == NO_SLOT {
                    continue;
                }
                emit_tuple_field(func, scratch, path);
                func.instruction(&Instruction::RefCastNonNull(
                    wasm_encoder::HeapType::Concrete(info.type_idx),
                ));
                func.instruction(&Instruction::StructGet {
                    struct_type_index: info.type_idx,
                    field_index: field_index as u32,
                });
                func.instruction(&Instruction::LocalSet(binding.0));
            }
        }
        MirPattern::Cons { head, tail, .. } => {
            let list_idx = tuple_element_type_idx(ctx.registry.list_type_idx(elem), "List")?;
            for (field_index, slot) in [(0u32, head), (1u32, tail)] {
                if slot.0 == NO_SLOT {
                    continue;
                }
                emit_tuple_field(func, scratch, path);
                func.instruction(&Instruction::RefCastNonNull(
                    wasm_encoder::HeapType::Concrete(list_idx),
                ));
                func.instruction(&Instruction::StructGet {
                    struct_type_index: list_idx,
                    field_index,
                });
                func.instruction(&Instruction::LocalSet(slot.0));
            }
        }
        _ => {}
    }
    Ok(())
}

/// The recursive cascade body — mirror of `emit_tuple_constructor_arm_cascade`.
/// Reads each binding slot straight off the `MirPattern` node (`Bind`'s
/// `LocalId`, the `Ctor`'s `bindings`, the `Cons`'s head and tail), which
/// `lower.rs` seeded from the resolver's `binding_slots` in the same
/// preorder the oracle walks — so no parallel slot cursor is needed.
/// `elems` are the whitespace-free element types of the subject tuple.
#[allow(clippy::too_many_arguments)]
fn emit_mir_tuple_constructor_arm_cascade(
    func: &mut Function,
    scratch: u32,
    tuple_idx: u32,
    elems: &[String],
    arms: &[MirMatchArm],
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let Some(arm) = arms.first() else {
        // Exhaustiveness is proven by the typechecker; an empty tail is
        // unreachable, emitted as a stack-polymorphic `unreachable`.
        func.instruction(&Instruction::Unreachable);
        return Ok(Some(()));
    };
    match &arm.pattern {
        MirPattern::Wildcard => {
            // ETAP-2 SLICE 2b: arm tail — colour raw per the block type.
            ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
            if emit_mir_expr(func, &arm.body, slots, ctx)?.is_none() {
                return Ok(None);
            }
        }
        MirPattern::Bind(slot, _) => {
            if slot.0 != u32::from(u16::MAX) {
                func.instruction(&Instruction::LocalGet(scratch));
                func.instruction(&Instruction::LocalSet(slot.0));
            }
            ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
            if emit_mir_expr(func, &arm.body, slots, ctx)?.is_none() {
                return Ok(None);
            }
        }
        MirPattern::Tuple(items) => {
            // Verdict: AND together each testing element's verdict.
            let mut tests_emitted = 0u32;
            for (i, (pat, elem)) in items.iter().zip(elems).enumerate() {
                if emit_tuple_element_test(func, scratch, &[(tuple_idx, i as u32)], pat, elem, ctx)?
                {
                    if tests_emitted > 0 {
                        func.instruction(&Instruction::I32And);
                    }
                    tests_emitted += 1;
                }
            }
            if tests_emitted == 0 {
                func.instruction(&Instruction::I32Const(1));
            }
            func.instruction(&Instruction::If(block_ty));
            for (i, (pat, elem)) in items.iter().zip(elems).enumerate() {
                emit_tuple_element_binds(func, scratch, &[(tuple_idx, i as u32)], pat, elem, ctx)?;
            }
            // ETAP-2 SLICE 2b: arm tail — colour raw per the block type.
            ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
            if emit_mir_expr(func, &arm.body, slots, ctx)?.is_none() {
                return Ok(None);
            }
            func.instruction(&Instruction::Else);
            if emit_mir_tuple_constructor_arm_cascade(
                func,
                scratch,
                tuple_idx,
                elems,
                &arms[1..],
                block_ty,
                slots,
                ctx,
            )?
            .is_none()
            {
                return Ok(None);
            }
            func.instruction(&Instruction::End);
        }
        _ => return Ok(None),
    }
    Ok(Some(()))
}

/// A match on the `Option` or `Result` a twin hands back as its fields
/// (`wasm_gc::twins`): the payloads go to the arms' bindings, the tag picks
/// the arm, and no struct is made. As `emit_mir_map_get_match_fused`, the
/// payloads are popped before the branch, so the stack balances across it.
fn emit_twin_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    call: &crate::ir::mir::MirCall,
    twin: &crate::codegen::wasm_gc::twins::TwinEntry,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let result = m.arms.iter().any(arm_is_mir_result_ctor);
    let (yes, no) = if result {
        (BuiltinCtor::ResultOk, BuiltinCtor::ResultErr)
    } else {
        (BuiltinCtor::OptionSome, BuiltinCtor::OptionNone)
    };
    // Each constructor's arm, a wildcard standing in for a missing one.
    let arm = |c: BuiltinCtor| {
        m.arms.iter().find(|a| match &a.pattern {
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(x),
                ..
            } => *x == c,
            p => matches!(p, MirPattern::Wildcard),
        })
    };
    let (Some(first), Some(second)) = (arm(yes), arm(no)) else {
        return unsupported("a match on a twin's result without both its arms");
    };
    if super::twin::emit_call(func, call, twin, slots, ctx)?.is_none() {
        return Ok(None);
    }
    // Stack: tag, the `Ok`/`Some` payload, the `Err` payload. The tag of
    // `Ok` and `Some` is 1, so it picks the arm as it is.
    for arm in if result {
        vec![second, first]
    } else {
        vec![first]
    } {
        func.instruction(&match ctor_arm_binding_slot(arm) {
            Some(slot) => Instruction::LocalSet(slot),
            None => Instruction::Drop,
        });
    }
    const _: () = assert!(RESULT_OK_TAG == 1 && OPTION_SOME_TAG == 1);
    func.instruction(&Instruction::If(block_ty));
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &first.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &second.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// Mirror of `emit_map_get_match_fused` (emit.rs): the fused
/// `match Map.get(m, k) { Option.Some(v) -> …; Option.None -> … }`,
/// lowered through the per-(K,V) `get_pair` helper (multi-result
/// `(i32 found, V value)`) without ever allocating an `Option<V>`. The
/// value is popped into the `Some` binding slot (or dropped when there's
/// no binding) **before** the branch — wasm needs a balanced stack
/// across the `if`/`else` — then `found` selects the arm. Returns
/// `Ok(None)` (whole-fn fallback) if the subject isn't a 2-arg
/// `Map.get`, the map has no registered helpers, or a Some/None arm is
/// missing.
fn emit_mir_map_get_match_fused(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    // Subject is `Map.get(map, key)` — `subject_is_map_get` already
    // proved the builtin name + arity at the call site.
    let MirExpr::Call(call) = &m.subject.node else {
        return Ok(None);
    };
    let call = &call.node;
    if call.args.len() != 2 {
        return Ok(None);
    }
    let map = &call.args[0];
    let key = &call.args[1];

    let map_aver = aver_type_str_of(map);
    let canonical: String = map_aver.chars().filter(|c| !c.is_whitespace()).collect();
    let Some(helpers) = ctx.fn_map.map_helpers_lookup(&canonical) else {
        return Ok(None);
    };
    let get_pair = helpers.get_pair;

    // Locate the Some / None arms (a wildcard is the None catch-all; a
    // second wildcard fills Some) — mirror of the oracle's arm scan.
    let mut some_arm: Option<&MirMatchArm> = None;
    let mut none_arm: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::OptionSome),
                ..
            } => some_arm = Some(arm),
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::OptionNone),
                ..
            } => none_arm = Some(arm),
            MirPattern::Wildcard => {
                if none_arm.is_none() {
                    none_arm = Some(arm);
                } else if some_arm.is_none() {
                    some_arm = Some(arm);
                }
            }
            _ => {}
        }
    }
    let (Some(some_arm), Some(none_arm)) = (some_arm, none_arm) else {
        return Ok(None);
    };

    if emit_mir_expr(func, map, slots, ctx)?.is_none() {
        return Ok(None);
    }
    if emit_mir_expr(func, key, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Call(get_pair));
    // Stack: [..., found(i32), value(V)]. Pop V into the Some binding
    // (or drop it) unconditionally so the stack is balanced across the
    // branch; the value is harmlessly dead on the None side.
    match ctor_arm_binding_slot(some_arm) {
        Some(slot) => {
            func.instruction(&Instruction::LocalSet(slot));
        }
        None => {
            func.instruction(&Instruction::Drop);
        }
    }
    func.instruction(&Instruction::If(block_ty));
    // ETAP-2 SLICE 2b: re-set the raw colour for each arm tail (see
    // `block_ty_is_raw_i64`) so a bare `Int` arm body renders raw `i64`.
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &some_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &none_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// Mirror of `emit_string_match` (emit.rs): stash the subject in the
/// reserved `(ref null eq)` scratch, then a cascade of
/// `if __wasmgc_string_eq(subject, "lit") { body } else { … }` with the
/// first non-literal arm (typically `_`) as the innermost default.
/// Returns `None` (whole-fn fallback) if any subtree is unsupported or
/// the shape lacks the scratch / default the `ResolvedExpr` emitter
/// also requires.
pub(crate) fn emit_mir_string_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "String match needs a subject scratch slot but none was reserved".into(),
    ))?;
    let eq_idx = ctx
        .fn_map
        .builtins
        .get("__wasmgc_string_eq")
        .copied()
        .ok_or(WasmGcError::Validation(
            "String match: __wasmgc_string_eq builtin wasn't registered".into(),
        ))?;
    let s_idx = ctx
        .registry
        .string_array_type_idx
        .ok_or(WasmGcError::Validation(
            "String match needs the String type slot allocated".into(),
        ))?;

    // Stash the subject; read once per arm (cast `(ref null eq)` back to
    // `(ref null $string)` for `__wasmgc_string_eq`'s param shape).
    if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));

    // Literal-string arms in source order, then the first non-literal
    // arm as the single default (mirror of `emit_string_match`).
    let mut literal_arms: Vec<(&str, &Spanned<MirExpr>)> = Vec::new();
    let mut default_arm: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        if let MirPattern::Literal(Literal::Str(s)) = &arm.pattern {
            literal_arms.push((s.as_str(), &arm.body));
        } else if default_arm.is_none() {
            default_arm = Some(arm);
        }
    }
    let Some(default_arm) = default_arm else {
        return unsupported("a `String` match without a catch-all arm");
    };
    let default_body = &default_arm.body;
    let result_raw = block_ty_is_raw_i64(block_ty);

    let mut ends_to_close = 0usize;
    for (lit, body) in &literal_arms {
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNullable(
            wasm_encoder::HeapType::Concrete(s_idx),
        ));
        emit_string_literal_bytes(func, lit.as_bytes(), ctx)?;
        func.instruction(&Instruction::Call(eq_idx));
        func.instruction(&Instruction::If(block_ty));
        ctx.int_result_raw.set(result_raw);
        if emit_mir_expr(func, body, slots, ctx)?.is_none() {
            return Ok(None);
        }
        func.instruction(&Instruction::Else);
        ends_to_close += 1;
    }
    // A named catch-all (`other -> …`) captures the subject.
    if let MirPattern::Bind(slot, _) = &default_arm.pattern
        && slot.0 != u32::from(u16::MAX)
    {
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNullable(
            wasm_encoder::HeapType::Concrete(s_idx),
        ));
        func.instruction(&Instruction::LocalSet(slot.0));
    }
    ctx.int_result_raw.set(result_raw);
    if emit_mir_expr(func, default_body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    for _ in 0..ends_to_close {
        func.instruction(&Instruction::End);
    }
    Ok(Some(()))
}

/// A `Float` subject matched against literals: `subject == lit ? body :
/// <rest>` with `f64.eq`, as the VM and the Rust backend compare, then the
/// catch-all, which may bind the subject. A computed subject is evaluated
/// once into its own `f64` local; a slot read is read again per test.
fn emit_mir_float_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let mut literal_arms: Vec<(f64, &Spanned<MirExpr>)> = Vec::new();
    let mut fallback: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::Literal(Literal::Float(f)) => literal_arms.push((*f, &arm.body)),
            MirPattern::Wildcard | MirPattern::Bind(..) => {
                fallback = Some(arm);
                break;
            }
            other => return unsupported(format!("a `{other:?}` arm in a `Float` match")),
        }
    }
    let Some(fallback) = fallback else {
        return unsupported("a `Float` match without a catch-all arm");
    };
    let stash = if is_pure_read(&m.subject.node) {
        None
    } else {
        ctx.int_result_raw.set(false);
        if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
            return Ok(None);
        }
        let local = slots.match_subject_local(ValType::F64);
        func.instruction(&Instruction::LocalSet(local));
        Some(local)
    };
    let read_subject = |func: &mut Function| -> Result<Option<()>, WasmGcError> {
        if let Some(local) = stash {
            func.instruction(&Instruction::LocalGet(local));
            return Ok(Some(()));
        }
        ctx.int_result_raw.set(false);
        Ok(emit_mir_expr(func, &m.subject, slots, ctx)?.map(|_| ()))
    };
    let result_raw = block_ty_is_raw_i64(block_ty);
    for (lit, body) in &literal_arms {
        if read_subject(func)?.is_none() {
            return Ok(None);
        }
        func.instruction(&Instruction::F64Const((*lit).into()));
        func.instruction(&Instruction::F64Eq);
        func.instruction(&Instruction::If(block_ty));
        ctx.int_result_raw.set(result_raw);
        if emit_mir_expr(func, body, slots, ctx)?.is_none() {
            return Ok(None);
        }
        func.instruction(&Instruction::Else);
    }
    if let MirPattern::Bind(slot, _) = &fallback.pattern
        && slot.0 != u32::from(u16::MAX)
    {
        if read_subject(func)?.is_none() {
            return Ok(None);
        }
        func.instruction(&Instruction::LocalSet(slot.0));
    }
    ctx.int_result_raw.set(result_raw);
    if emit_mir_expr(func, &fallback.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    for _ in &literal_arms {
        func.instruction(&Instruction::End);
    }
    Ok(Some(()))
}

/// Store the machine word of the `Int` tree `subject` in a fresh `i64`
/// local and return it. A Small value is its word; a Big one (only the exact
/// path gives one) is stored as an `i64` none of `arms` tests, so it falls
/// through to the catch-all, as it does on the boxed path.
fn stash_word(
    func: &mut Function,
    subject: &Spanned<MirExpr>,
    arms: &[(i64, &Spanned<MirExpr>)],
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<u32>, WasmGcError> {
    let Some(aint_idx) = ctx.registry.aint_struct_idx.filter(|_| ctx.registry.bignum) else {
        return unsupported("an Int tree on the machine word without the Int carrier");
    };
    let aint = aver_to_wasm("Int", Some(ctx.registry))?.unwrap_or(ValType::I64);
    let mut none = i64::MIN;
    while arms.iter().any(|(k, _)| *k == none) {
        none += 1;
    }
    let boxed = slots.match_subject_local(aint);
    let word = slots.match_subject_local(ValType::I64);
    // `$AverInt`: field 0 the Small value, field 1 the Big magnitude (null
    // for a Small value).
    let after_exact = &mut |f: &mut Function| {
        f.instruction(&Instruction::LocalTee(boxed));
        f.instruction(&Instruction::StructGet {
            struct_type_index: aint_idx,
            field_index: 1,
        });
        f.instruction(&Instruction::RefIsNull);
        f.instruction(&Instruction::If(wasm_encoder::BlockType::Result(
            ValType::I64,
        )));
        f.instruction(&Instruction::LocalGet(boxed));
        f.instruction(&Instruction::StructGet {
            struct_type_index: aint_idx,
            field_index: 0,
        });
        f.instruction(&Instruction::Else);
        f.instruction(&Instruction::I64Const(none));
        f.instruction(&Instruction::End);
        Ok(Some(()))
    };
    ctx.int_result_raw.set(false);
    if super::int_tree::emit_word(func, subject, slots, ctx, after_exact)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(word));
    Ok(Some(word))
}

/// A computed `Int` match subject held in its own local, and whether it was
/// stored as a raw `i64` or as a boxed `Int`.
#[derive(Clone, Copy)]
pub(crate) struct IntSubjectStash {
    local: u32,
    raw: bool,
}

/// Mirror of `emit_int_match_cascade` (emit.rs): `subject == lit ?
/// body : <rest>`, recomputing the subject per arm (no scratch slot).
/// Returns `None` if any subtree falls outside the supported subset.
#[allow(clippy::too_many_arguments)]
pub(crate) fn emit_mir_int_cascade(
    func: &mut Function,
    subject: &Spanned<MirExpr>,
    stash: Option<IntSubjectStash>,
    typed_arms: &[(i64, &Spanned<MirExpr>)],
    fallback: &Spanned<MirExpr>,
    fallback_slot: Option<LocalId>,
    block_ty: wasm_encoder::BlockType,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let Some(((pat_lit, body), rest)) = typed_arms.split_first() else {
        // No literal arms left — emit the catch-all body. An identifier
        // catch-all also captures the subject. String-index fusion uses this
        // exact shape to bind the raw codepoint after its -1 sentinel arm.
        if let Some(slot) = fallback_slot {
            let held = twin::held(slot.0).is_some();
            let emitted = match stash {
                // A slot a twin holds takes the stashed `i64`, or the value.
                Some(IntSubjectStash { local, raw }) if held => {
                    if raw {
                        func.instruction(&Instruction::LocalGet(local));
                    } else {
                        func.instruction(&Instruction::I64Const(0));
                        twin::set_held(func, slot.0, Some(local), ctx);
                    }
                    Some(raw)
                }
                // The stashed subject, converted to the binder's colour: a
                // raw value lifts into a boxed slot, a boxed one cannot be
                // narrowed into a bare slot here.
                Some(IntSubjectStash { local, raw }) => {
                    let bare = ctx.slot_is_bare(slot.0);
                    if bare && !raw {
                        return unsupported(
                            "an `Int` match binding a computed boxed subject into a bare slot",
                        );
                    }
                    func.instruction(&Instruction::LocalGet(local));
                    if raw && !bare {
                        lift_i64_result_to_aint(func, ctx)?;
                    }
                    Some(true)
                }
                None if held => twin::bind(func, slot.0, subject, slots, ctx)?,
                None if ctx.slot_is_bare(slot.0) => emit_mir_int_raw(func, subject, slots, ctx)?,
                None => {
                    ctx.int_result_raw.set(false);
                    emit_mir_expr(func, subject, slots, ctx)?
                }
            };
            let Some(store) = emitted else {
                return Ok(None);
            };
            if slot.0 == u32::from(u16::MAX) {
                func.instruction(&Instruction::Drop);
            } else if store {
                func.instruction(&Instruction::LocalSet(slot.0));
            }
        }
        ctx.int_result_raw.set(result_raw);
        if emit_mir_expr(func, fallback, slots, ctx)?.is_none() {
            return Ok(None);
        }
        return Ok(Some(()));
    };
    // ETAP-2 SLICE 2b: a BARE subject (`match n { 0 -> … }`, `n` a raw i64)
    // is compared with the scalar `i64.const` + `i64.eq` — the literal is
    // NOT lifted to `$aint`. The boxed (`$aint` ref) subject keeps the
    // `__aint_from_i64` + `__aint_eq` path. The subject is a value position,
    // so emit it with the colour cleared.
    // A slot a twin holds is compared on its `i64`; a Big value equals no
    // literal.
    let held = match &subject.node {
        MirExpr::Local(l) if stash.is_none() => {
            super::twin::held(l.node.slot.0).map(|(_, big)| (slots.local(l.node.slot.0), big))
        }
        _ => None,
    };
    let subject_raw = match stash {
        Some(IntSubjectStash { local, raw }) => {
            func.instruction(&Instruction::LocalGet(local));
            raw
        }
        None if let Some((word, _)) = held => {
            func.instruction(&Instruction::LocalGet(word));
            true
        }
        None => {
            let raw = super::mir_renders_raw_i64(&subject.node, ctx);
            ctx.int_result_raw.set(false);
            if emit_mir_expr(func, subject, slots, ctx)?.is_none() {
                return Ok(None);
            }
            raw
        }
    };
    // bignum slice 4 (eq+hash gap) — under the flag a BOXED subject is an
    // `$aint` ref, so the literal must be lifted to a Small `$aint`
    // (`__aint_from_i64`) and compared with `__aint_eq`. The flag-off path
    // (and a bare i64 subject) stays the byte-identical `i64.const` +
    // `i64.eq`. Without this, an Int-literal `match` (`match n { 0 -> …, _
    // -> … }`) over a boxed subject emits an `i64.eq` on a struct ref —
    // invalid wasm.
    if ctx.registry.bignum && !subject_raw {
        let from_i64 =
            ctx.fn_map
                .builtins
                .get("__aint_from_i64")
                .copied()
                .ok_or(WasmGcError::Validation(
                    "bignum active but __aint_from_i64 helper not registered".into(),
                ))?;
        let eq = ctx
            .fn_map
            .builtins
            .get("__aint_eq")
            .copied()
            .ok_or(WasmGcError::Validation(
                "bignum active but __aint_eq helper not registered".into(),
            ))?;
        func.instruction(&Instruction::I64Const(*pat_lit));
        func.instruction(&Instruction::Call(from_i64));
        func.instruction(&Instruction::Call(eq));
    } else {
        func.instruction(&Instruction::I64Const(*pat_lit));
        func.instruction(&Instruction::I64Eq);
        if let Some((_, big)) = held {
            func.instruction(&Instruction::LocalGet(big));
            func.instruction(&Instruction::I32Eqz);
            func.instruction(&Instruction::I32And);
        }
    }
    func.instruction(&Instruction::If(block_ty));
    // The matched arm body is a result tail — colour it raw when the match
    // result is raw.
    ctx.int_result_raw.set(result_raw);
    if emit_mir_expr(func, body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    if emit_mir_int_cascade(
        func,
        subject,
        stash,
        rest,
        fallback,
        fallback_slot,
        block_ty,
        result_raw,
        slots,
        ctx,
    )?
    .is_none()
    {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// `true` for a match subject that performs nothing — a slot read, a field
/// projection or a literal — so a match that binds nothing from it may skip
/// it. Anything else is evaluated for what it does, even when no arm looks
/// at its value.
fn is_pure_read(subject: &MirExpr) -> bool {
    matches!(
        subject,
        MirExpr::Local(_) | MirExpr::Project(_) | MirExpr::Literal(_)
    )
}

/// `true` for an arm whose pattern is a built-in `Result.Ok` /
/// `Result.Err` constructor (mirror of `arm_is_result_pattern_resolved`).
pub(crate) fn arm_is_mir_result_ctor(arm: &MirMatchArm) -> bool {
    matches!(
        &arm.pattern,
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(BuiltinCtor::ResultOk | BuiltinCtor::ResultErr),
            ..
        }
    )
}

/// `true` for an arm whose pattern is a built-in `Option.Some` /
/// `Option.None` constructor (mirror of `arm_is_option_pattern_resolved`).
pub(crate) fn arm_is_mir_option_ctor(arm: &MirMatchArm) -> bool {
    matches!(
        &arm.pattern,
        MirPattern::Ctor {
            ctor: MirCtor::Builtin(BuiltinCtor::OptionSome | BuiltinCtor::OptionNone),
            ..
        }
    )
}

/// `true` when `subject` is `Map.get(m, k)` — the fused-match shape
/// `emit_match` lowers without allocating an `Option<V>`. This shape
/// falls back so the plain Option-match emit can't diverge from
/// `emit_map_get_match_fused`.
pub(crate) fn subject_is_map_get(subject: &Spanned<MirExpr>, ctx: &EmitCtx<'_>) -> bool {
    if let MirExpr::Call(call) = &subject.node
        && let MirCallee::Builtin(id) = call.node.callee
        && let Some(name) = ctx.mir_builtins.and_then(|names| names.get(id.0 as usize))
    {
        return name == "Map.get" && call.node.args.len() == 2;
    }
    false
}

/// The payload-binding wasm slot for a constructor-pattern arm, mirror
/// of `emit_option_match` / `emit_result_match`'s
/// `arm.binding_slots.get().first()` + `slot != u16::MAX` guard. The
/// MIR `bindings` are seeded from the resolver's `binding_slots`
/// (`lower.rs::take_pattern_bindings`), so the slot is identical; an
/// ignored / absent binding is `u16::MAX` → `None` (no extraction).
pub(crate) fn ctor_arm_binding_slot(arm: &MirMatchArm) -> Option<u32> {
    if let MirPattern::Ctor { bindings, .. } = &arm.pattern
        && let Some(slot) = bindings.first()
        && slot.0 != u32::from(u16::MAX)
    {
        return Some(slot.0);
    }
    None
}

/// Mirror of `emit_option_match` (emit.rs): stash the subject, test the
/// tag field (struct field 0 == 1 ⇒ `Some`), extract the payload
/// (field 1) into the `Some` arm's binding slot when present, then the
/// `if`/`else` bodies. The wildcard arm is the `None` catch-all.
pub(crate) fn emit_mir_option_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "Option match needs a subject scratch slot but none was reserved".into(),
    ))?;
    let subject_ty = aver_type_str_of(&m.subject);
    let canonical: String = subject_ty.chars().filter(|c| !c.is_whitespace()).collect();
    let opt_idx = ctx
        .registry
        .option_type_idx(&canonical)
        .ok_or(WasmGcError::Validation(format!(
            "Option match: subject type `{subject_ty}` is not a registered Option<T>"
        )))?;

    // Locate Some / None arms; a wildcard is the None catch-all (then
    // Some) — same convention as `emit_option_match`.
    let mut some_arm: Option<&MirMatchArm> = None;
    let mut none_arm: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::OptionSome),
                ..
            } => some_arm = Some(arm),
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::OptionNone),
                ..
            } => none_arm = Some(arm),
            MirPattern::Wildcard | MirPattern::Bind(..) => {
                if none_arm.is_none() {
                    none_arm = Some(arm);
                } else if some_arm.is_none() {
                    some_arm = Some(arm);
                }
            }
            _ => {}
        }
    }
    let (Some(some_arm), Some(none_arm)) = (some_arm, none_arm) else {
        return unsupported(format!("a match on `{subject_ty}` without both its arms"));
    };

    if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));

    func.instruction(&Instruction::LocalGet(scratch));
    func.instruction(&Instruction::RefCastNonNull(
        wasm_encoder::HeapType::Concrete(opt_idx),
    ));
    func.instruction(&Instruction::StructGet {
        struct_type_index: opt_idx,
        field_index: 0,
    });
    func.instruction(&Instruction::I32Const(OPTION_SOME_TAG));
    func.instruction(&Instruction::I32Eq);
    func.instruction(&Instruction::If(block_ty));

    if let Some(slot) = ctor_arm_binding_slot(some_arm) {
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNonNull(
            wasm_encoder::HeapType::Concrete(opt_idx),
        ));
        func.instruction(&Instruction::StructGet {
            struct_type_index: opt_idx,
            field_index: 1,
        });
        func.instruction(&Instruction::LocalSet(slot));
    }
    // ETAP-2 SLICE 2b: re-set the raw colour for each arm tail (see
    // `block_ty_is_raw_i64`) so a bare `Int` arm body renders raw `i64`.
    emit_bind_whole_subject(func, scratch, some_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &some_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    emit_bind_whole_subject(func, scratch, none_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &none_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// Mirror of `emit_result_match` (emit.rs): tag field 0 == 1 ⇒ `Ok`
/// (payload field 1), else `Err` (payload field 2). Each arm extracts
/// its payload into its binding slot when present. A wildcard is the
/// `Err` catch-all (then `Ok`).
pub(crate) fn emit_mir_result_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "Result match needs a subject scratch slot but none was reserved".into(),
    ))?;
    let subject_ty = aver_type_str_of(&m.subject);
    let canonical: String = subject_ty.chars().filter(|c| !c.is_whitespace()).collect();
    let res_idx = ctx
        .registry
        .result_type_idx(&canonical)
        .ok_or(WasmGcError::Validation(format!(
            "Result match: subject type `{subject_ty}` is not a registered Result<T,E>"
        )))?;

    let mut ok_arm: Option<&MirMatchArm> = None;
    let mut err_arm: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::ResultOk),
                ..
            } => ok_arm = Some(arm),
            MirPattern::Ctor {
                ctor: MirCtor::Builtin(BuiltinCtor::ResultErr),
                ..
            } => err_arm = Some(arm),
            MirPattern::Wildcard | MirPattern::Bind(..) => {
                if err_arm.is_none() {
                    err_arm = Some(arm);
                } else if ok_arm.is_none() {
                    ok_arm = Some(arm);
                }
            }
            _ => {}
        }
    }
    let (Some(ok_arm), Some(err_arm)) = (ok_arm, err_arm) else {
        return unsupported(format!("a match on `{subject_ty}` without both its arms"));
    };

    if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));

    func.instruction(&Instruction::LocalGet(scratch));
    func.instruction(&Instruction::RefCastNonNull(
        wasm_encoder::HeapType::Concrete(res_idx),
    ));
    func.instruction(&Instruction::StructGet {
        struct_type_index: res_idx,
        field_index: 0,
    });
    func.instruction(&Instruction::I32Const(RESULT_OK_TAG));
    func.instruction(&Instruction::I32Eq);
    func.instruction(&Instruction::If(block_ty));

    if let Some(slot) = ctor_arm_binding_slot(ok_arm) {
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNonNull(
            wasm_encoder::HeapType::Concrete(res_idx),
        ));
        func.instruction(&Instruction::StructGet {
            struct_type_index: res_idx,
            field_index: 1,
        });
        func.instruction(&Instruction::LocalSet(slot));
    }
    // ETAP-2 SLICE 2b: the arm body is a result tail — re-set the raw colour
    // (the `emit_mir_match` entry cleared it for the boxed subject) so a bare
    // arm body (e.g. an `Int` literal in a `bare_return` fn) renders as raw
    // `i64`, matching the `Result(I64)` block type. Without it the literal
    // takes the boxed `__aint_from_i64` path and pushes an `$AverInt` ref
    // where the block expects `i64` — a wasm validation error (the v4 bug).
    emit_bind_whole_subject(func, scratch, ok_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &ok_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    if let Some(slot) = ctor_arm_binding_slot(err_arm) {
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNonNull(
            wasm_encoder::HeapType::Concrete(res_idx),
        ));
        func.instruction(&Instruction::StructGet {
            struct_type_index: res_idx,
            field_index: 2,
        });
        func.instruction(&Instruction::LocalSet(slot));
    }
    emit_bind_whole_subject(func, scratch, err_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &err_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// Mirror of `emit_list_match` (emit.rs): a `ref.is_null` tag test —
/// null ⇒ the `[]` arm, else the `[head, ..tail]` arm, which extracts
/// head (struct field 0) and tail (field 1) into the `Cons` pattern's
/// binding slots (each guarded by the `u16::MAX` sentinel) before
/// emitting the body. A wildcard is the empty (then cons) catch-all.
pub(crate) fn emit_mir_list_match(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "List match needs a subject scratch slot but none was reserved".into(),
    ))?;
    let subject_ty = aver_type_str_of(&m.subject);
    let canonical: String = subject_ty.chars().filter(|c| !c.is_whitespace()).collect();
    let list_idx = ctx
        .registry
        .list_type_idx(&canonical)
        .ok_or(WasmGcError::Validation(format!(
            "List match: subject type `{subject_ty}` is not a registered List<T>"
        )))?;

    let mut empty_arm: Option<&MirMatchArm> = None;
    let mut cons_arm: Option<&MirMatchArm> = None;
    for arm in &m.arms {
        match &arm.pattern {
            MirPattern::EmptyList => empty_arm = Some(arm),
            MirPattern::Cons { .. } => cons_arm = Some(arm),
            MirPattern::Wildcard | MirPattern::Bind(..) => {
                if empty_arm.is_none() {
                    empty_arm = Some(arm);
                } else if cons_arm.is_none() {
                    cons_arm = Some(arm);
                }
            }
            _ => {}
        }
    }
    let (Some(empty_arm), Some(cons_arm)) = (empty_arm, cons_arm) else {
        return unsupported(format!("a match on `{subject_ty}` without both its arms"));
    };

    let tail_ignored = match &cons_arm.pattern {
        MirPattern::Cons { tail, .. } => tail.0 == u32::from(u16::MAX),
        _ => false,
    };
    let whole_bound = |arm: &MirMatchArm| matches!(&arm.pattern, MirPattern::Bind(slot, _) if slot.0 != u32::from(u16::MAX));
    let indexed_read = if tail_ignored && !whole_bound(empty_arm) {
        emit_dropped_carrier_read(func, &m.subject, slots, ctx)?
    } else {
        None
    };
    match indexed_read {
        Some(false) => return Ok(None),
        Some(true) => {}
        None => {
            if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
                return Ok(None);
            }
        }
    }
    func.instruction(&Instruction::LocalSet(scratch));

    func.instruction(&Instruction::LocalGet(scratch));
    func.instruction(&Instruction::RefIsNull);
    func.instruction(&Instruction::If(block_ty));
    // ETAP-2 SLICE 2b: re-set the raw colour for each arm tail (see
    // `block_ty_is_raw_i64`) so a bare `Int` arm body renders raw `i64`.
    emit_bind_whole_subject(func, scratch, empty_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &empty_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::Else);
    if let MirPattern::Cons { head, tail, .. } = &cons_arm.pattern {
        if head.0 != u32::from(u16::MAX) {
            func.instruction(&Instruction::LocalGet(scratch));
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(list_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: list_idx,
                field_index: 0,
            });
            func.instruction(&Instruction::LocalSet(head.0));
        }
        if tail.0 != u32::from(u16::MAX) {
            func.instruction(&Instruction::LocalGet(scratch));
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(list_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: list_idx,
                field_index: 1,
            });
            func.instruction(&Instruction::LocalSet(tail.0));
        }
    }
    emit_bind_whole_subject(func, scratch, cons_arm, &subject_ty, ctx)?;
    ctx.int_result_raw.set(block_ty_is_raw_i64(block_ty));
    if emit_mir_expr(func, &cons_arm.body, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::End);
    Ok(Some(()))
}

/// `List.drop(x.carrier, n)` as the subject of a list match that never reads
/// the tail: only whether an element is left and which one it is matter, so
/// the packed carrier's `get` helper answers with at most one cons cell in
/// O(1) instead of unpacking the array and walking `n` cells. Generic over
/// every proof-packed structural refinement (`Bytes.get` is written this
/// way). `None` when the shape or the helper is absent, so the caller emits
/// the subject as usual; otherwise whether the subject was produced.
fn emit_dropped_carrier_read(
    func: &mut Function,
    subject: &Spanned<MirExpr>,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<bool>, WasmGcError> {
    let MirExpr::Call(call) = &subject.node else {
        return Ok(None);
    };
    let MirCallee::Builtin(id) = call.node.callee else {
        return Ok(None);
    };
    let is_drop = ctx
        .mir_builtins
        .and_then(|names| names.get(id.0 as usize))
        .is_some_and(|name| name == "List.drop");
    if !is_drop || call.node.args.len() != 2 {
        return Ok(None);
    }
    let Some((base, type_name)) =
        super::records::mir_packed_carrier_projection(&call.node.args[0], ctx)
    else {
        return Ok(None);
    };
    let Some(get) = ctx
        .fn_map
        .packed_sequence_ops_lookup(&type_name)
        .and_then(|ops| ops.get)
    else {
        return Ok(None);
    };
    if emit_mir_expr(func, base, slots, ctx)?.is_none() {
        return Ok(Some(false));
    }
    if !super::builtins::emit_aint_arg_as_i64_sat(func, &call.node.args[1], slots, ctx)? {
        return Ok(Some(false));
    }
    func.instruction(&Instruction::Call(get));
    Ok(Some(true))
}

/// A named catch-all (`other -> …`) after arms that test the subject
/// captures the whole scratch-held subject: read the scratch, cast it back
/// to the subject's own wasm type and store it in the binder's slot. Any
/// other arm (a constructor, `_`, an ignored binder) stores nothing.
fn emit_bind_whole_subject(
    func: &mut Function,
    scratch: u32,
    arm: &MirMatchArm,
    subject_ty: &str,
    ctx: &EmitCtx<'_>,
) -> Result<(), WasmGcError> {
    let MirPattern::Bind(slot, _) = &arm.pattern else {
        return Ok(());
    };
    if slot.0 == u32::from(u16::MAX) {
        return Ok(());
    }
    func.instruction(&Instruction::LocalGet(scratch));
    match aver_to_wasm(subject_ty, Some(ctx.registry))? {
        Some(ValType::Ref(wasm_encoder::RefType {
            heap_type: wasm_encoder::HeapType::Concrete(idx),
            ..
        })) => {
            func.instruction(&Instruction::RefCastNullable(
                wasm_encoder::HeapType::Concrete(idx),
            ));
        }
        Some(ValType::Ref(_)) => {}
        other => {
            return Err(WasmGcError::Validation(format!(
                "a binder over a `{subject_ty}` subject held in the match scratch has no ref type ({other:?})"
            )));
        }
    }
    func.instruction(&Instruction::LocalSet(slot.0));
    Ok(())
}

/// Resolve a `MirCtor::User(CtorId)` to its registry `VariantInfo`,
/// mirroring `emit_match`'s `ctor_dotted_name` + `variant_in` lookup:
/// the parent type name comes from the ctor's owning type's `key.name`,
/// the bare variant name from the ctor entry; the registry is keyed by
/// `(parent, bare)` (with a bare-name fallback for non-colliding types).
pub(crate) fn mir_user_variant_info<'a>(
    ctor_id: CtorId,
    ctx: &'a EmitCtx<'_>,
) -> Result<&'a VariantInfo, WasmGcError> {
    let ctor_entry = ctx.symbol_table.ctor_entry(ctor_id);
    let bare = ctor_entry.name.as_str();
    let parent = ctx
        .symbol_table
        .type_entry(ctor_entry.owning_type)
        .key
        .name
        .clone();
    ctx.registry
        .variant_in(&parent, bare)
        .or_else(|| ctx.registry.variant(bare))
        .ok_or(WasmGcError::Validation(format!(
            "unknown variant `{parent}.{bare}` in match"
        )))
}

/// Emit a covered arm body, returning `None` if the body falls outside
/// the supported subset (propagated as a whole-fn fallback). `result_raw`
/// is the match-tail raw colour (ETAP-2 SLICE 2b): re-set here because the
/// body is a result tail and the `emit_mir_match` entry cleared the colour
/// for the boxed subject. A bare `Int` arm body then renders raw `i64` to
/// match the `i64` block type / fn return.
pub(crate) fn emit_mir_arm_body_value(
    func: &mut Function,
    body: &Spanned<MirExpr>,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    ctx.int_result_raw.set(result_raw);
    Ok(emit_mir_expr(func, body, slots, ctx)?.map(|_| ()))
}

/// Mirror of `emit_single_variant_match` (emit.rs): an irrefutable
/// single-arm sum-type destructure (the typechecker proved it's the
/// only variant) — newtype shapes bind the subject directly, nullary
/// constructors just drop it, single-binding uses an inline
/// `ref.cast` + `struct.get`, and multi-binding stashes the cast
/// subject in the reserved scratch and extracts each field. The MIR
/// `Ctor` bindings are the resolver's `binding_slots` (`u16::MAX`
/// sentinel for `_`), so every `local.set` matches byte-for-byte.
pub(crate) fn emit_mir_single_variant_match(
    func: &mut Function,
    subject: &Spanned<MirExpr>,
    arm: &MirMatchArm,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let MirPattern::Ctor {
        ctor: MirCtor::User(ctor_id),
        bindings,
        ..
    } = &arm.pattern
    else {
        return Ok(None);
    };
    let info = mir_user_variant_info(*ctor_id, ctx)?;
    const NO_SLOT: u32 = u16::MAX as u32;

    // Newtype: single-variant sum of a single primitive — bind the
    // subject directly, no cast / struct.get.
    if ctx.registry.newtype_underlying(&info.parent).is_some() && bindings.len() == 1 {
        let slot = bindings[0].0;
        if emit_mir_expr(func, subject, slots, ctx)?.is_none() {
            return Ok(None);
        }
        // ETAP-2 carrier-`i64`: an eligible carrier subject is a native
        // `i64`, but the unwrapped binding has the underlying `Int` type
        // (its slot is an `$AverInt` ref), so lift it back before the
        // `local.set`. Skip when the binding is discarded (`_`, NO_SLOT).
        if slot != NO_SLOT && ctx.registry.is_eligible_carrier(&info.parent) {
            super::emit_carrier_project_bridge(func, ctx)?;
        }
        if slot != NO_SLOT {
            func.instruction(&Instruction::LocalSet(slot));
        } else {
            func.instruction(&Instruction::Drop);
        }
        return emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx);
    }

    let variant_idx = info.type_idx;
    let cast_ty = wasm_encoder::HeapType::Concrete(variant_idx);

    if bindings.is_empty() {
        // Nullary — evaluate the subject for effects, drop, emit body.
        if emit_mir_expr(func, subject, slots, ctx)?.is_none() {
            return Ok(None);
        }
        func.instruction(&Instruction::Drop);
        return emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx);
    }

    if emit_mir_expr(func, subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::RefCastNonNull(cast_ty));

    if bindings.len() == 1 {
        // Single binding — the cast ref is on the stack; `struct.get`
        // field 0 and bind (or drop for `_`).
        let slot = bindings[0].0;
        func.instruction(&Instruction::StructGet {
            struct_type_index: variant_idx,
            field_index: 0,
        });
        if slot != NO_SLOT {
            func.instruction(&Instruction::LocalSet(slot));
        } else {
            func.instruction(&Instruction::Drop);
        }
        return emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx);
    }

    // Multi-binding — stash the cast subject, re-read + re-cast per
    // field. The scratch is `(ref null eq)`, so re-cast on each read.
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "multi-binding variant pattern needs subject_scratch but none was reserved".into(),
    ))?;
    func.instruction(&Instruction::LocalSet(scratch));
    for (i, slot) in bindings.iter().enumerate() {
        if slot.0 == NO_SLOT {
            continue;
        }
        func.instruction(&Instruction::LocalGet(scratch));
        func.instruction(&Instruction::RefCastNonNull(cast_ty));
        func.instruction(&Instruction::StructGet {
            struct_type_index: variant_idx,
            field_index: i as u32,
        });
        func.instruction(&Instruction::LocalSet(slot.0));
    }
    emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx)
}

/// Mirror of `emit_variant_dispatch` (emit.rs): stash the subject in
/// the reserved scratch, then a `ref.test` cascade over the arms.
pub(crate) fn emit_mir_variant_dispatch(
    func: &mut Function,
    m: &MirMatch,
    block_ty: wasm_encoder::BlockType,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    let scratch = slots.subject_scratch.ok_or(WasmGcError::Validation(
        "multi-arm variant match needs a subject scratch slot but none was reserved".into(),
    ))?;
    if emit_mir_expr(func, &m.subject, slots, ctx)?.is_none() {
        return Ok(None);
    }
    func.instruction(&Instruction::LocalSet(scratch));
    let result_raw = block_ty_is_raw_i64(block_ty);
    let subject_ty = aver_type_str_of(&m.subject);
    emit_mir_variant_arm_cascade(
        func,
        &m.arms,
        block_ty,
        scratch,
        &subject_ty,
        result_raw,
        slots,
        ctx,
    )
}

/// Mirror of `emit_variant_arm_cascade` (emit.rs): one arm left → the
/// default (no test); else `ref.test` the first arm's variant, emit its
/// body on match, recurse on the rest in the `else`.
#[allow(clippy::too_many_arguments)]
pub(crate) fn emit_mir_variant_arm_cascade(
    func: &mut Function,
    arms: &[MirMatchArm],
    block_ty: wasm_encoder::BlockType,
    subject_scratch: u32,
    subject_ty: &str,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    if arms.is_empty() {
        // Exhaustiveness already proven; reaching here means no arms —
        // emit `unreachable` so the validator treats it as polymorphic.
        func.instruction(&Instruction::Unreachable);
        return Ok(Some(()));
    }
    if arms.len() == 1 {
        if ctx.registry.cert_sum_layout {
            // The wall reads the scratch back before the final arm. Besides
            // pinning that the scratch local exists, this covers a pattern
            // whose every field is ignored and would otherwise not read it.
            func.instruction(&Instruction::LocalGet(subject_scratch));
            func.instruction(&Instruction::LocalSet(subject_scratch));
        }
        return emit_mir_arm_body(
            func,
            &arms[0],
            subject_scratch,
            subject_ty,
            result_raw,
            slots,
            ctx,
        );
    }
    let arm = &arms[0];
    match &arm.pattern {
        MirPattern::Ctor {
            ctor: MirCtor::User(ctor_id),
            ..
        } => {
            let info = mir_user_variant_info(*ctor_id, ctx)?;
            func.instruction(&Instruction::LocalGet(subject_scratch));
            func.instruction(&Instruction::RefTestNonNull(
                wasm_encoder::HeapType::Concrete(info.type_idx),
            ));
            func.instruction(&Instruction::If(block_ty));
            if emit_mir_arm_body(
                func,
                arm,
                subject_scratch,
                subject_ty,
                result_raw,
                slots,
                ctx,
            )?
            .is_none()
            {
                return Ok(None);
            }
            func.instruction(&Instruction::Else);
            if emit_mir_variant_arm_cascade(
                func,
                &arms[1..],
                block_ty,
                subject_scratch,
                subject_ty,
                result_raw,
                slots,
                ctx,
            )?
            .is_none()
            {
                return Ok(None);
            }
            func.instruction(&Instruction::End);
            Ok(Some(()))
        }
        // A catch-all closes the cascade; a named one captures the subject.
        MirPattern::Wildcard | MirPattern::Bind(..) => emit_mir_arm_body(
            func,
            arm,
            subject_scratch,
            subject_ty,
            result_raw,
            slots,
            ctx,
        ),
        other => unsupported(format!(
            "a `{other:?}` arm in a match on the sum type `{subject_ty}`"
        )),
    }
}

/// Mirror of `emit_arm_body` (emit.rs): extract a `Ctor` arm's fields
/// from the scratch-held subject (newtype binds the scratch directly),
/// then emit the body; a wildcard arm just emits its body.
#[allow(clippy::too_many_arguments)]
pub(crate) fn emit_mir_arm_body(
    func: &mut Function,
    arm: &MirMatchArm,
    subject_scratch: u32,
    subject_ty: &str,
    result_raw: bool,
    slots: &SlotTable,
    ctx: &EmitCtx<'_>,
) -> Result<Option<()>, WasmGcError> {
    if let MirPattern::Ctor {
        ctor: MirCtor::User(ctor_id),
        bindings,
        ..
    } = &arm.pattern
    {
        let info = mir_user_variant_info(*ctor_id, ctx)?;
        const NO_SLOT: u32 = u16::MAX as u32;
        if ctx.registry.newtype_underlying(&info.parent).is_some() && bindings.len() == 1 {
            let slot = bindings[0].0;
            if slot != NO_SLOT {
                func.instruction(&Instruction::LocalGet(subject_scratch));
                // ETAP-2 carrier-`i64`: the scratch holds the carrier's
                // native `i64`; the unwrapped binding's slot is the
                // underlying `$AverInt`, so lift before binding.
                if ctx.registry.is_eligible_carrier(&info.parent) {
                    super::emit_carrier_project_bridge(func, ctx)?;
                }
                func.instruction(&Instruction::LocalSet(slot));
            }
            return emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx);
        }
        for (i, slot) in bindings.iter().enumerate() {
            if slot.0 == NO_SLOT {
                continue;
            }
            func.instruction(&Instruction::LocalGet(subject_scratch));
            func.instruction(&Instruction::RefCastNonNull(
                wasm_encoder::HeapType::Concrete(info.type_idx),
            ));
            func.instruction(&Instruction::StructGet {
                struct_type_index: info.type_idx,
                field_index: i as u32,
            });
            func.instruction(&Instruction::LocalSet(slot.0));
        }
        return emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx);
    }
    // Wildcard / binder arm — a binder captures the subject, then the body.
    emit_bind_whole_subject(func, subject_scratch, arm, subject_ty, ctx)?;
    emit_mir_arm_body_value(func, &arm.body, result_raw, slots, ctx)
}
