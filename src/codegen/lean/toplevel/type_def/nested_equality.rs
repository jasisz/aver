//! Constructive equality for a sum containing List<Self>/Vector<Self>.
//!
//! Lean's BEq deriving handler uses an opaque comparison for this shape and
//! cannot derive LawfulBEq. Emit the structural comparison and prove its two
//! laws with the inductive's own nested recursor. Every declaration is checked
//! by Lean; neither an opaque decision procedure nor a new axiom is involved.

use super::{aver_name_to_lean, lean_ctor_name};
use crate::ast::{Type, TypeDef, TypeVariant};
use crate::codegen::CodegenContext;

fn is_self(ty: &Type, name: &str, ctx: &CodegenContext, scope: Option<&str>) -> bool {
    matches!(ty, Type::Named { .. })
        && crate::codegen::common::backend_named_type_key(ctx, ty)
            .and_then(|n| super::find_type_def_scoped(ctx, &n, scope))
            .is_some_and(|(td, owner)| {
                super::canonical_type_name(crate::codegen::common::type_def_name(td), owner)
                    == super::canonical_type_name(name, scope)
            })
}

pub(super) fn sequence_self(
    ty: &Type,
    name: &str,
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> bool {
    matches!(ty, Type::List(t) | Type::Vector(t) if is_self(t, name, ctx, scope))
}

pub(super) fn supported(td: &TypeDef, ctx: &CodegenContext, scope: Option<&str>) -> bool {
    let TypeDef::Sum { name, variants, .. } = td else {
        return false;
    };
    variants.iter().any(|v| {
        v.fields
            .iter()
            .any(|f| sequence_self(&crate::types::parse_type_str(f), name, ctx, scope))
    }) && super::equality::reflects_equality(&Type::named(name), ctx, scope)
}

pub(super) fn emit(
    name: &str,
    variants: &[TypeVariant],
    ctx: &CodegenContext,
    scope: Option<&str>,
) -> String {
    let n = aver_name_to_lean(name);
    let cmp = format!("{n}.__averEq");
    let list = format!("{n}.__averEqList");
    let mut out = format!(
        "private theorem {n}.__averArraySize (xs : Array {n}) : sizeOf xs = 1 + sizeOf xs.toList := by\n  cases xs\n  rfl\n\nmutual\ndef {cmp} (a b : {n}) : Bool :=\n  match a, b with\n"
    );
    for v in variants {
        let ctor = lean_ctor_name(&v.name);
        let args = |side: &str| {
            (0..v.fields.len())
                .map(|i| format!(" {side}{i}"))
                .collect::<String>()
        };
        let tests = v
            .fields
            .iter()
            .enumerate()
            .map(|(i, f)| {
                let ty = crate::types::parse_type_str(f);
                if is_self(&ty, name, ctx, scope) {
                    format!("{cmp} x{i} y{i}")
                } else if sequence_self(&ty, name, ctx, scope) {
                    if matches!(ty, Type::Vector(_)) {
                        format!("{list} x{i}.toList y{i}.toList")
                    } else {
                        format!("{list} x{i} y{i}")
                    }
                } else {
                    format!("(x{i} == y{i})")
                }
            })
            .collect::<Vec<_>>();
        let test = if tests.is_empty() {
            "true".to_string()
        } else {
            tests.join(" && ")
        };
        out.push_str(&format!(
            "  | .{ctor}{}, .{ctor}{} => {test}\n",
            args("x"),
            args("y")
        ));
    }
    if variants.len() > 1 {
        out.push_str("  | _, _ => false\n");
    }
    out.push_str(&format!("termination_by sizeOf a\ndef {list} (a b : List {n}) : Bool :=\n  match a, b with\n  | [], [] => true\n  | x :: xs, y :: ys => {cmp} x y && {list} xs ys\n  | _, _ => false\ntermination_by sizeOf a\nend\n\n"));
    // The nested recursor visits container declarations in first-field order.
    // Array introduces its mk case and then the List stored in its toList field.
    let mut containers = Vec::new();
    for field in variants.iter().flat_map(|v| &v.fields) {
        let ty = crate::types::parse_type_str(field);
        if sequence_self(&ty, name, ctx, scope) {
            if matches!(ty, Type::Vector(_)) && !containers.contains(&true) {
                containers.push(true);
            }
            if !containers.contains(&false) {
                containers.push(false);
            }
        }
    }
    let holes = " ?_".repeat(variants.len() + 2 + usize::from(containers.contains(&true)));
    let motives = |sound: bool| {
        containers
            .iter()
            .enumerate()
            .map(|(i, array)| {
                let ty = if *array { "Array" } else { "List" };
                let xs = if *array { "xs.toList" } else { "xs" };
                let ys = if *array { "ys.toList" } else { "ys" };
                let body = if sound {
                    format!("∀ (ys : {ty} {n}), {list} {xs} {ys} = true → xs = ys")
                } else {
                    format!("{list} {xs} {xs} = true")
                };
                format!("\n    (motive_{} := fun (xs : {ty} {n}) => {body})", i + 2)
            })
            .collect::<String>()
    };
    out.push_str(&format!("private theorem {n}.__averEqSelf (a : {n}) : {cmp} a a = true := by\n  refine {n}.rec (motive_1 := fun a => {cmp} a a = true){}{holes} a\n  all_goals intros; simp_all [{cmp}, {list}]\n\n", motives(false)));
    out.push_str(&format!("private theorem {n}.__averEqSound (a : {n}) : ∀ b, {cmp} a b = true → a = b := by\n  refine {n}.rec (motive_1 := fun a => ∀ b, {cmp} a b = true → a = b){}{holes} a\n", motives(true)));
    for v in variants {
        let fields = (0..v.fields.len())
            .map(|i| format!(" x{i}"))
            .collect::<String>();
        let ihs = v
            .fields
            .iter()
            .enumerate()
            .filter_map(|(i, f)| {
                let ty = crate::types::parse_type_str(f);
                (is_self(&ty, name, ctx, scope) || sequence_self(&ty, name, ctx, scope))
                    .then(|| format!(" ih{i}"))
            })
            .collect::<String>();
        out.push_str(&format!(
            "  · intro{fields}{ihs} b h\n    cases b <;> simp_all [{cmp}, Bool.and_eq_true]\n"
        ));
        out.push_str("    all_goals (repeat (cases ‹_ ∧ _›))\n    all_goals first | solve_by_elim | (repeat constructor) <;> solve_by_elim\n");
    }
    for array in containers {
        if array {
            out.push_str("  · intro xs ih ys h\n    cases ys with\n    | mk ys => exact congrArg Array.mk (ih ys h)\n");
        } else {
            out.push_str(&format!("  · intro ys h\n    cases ys <;> simp_all [{list}]\n  · intro x xs ihx ihxs ys h\n    cases ys <;> simp_all [{list}, Bool.and_eq_true]\n    all_goals (repeat (cases ‹_ ∧ _›))\n    all_goals first | solve_by_elim | (repeat constructor) <;> solve_by_elim\n"));
        }
    }
    out.push_str(&format!("\ninstance : BEq {n} := ⟨{cmp}⟩\ninstance : LawfulBEq {n} where\n  eq_of_beq := {n}.__averEqSound _ _\n  rfl := {n}.__averEqSelf _\ninstance : DecidableEq {n} := fun a b => decidable_of_iff ((a == b) = true) beq_iff_eq"));
    out.replace(
        "termination_by sizeOf a",
        &format!("termination_by sizeOf a\ndecreasing_by\n  all_goals simp_wf\n  all_goals (try simp only [{n}.__averArraySize])\n  all_goals omega"),
    )
}
