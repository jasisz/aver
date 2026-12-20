//! Integration of the joint model with ordinary declarations and law reports.
use crate::ast::{FnDef, VerifyBlock, VerifyLaw};
use crate::codegen::{CodegenContext, DeclineKind, DeclinedClaim};
use crate::ir::FnId;
use crate::ir::proof_steps::{Proof, Script};

pub(super) fn namespace(s: &Script) -> String {
    let first = s.shrinks.iter().map(|h| h.fn_id.0).min().expect("group");
    format!("__aver_joint_{first}")
}

pub(super) fn function_name(ctx: &CodegenContext, id: FnId) -> String {
    let key = &ctx.symbol_table.fn_entry(id).key;
    let scope = key
        .scope_str()
        .map(super::syntax::aver_path_to_lean)
        .unwrap_or_else(|| super::lean_project_name(ctx));
    format!("_root_.{scope}.{}", super::aver_name_to_lean(&key.name))
}

pub(super) fn member_script(ctx: &CodegenContext, id: FnId) -> Option<&Script> {
    ctx.proof_ir
        .law_theorems
        .iter()
        .filter_map(|t| t.steps.as_ref())
        .find(|s| matches!(s.proof, Proof::Joint { .. }) && s.shrinks.iter().any(|h| h.fn_id == id))
}

fn scope_prefix(ctx: &CodegenContext, id: FnId) -> String {
    function_name(ctx, id)
        .rsplit_once('.')
        .unwrap()
        .0
        .to_string()
}

pub(super) fn publication_name(ctx: &CodegenContext, s: &Script) -> String {
    format!(
        "{}.{}.{}",
        scope_prefix(ctx, s.shrinks[0].fn_id),
        namespace(s),
        super::joint_export::name(&s.obligation.key)
    )
}

pub(super) fn equation_name(ctx: &CodegenContext, id: FnId) -> Option<String> {
    let s = member_script(ctx, id)?;
    let d = s.def(id)?;
    Some(format!(
        "{}.{}.{}",
        scope_prefix(ctx, id),
        namespace(s),
        super::joint_export::name(&format!("{}.equation", d.name))
    ))
}

fn claim(ctx: &CodegenContext, id: FnId, law: &str) -> String {
    let key = &ctx.symbol_table.fn_entry(id).key;
    match key.scope_str() {
        Some(scope) => format!("{scope}.{}.{law}", key.name),
        None => format!("{}.{law}", key.name),
    }
}

/// A refused group keeps ordinary opaque recursive declarations, so other
/// definitions can still refer to it. None of its laws gets proof credit.
pub(super) fn emit_component(comp: &[&FnDef], ctx: &CodegenContext) -> Option<Vec<String>> {
    let ids: Vec<_> = comp
        .iter()
        .filter_map(|fd| crate::codegen::common::fn_id_for_decl(ctx, fd))
        .collect();
    let script = ids.iter().find_map(|&id| member_script(ctx, id));
    let candidate = ctx.proof_ir.law_theorems.iter().find(|t| {
        ids.contains(&t.fn_id)
            && t.termination.is_some()
            && t.using.iter().flatten().any(|name| {
                ctx.proof_ir.law_theorems.iter().any(|c| {
                    ids.contains(&c.fn_id) && {
                        let key = &ctx.symbol_table.fn_entry(c.fn_id).key;
                        name == &claim(ctx, c.fn_id, &c.law_name)
                            || name == &format!("{}.{}", key.name, c.law_name)
                    }
                })
            })
    });
    if script.is_none() && candidate.is_none() {
        return None;
    }
    let result = match script {
        Some(s) => super::proof_steps::termination_support(s, ctx).map(|(code, _)| code),
        None => Err(candidate
            .and_then(|t| t.steps_refusal.clone())
            .unwrap_or_else(|| "joint group has no closed proof".into())),
    };
    let fallback = || {
        if comp.len() > 1 {
            super::toplevel::emit_mutual_group(comp, ctx)
        } else {
            let recursive = comp.iter().map(|fd| fd.name.clone()).collect();
            super::toplevel::emit_fn_def(comp[0], &recursive, ctx).unwrap_or_default()
        }
    };
    Some(match result {
        Ok(code) => vec![
            isolate_group(ctx, script.unwrap(), &code, &fallback()),
            String::new(),
        ],
        Err(reason) => {
            for t in ctx
                .proof_ir
                .law_theorems
                .iter()
                .filter(|t| ids.contains(&t.fn_id))
            {
                let claim = claim(ctx, t.fn_id, &t.law_name);
                ctx.declined_claims.borrow_mut().insert(
                    format!("law:{claim}"),
                    DeclinedClaim {
                        kind: DeclineKind::Law,
                        claim,
                        reason: reason.clone(),
                    },
                );
            }
            vec![
                format!(
                    "-- Joint group left open: {}\n{}",
                    reason.replace('\n', " "),
                    fallback()
                ),
                String::new(),
            ]
        }
    })
}

/// A failed definition must never be repaired with a proof hole. Elaborate the
/// whole construction synchronously and roll back all declarations on failure.
/// The fallback has no equations or publications; ordinary law isolation then
/// reports the missing publications as open. This elaborator proves nothing.
fn isolate_group(ctx: &CodegenContext, s: &Script, code: &str, fallback: &str) -> String {
    let command = format!("{}_attempt", namespace(s));
    let indent = |text: &str| text.lines().map(|l| format!("  {l}\n")).collect::<String>();
    let mut audited = Vec::new();
    for spec in &s.shrinks {
        audited.push(function_name(ctx, spec.fn_id));
        audited.extend(equation_name(ctx, spec.fn_id));
    }
    for t in &ctx.proof_ir.law_theorems {
        if let Some(publication) = &t.steps
            && matches!(publication.proof, Proof::Joint { .. })
            && publication.shrinks == s.shrinks
        {
            audited.push(publication_name(ctx, publication));
        }
    }
    let audited = audited
        .iter()
        .map(|n| format!("`{}", n.trim_start_matches("_root_.")))
        .collect::<Vec<_>>()
        .join(", ");
    format!(
        r#"open Lean Elab Command in
elab "{command}" "{{" commands:command* "}}" "otherwise" "{{" fallback:command* "}}" : command => do
  let saved ← get
  let failed ← try
    for cmd in commands do elabCommand cmd
    unless (← get).messages.hasErrors do
      for name in #[{audited}] do
        unless (← getEnv).contains name do
          throwError "joint model is missing a declaration: {{name}}"
        let axioms ← Lean.collectAxioms name
        unless axioms.all (fun ax => ax == `propext || ax == `Classical.choice || ax == `Quot.sound) do
          throwError "joint model contains an unproved obligation: {{name}} uses {{axioms}}"
    pure (← get).messages.hasErrors
  catch e =>
    logError e.toMessageData
    pure true
  if failed then
    let messages := (← get).messages.toList
    set saved
    logInfo "Joint group left open: Lean refused the guarded model or one of its obligations"
    for message in messages do
      if message.severity == .error then logInfo message.data
    for cmd in fallback do elabCommand cmd

set_option Elab.async false in
{command} {{
{body}}} otherwise {{
{fallback}}}
"#,
        body = indent(code),
        fallback = indent(fallback)
    )
}

pub(super) fn refusal(ctx: &CodegenContext, vb: &VerifyBlock, law: &VerifyLaw) -> Option<String> {
    let id = ctx.law_target_fn_id(&vb.fn_name)?;
    ctx.declined_claims
        .borrow()
        .get(&format!("law:{}", claim(ctx, id, &law.name)))
        .map(|d| d.reason.clone())
}

/// Rollback leaves every law owned by a group member open, even a reflexive
/// law that could otherwise close over the opaque fallback. The requirement
/// sits inside ordinary theorem isolation and is checked by the usual audit.
pub(super) fn require_model(ctx: &CodegenContext, vb: &VerifyBlock, code: String) -> String {
    let Some(equation) = ctx
        .law_target_fn_id(&vb.fn_name)
        .and_then(|id| equation_name(ctx, id))
    else {
        return code;
    };
    let mut in_header = false;
    let mut lines = Vec::new();
    for line in code.lines() {
        in_header |= line.starts_with("theorem ");
        if in_header && let Some((header, body)) = line.split_once(":= by") {
            lines.push(format!(
                "{header}:= by\n  have __aver_joint_available := {equation}"
            ));
            if !body.trim().is_empty() {
                lines.push(format!("  {}", body.trim_start()));
            }
            in_header = false;
        } else {
            lines.push(line.to_string());
            if line.contains(":=") {
                in_header = false;
            }
        }
    }
    let mut guarded = lines.join("\n");
    if code.ends_with('\n') {
        guarded.push('\n');
    }
    guarded
}

/// The closed script of a law stated by what the kernel derived: a joint
/// law, any `shrinks` law, whose own sides are the parser's placeholder, or
/// a law proved by a measure, perhaps with laws that cite it.
pub(super) fn law_script<'a>(
    ctx: &'a CodegenContext,
    vb: &VerifyBlock,
    law: &VerifyLaw,
) -> Option<&'a Script> {
    let id = ctx.law_target_fn_id(&vb.fn_name)?;
    ctx.proof_ir
        .law_theorems
        .iter()
        .find(|t| t.fn_id == id && t.law_name == law.name)?
        .steps
        .as_ref()
        .filter(|s| {
            matches!(s.proof, Proof::Joint { .. } | Proof::Measure { .. })
                || s.obligation.ends.is_some()
        })
}

pub(super) fn proof_body(proof: &super::proof_steps::Rendered, label: &str) -> String {
    super::proof_steps::lead_portfolio(
        proof,
        &[],
        label,
        super::tactic_ir::Tactic::Leaf("fail \"joint publication is unavailable\"".into()),
    )
    .render_body()
    .join("\n")
}

/// `shrinks` has a derived call-site condition, not the parser's Unit
/// placeholder. State that condition with the ordinary expression renderer.
pub(super) fn ends_law(ctx: &CodegenContext, vb: &VerifyBlock, law: &VerifyLaw) -> Option<String> {
    let s = law_script(ctx, vb, law)?;
    s.obligation.ends?;
    let ob = &s.obligation;
    let name = format!(
        "{}_law_{}",
        super::aver_name_to_lean(&vb.fn_name),
        super::aver_name_to_lean(&law.name)
    );
    let params = ob
        .types
        .iter()
        .map(|(n, t)| {
            format!(
                "({} : {})",
                super::aver_name_to_lean(n),
                super::types::type_to_lean(t)
            )
        })
        .collect::<Vec<_>>()
        .join(" ");
    let prop = super::proof_steps::joint_statement(s, ctx);
    let intro = ob
        .givens
        .iter()
        .map(|n| super::aver_name_to_lean(n))
        .collect::<Vec<_>>()
        .join(" ");
    let guard = if ob.premise.is_some() { " h_when" } else { "" };
    // Even an unsupported proof must keep the real termination statement.
    // Falling through to the parser's Unit placeholder could credit () = ().
    let proof = match super::proof_steps::render(s, ctx) {
        Ok(proof) => proof_body(&proof, &ob.key),
        Err(reason) => format!(
            "  fail {:?}",
            format!("Lean proof rendering failed: {reason}")
        ),
    };
    Some(format!(
        "{}{} universal {}\ntheorem {name} : ∀ {params}, {prop} := by\n  intro {intro}{guard}\n{proof}\n",
        super::LAW_CLASS_MARKER_PREFIX,
        name,
        ob.key
    ))
}
