//! Shared source semantics for law explanations. Explanations are obligations,
//! never guards: every sample checks them under only the original `when`.

use crate::ast::{Expr, Literal, Spanned, TopLevel, VerifyBlock, VerifyKind};

/// Materialize explanation samples through the same expansion used by hostile
/// verification. Keeping the synthetic law template also lets hostile mode
/// regenerate the checks at new values, rather than retaining declared samples.
pub fn sample_blocks(block: &VerifyBlock) -> Vec<VerifyBlock> {
    let VerifyKind::Law(law) = &block.kind else {
        return Vec::new();
    };
    law.because
        .iter()
        .enumerate()
        .map(|(index, reason)| {
            let mut result = block.clone();
            result.line = reason.line;
            result.case_ids = block
                .case_ids
                .iter()
                .map(|id| {
                    id.map(|mut id| {
                        id.explanation_index = Some(index);
                        id
                    })
                })
                .collect();
            result.case_spans = block
                .cases
                .iter()
                .map(|_| crate::ast::SourceSpan {
                    line: reason.line,
                    col: 5,
                    end_line: reason.line,
                    end_col: 12,
                })
                .collect();
            let mut explanation = (**law).clone();
            explanation.name = format!("{}.because{}", law.name, index + 1);
            explanation.lhs = reason.clone();
            explanation.rhs = Spanned::bare(Expr::Literal(Literal::Bool(true)));
            explanation.because.clear();
            explanation.using = None;
            let samples = super::expand::expand_law_cases(
                &explanation,
                super::expand::ExpansionMode::Declared,
            );
            result.cases = samples
                .iter()
                .map(|s| (s.lhs.clone(), s.rhs.clone()))
                .collect();
            result.case_givens = samples.iter().map(|s| s.bindings.clone()).collect();
            explanation.sample_guards = samples.into_iter().filter_map(|s| s.guard).collect();
            result.kind = VerifyKind::Law(Box::new(explanation));
            result
        })
        .collect()
}

/// The laws `items` states itself, keyed `fn.law`.
fn own_laws(items: &[TopLevel]) -> impl Iterator<Item = (String, &VerifyBlock)> {
    items.iter().filter_map(|item| {
        let TopLevel::Verify(block) = item else {
            return None;
        };
        let block: &crate::ast::VerifyBlock = block;
        let VerifyKind::Law(law) = &block.kind else {
            return None;
        };
        Some((format!("{}.{}", block.fn_name, law.name), block))
    })
}

/// Every law a `using` clause of `items` may name: the module's own laws as
/// `fn.law`, and the laws of the loaded modules on their exposed subjects as
/// `Module.fn.law`. One lookup shared by the `using` check and by the loop
/// generator, which cites a program's law by this name and has to refuse a
/// program that does not state it before the generated module is checked.
pub fn available_laws<'a>(
    items: &[TopLevel],
    loaded: impl IntoIterator<Item = &'a crate::source::LoadedModule>,
) -> std::collections::BTreeSet<String> {
    let mut available: std::collections::BTreeSet<String> =
        own_laws(items).map(|(name, _)| name).collect();
    for module in loaded {
        for block in crate::codegen::collect_verify_laws(&module.items) {
            if let VerifyKind::Law(law) = &block.kind {
                available.insert(format!(
                    "{}.{}.{}",
                    module.dep_name, block.fn_name, law.name
                ));
            }
        }
    }
    available
}

/// Explicit dependency names are source identities, not Lean declaration text.
/// Imported laws follow the existing exposed-subject visibility rule.
pub fn dependency_errors<'a>(
    items: &[TopLevel],
    loaded: impl IntoIterator<Item = &'a crate::source::LoadedModule>,
) -> Vec<(usize, String)> {
    use std::collections::{BTreeMap, BTreeSet};
    let laws: BTreeMap<String, &VerifyBlock> = own_laws(items).collect();
    let available = available_laws(items, loaded);
    let functions: Vec<_> = items
        .iter()
        .filter_map(|item| match item {
            TopLevel::FnDef(fd) => Some(fd),
            _ => None,
        })
        .collect();
    let components =
        crate::call_graph::ordered_fn_components(&functions, &std::collections::HashSet::new());
    // A shrinks citation of a same-component result requests joint checking.
    // Only edges within that selected set are deferred; external cycles remain errors.
    let mut joint_groups = Vec::<BTreeSet<String>>::new();
    for (key, block) in &laws {
        let VerifyKind::Law(law) = &block.kind else {
            continue;
        };
        if law.shrinks.is_none() {
            continue;
        }
        let Some(component) = components
            .iter()
            .find(|g| g.iter().any(|f| f.name == block.fn_name))
        else {
            continue;
        };
        let own = |key: &str| {
            laws.get(key)
                .is_some_and(|b| component.iter().any(|f| f.name == b.fn_name))
        };
        if !law.using.iter().flatten().any(|k| own(k)) {
            continue;
        }
        let mut selected: BTreeSet<String> = laws
            .iter()
            .filter(|(k, b)| own(k) && matches!(&b.kind, VerifyKind::Law(l) if l.shrinks.is_some()))
            .map(|(k, _)| k.clone())
            .collect();
        let mut pending = vec![key.clone()];
        let mut visited = BTreeSet::new();
        while let Some(k) = pending.pop() {
            if !visited.insert(k.clone()) {
                continue;
            }
            if let Some(b) = laws.get(&k)
                && let VerifyKind::Law(l) = &b.kind
            {
                for dep in l.using.iter().flatten().filter(|k| own(k)) {
                    selected.insert(dep.clone());
                    pending.push(dep.clone());
                }
            }
        }
        joint_groups.push(selected);
    }
    // Laws whose `using` lines name each other are proved together, by
    // induction on the measures the `shrinks` laws of their functions state.
    let ends = |f: &str| {
        laws.values()
            .any(|b| b.fn_name == f && matches!(&b.kind, VerifyKind::Law(l) if l.shrinks.is_some()))
    };
    let cited = |key: &str| -> BTreeSet<String> {
        let mut seen = BTreeSet::new();
        let mut pending = vec![key.to_string()];
        while let Some(k) = pending.pop() {
            if let Some(VerifyKind::Law(l)) = laws.get(&k).map(|b| &b.kind) {
                for dep in l.using.iter().flatten() {
                    if seen.insert(dep.clone()) {
                        pending.push(dep.clone());
                    }
                }
            }
        }
        seen
    };
    for key in laws.keys() {
        let together: BTreeSet<String> = cited(key)
            .into_iter()
            .filter(|k| cited(k).contains(key))
            .collect();
        let by_measure = together.len() > 1
            && together.iter().all(|k| {
                laws.get(k).is_some_and(|b| {
                    ends(&b.fn_name) && matches!(&b.kind, VerifyKind::Law(l) if l.shrinks.is_none())
                })
            });
        if by_measure && !joint_groups.contains(&together) {
            joint_groups.push(together);
        }
    }
    let same_joint = |a: &str, b: &str| joint_groups.iter().any(|g| g.contains(a) && g.contains(b));
    let mut errors = Vec::new();
    for (name, block) in &laws {
        let VerifyKind::Law(law) = &block.kind else {
            unreachable!()
        };
        for dependency in law.using.iter().flatten() {
            if crate::ir::proof_steps::facts::is_fact_name(dependency) {
                if crate::ir::proof_steps::facts::named(dependency).is_none() {
                    errors.push((
                        block.line,
                        format!(
                            "Law '{name}' uses '{dependency}', which is not a builtin fact; names starting with 'List.' are reserved for builtin facts"
                        ),
                    ));
                }
                continue;
            }
            if !available.contains(dependency) {
                errors.push((
                    block.line,
                    format!("Law '{name}' uses unknown or unexposed law '{dependency}'"),
                ));
            }
            if law.shrinks.is_some()
                && !same_joint(name, dependency)
                && let Some(target) = laws.get(dependency)
                && components.iter().any(|group| {
                    group.iter().any(|fd| fd.name == block.fn_name)
                        && group.iter().any(|fd| fd.name == target.fn_name)
                })
            {
                errors.push((block.line, format!(
                    "Termination law '{name}' cannot cite '{dependency}' from the same recursive component"
                )));
            }
            if same_joint(name, dependency) {
                continue;
            }
            let mut pending = vec![dependency.as_str()];
            let mut seen = BTreeSet::new();
            while let Some(next) = pending.pop() {
                if next == name || same_joint(name, next) {
                    errors.push((
                        block.line,
                        format!(
                            "Law '{name}' has a cyclic 'using' dependency through '{dependency}'"
                        ),
                    ));
                    break;
                }
                if seen.insert(next)
                    && let Some(target) = laws.get(next)
                    && let VerifyKind::Law(other) = &target.kind
                {
                    pending.extend(other.using.iter().flatten().map(String::as_str));
                }
            }
        }
    }
    errors
}
