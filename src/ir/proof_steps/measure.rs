//! What each claim of a [`Proof::Measure`] proves and may cite, read back
//! from the kernel, which alone decides those statements.
use super::read::{Reader, Sx, parse};
use super::{LawRef, MeasureClaim, Proof, Script, sexpr};
use crate::ast::Type;

/// For each claim of `script`'s measure induction, the statement its proof
/// must prove, then every claim as that proof may cite it.
pub(crate) fn statements(
    script: &Script,
    names: &dyn sexpr::Names,
) -> Result<Vec<(LawRef, Vec<LawRef>)>, String> {
    let Proof::Measure { claims } = &script.proof else {
        return Err("not a measure induction".into());
    };
    let texts = crate::proof_kernel::measure_hypotheses(&sexpr::script(script, names)?)?;
    // The reader knows the functions and types the claims are written with.
    let mut known = script.clone();
    for c in claims {
        known.laws.push(c.law.clone());
        known.laws.extend(c.entries.iter().map(|e| LawRef {
            lhs: e.clone(),
            rhs: e.clone(),
            ..c.law.clone()
        }));
    }
    texts
        .iter()
        .zip(claims)
        .map(|(of_claim, own)| {
            let [stated, others @ ..] = of_claim.as_slice() else {
                return Err("a measure claim has no statement".to_string());
            };
            let stated = read_law(&known, names, own, stated)?;
            let smaller = others
                .iter()
                .zip(claims)
                .map(|(text, c)| read_law(&known, names, c, text))
                .collect::<Result<_, _>>()?;
            Ok((stated, smaller))
        })
        .collect()
}

/// `(KEY ((GIVEN TYPE)…) (PREMISE) LHS RHS)`, for the claim `c`: its
/// givens have the types of `c`'s, and any after them is an Int.
fn read_law(
    script: &Script,
    names: &dyn sexpr::Names,
    c: &MeasureClaim,
    text: &str,
) -> Result<LawRef, String> {
    let bad = || "malformed claim of a measure induction".to_string();
    let Sx::List(xs) = parse(text)? else {
        return Err(bad());
    };
    let [Sx::Atom(key), Sx::List(gs), Sx::List(ps), lhs, rhs] = xs.as_slice() else {
        return Err(bad());
    };
    let reader = Reader::for_goal(script, names)?;
    let mut types = Vec::new();
    for (i, x) in gs.iter().enumerate() {
        let Sx::List(pair) = x else {
            return Err(bad());
        };
        let Some(Sx::Atom(n)) = pair.first() else {
            return Err(bad());
        };
        let ty = c.law.types.get(i).map_or(Type::Int, |(_, t)| t.clone());
        reader.declare_var(n, ty.clone());
        types.push((n.clone(), ty));
    }
    let [premise] = ps.as_slice() else {
        return Err(bad());
    };
    Ok(LawRef {
        key: key.clone(),
        ends: None,
        givens: types.iter().map(|(n, _)| n.clone()).collect(),
        premise: Some(reader.term(premise)?),
        refined: Vec::new(),
        lhs: reader.term(lhs)?,
        rhs: reader.term(rhs)?,
        types,
        fact: None,
    })
}
