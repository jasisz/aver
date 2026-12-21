//! Finite enumeration inside a constructor case uses the field types in
//! that case's scope. Lean independently checks the exhaustive match.

use super::{Hyps, Renderer, Term};
use crate::ast::Type;
use crate::ir::hir::{BuiltinCtor, ResolvedCtor};
use crate::ir::proof_steps::{SplitCase, SplitCtor};

impl Renderer<'_> {
    pub(super) fn finite_case(
        &mut self,
        on: &Term,
        case: &SplitCase,
        hyps: &Hyps,
    ) -> Result<String, String> {
        let fields = match (&case.ctor, on.ty()) {
            (SplitCtor::Tuple, Some(Type::Tuple(fields))) => fields.clone(),
            (SplitCtor::Cons, Some(Type::List(elem))) => {
                vec![(**elem).clone(), Type::List(elem.clone())]
            }
            (
                SplitCtor::Ctor(ResolvedCtor::Builtin(BuiltinCtor::OptionSome)),
                Some(Type::Option(t)),
            ) => vec![(**t).clone()],
            (
                SplitCtor::Ctor(ResolvedCtor::Builtin(BuiltinCtor::ResultOk)),
                Some(Type::Result(t, _)),
            ) => vec![(**t).clone()],
            (
                SplitCtor::Ctor(ResolvedCtor::Builtin(BuiltinCtor::ResultErr)),
                Some(Type::Result(_, t)),
            ) => vec![(**t).clone()],
            (SplitCtor::Ctor(ctor), _) => self
                .script
                .decls
                .sums
                .iter()
                .flat_map(|sum| &sum.ctors)
                .find(|(c, _)| c == ctor)
                .map(|(_, fields)| fields.clone())
                .unwrap_or_default(),
            _ => Vec::new(),
        };
        let base = self.local_finite.len();
        let inputs = crate::codegen::proof_lower::ProofLowerInputs::from_ctx(self.ctx);
        self.local_finite
            .extend(case.binders.iter().zip(fields).filter_map(|(name, ty)| {
                Some((
                    name.clone(),
                    crate::codegen::proof_lower::finite_of(&inputs, &ty, None, 4)?,
                ))
            }));
        let result = self.proof(&case.proof, hyps);
        self.local_finite.truncate(base);
        result
    }
}
