use super::*;

impl TypeChecker {
    /// Oracle signature for `method`, re-stamped into the active `TypeId`
    /// space. The static classification table builds types from bare
    /// source names (`Type::Named { id: None, .. }`), while builtin
    /// signatures crossing stdlib-owned nominals are canonicalized after
    /// the embedded modules load (`canonicalize_source_typed_builtin_sigs`).
    /// Oracle signatures derived from the same table must go through the
    /// same canonicalization, or a user stub typed against the resolved
    /// nominal `Bytes` fails to match the raw-named oracle type.
    fn canonical_oracle_signature(&self, method: &str) -> Option<Type> {
        super::effect_classification::oracle_signature_with_registry(&self.capabilities, method)
            .map(|sig| self.canonicalize_named(sig))
    }

    /// Verify-time callable shape for an operation-shaped `given`.
    /// Effectful operations use their Oracle signature; pure provider
    /// operations are deterministic seams and therefore use their contract
    /// signature unchanged.
    fn verify_given_stub_signature(&self, method: &str) -> Option<Type> {
        if let Some(operation) = self.capabilities.operation(method)
            && !operation.is_effectful()
        {
            return Some(self.canonicalize_named(Type::Fn(
                operation.params.iter().map(|(_, ty)| ty.clone()).collect(),
                Box::new(operation.return_type.clone()),
                vec![],
            )));
        }
        self.canonical_oracle_signature(method)
    }

    fn verify_given_targets_operation(&self, method: &str) -> bool {
        self.capabilities.operation(method).is_some() || self.classify_effect(method).is_some()
    }

    /// Syntactic operation-reference shape accepted after `given name:`.
    /// Keeping this independent from registry resolution lets checking reject
    /// a typo/short name instead of reinterpreting it as a user-defined type.
    fn verify_given_is_operation_reference(method: &str) -> bool {
        let Some((module_path, operation)) = method.rsplit_once('.') else {
            return false;
        };
        !module_path.is_empty()
            && module_path
                .split('.')
                .all(|part| part.chars().next().is_some_and(|c| c.is_uppercase()))
            && operation.chars().next().is_some_and(|c| c.is_lowercase())
    }

    fn classify_effect(
        &self,
        method: &str,
    ) -> Option<super::effect_classification::RegisteredEffectClassification> {
        super::effect_classification::classify_with_registry(&self.capabilities, method)
    }

    fn effect_is_classified(&self, method: &str) -> bool {
        self.classify_effect(method).is_some()
    }

    fn with_verify_law_givens<T>(
        &mut self,
        givens: &[crate::ast::VerifyGiven],
        line: usize,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let prev_locals = self.locals.clone();
        for given in givens {
            // An operation-shaped annotation is not a type. Bind its callable
            // verify shape: exact contract signature for a pure provider
            // operation, Oracle signature for a classified effect.
            if self.verify_given_targets_operation(&given.type_name) {
                if let Some(sig) = self.verify_given_stub_signature(&given.type_name) {
                    self.locals.insert(given.name.clone(), sig);
                }
                // Output-only operations are rejected once for the whole
                // block by the validation below. They have no local value.
                continue;
            }
            if Self::verify_given_is_operation_reference(&given.type_name) {
                // The block-level validation reports the unresolved canonical
                // name once. Invalid recovery prevents a second misleading
                // "named value is not callable" error when a law uses its
                // alias in the assertion.
                self.locals.insert(given.name.clone(), Type::Invalid);
                continue;
            }
            match parse_type_str_strict(&given.type_name) {
                Ok(ty) => {
                    let ty = self.canonicalize_named(ty);
                    let ctx = format!("Verify law given '{}'", given.name);
                    self.report_ambiguous_named(&ty, line, &ctx);
                    self.require_ordered_map_keys_in(&ty, line, Some(&ctx));
                    self.locals.insert(given.name.clone(), ty);
                }
                Err(unknown) => {
                    self.error(format!(
                        "Unknown type '{}' in verify law given '{}'",
                        unknown, given.name
                    ));
                }
            }
        }
        let out = f(self);
        self.locals = prev_locals;
        out
    }

    /// Type a termination law in the scope it actually quantifies: the
    /// target function's parameters. `given` clauses on such a law are only
    /// finite runtime samples and never introduce proof variables.
    fn with_verify_shrinks_params<T>(
        &mut self,
        fd: &crate::ast::FnDef,
        line: usize,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let prev_locals = self.locals.clone();
        for (name, source_ty) in &fd.params {
            match parse_type_str_strict(source_ty) {
                Ok(ty) => {
                    let ty = self.canonicalize_named(ty);
                    let context = format!("Termination parameter '{name}'");
                    self.report_ambiguous_named(&ty, line, &context);
                    self.locals.insert(name.clone(), ty);
                }
                Err(unknown) => self.error_at_line(
                    line,
                    format!("Unknown type '{unknown}' on termination parameter '{name}'"),
                ),
            }
        }
        let out = f(self);
        self.locals = prev_locals;
        out
    }

    /// Declared type per `given` of a law, for the samples the parser
    /// substituted into the expanded cases. Operation-shaped annotations
    /// (`Random.int`) are not types and are left out — their samples are
    /// stub functions, checked against the callable shape elsewhere.
    ///
    /// A given whose own domain contradicts its annotation is reported
    /// here, at the sample, and then left out: pinning would stamp the
    /// expanded cases with a type the sample does not have, and the stamp
    /// is what every later consumer of the checked AST reads.
    fn law_given_declared_types(
        &mut self,
        givens: &[crate::ast::VerifyGiven],
    ) -> std::collections::HashMap<String, Type> {
        let mut out = std::collections::HashMap::new();
        for given in givens {
            if self.verify_given_targets_operation(&given.type_name)
                || Self::verify_given_is_operation_reference(&given.type_name)
            {
                continue;
            }
            let Ok(declared) = parse_type_str_strict(&given.type_name) else {
                continue;
            };
            let declared = self.canonicalize_named(declared);
            if !self.law_given_domain_has_declared_type(given, &declared) {
                continue;
            }
            out.insert(given.name.clone(), declared);
        }
        out
    }

    /// Whether every explicit sample of a plain-type law `given` has the
    /// type the given declares, reporting each sample that does not.
    ///
    /// The annotation is what pins a sample like `[]`, so it has to be
    /// true of the sample before it is used as a pin. Nothing else checks
    /// it: a law whose consumers are polymorphic end to end
    /// (`List.len(List.reverse(xs))`) never rejects a `List<String>`
    /// sample under a `List<Int>` given, so the contradiction has to be
    /// caught where it is written — once per sample, whatever the law
    /// does with it.
    fn law_given_domain_has_declared_type(
        &mut self,
        given: &crate::ast::VerifyGiven,
        declared: &Type,
    ) -> bool {
        let crate::ast::VerifyGivenDomain::Explicit(values) = &given.domain else {
            return true;
        };
        // Resource-typed domains are rejected wholesale above, with a
        // message of their own; do not say it twice.
        let already_reported = self.type_contains_capability_resource(declared);
        let mut matches = true;
        for value in values {
            let mark = self.error_mark();
            let actual = self.infer_type_with_expected(value, Some(declared));
            // A literal checked against an expected type reports the
            // element that contradicts it and still comes back stamped
            // with the expectation, so a raised diagnostic is as much a
            // mismatch as an incompatible result — and a more precise
            // one, at the element rather than at the sample.
            let described = self.errors.len() > mark;
            if !described && self.compatible(&actual, declared) {
                continue;
            }
            matches = false;
            if already_reported {
                self.discard_errors_since(mark);
                continue;
            }
            if described {
                continue;
            }
            let (want, got) = self.describe_type_pair(declared, &actual);
            self.error_at_line(
                value.line,
                format!(
                    "Verify law given '{}: {}' expects {}, got {}",
                    given.name, given.type_name, want, got
                ),
            );
        }
        matches
    }

    /// Pin every substituted `given` sample of one expanded law case to
    /// the type its `given` declares.
    ///
    /// The parser expands a law's cartesian product by substituting each
    /// sample expression for the given's identifier, and a sample like
    /// `[]` carries no element type of its own: inferred bottom-up it is
    /// `List<T>`, so `List.reverse(xs)` in the law body comes out
    /// `List<T>` and a call wanting `List<Int>` is rejected even though
    /// the given says `xs: List<Int>`. The annotation is the pin. The
    /// template and the expanded case have the same shape — the case is
    /// the template with identifiers replaced — so walking the two in
    /// lockstep locates each sample exactly, without guessing from the
    /// case alone which `[]` came from a given.
    ///
    /// This pass only stamps. A given only reaches it once its whole
    /// domain has been checked against the annotation
    /// (`law_given_domain_has_declared_type`), so the pin is never the
    /// only witness of a contradicting sample: what it could still raise
    /// is a repeat of that report, or of a diagnostic inference proper
    /// raises over the same case right after. Both are dropped here and
    /// reported there.
    fn pin_law_case_samples(
        &mut self,
        template: &Spanned<Expr>,
        case: &Spanned<Expr>,
        declared: &std::collections::HashMap<String, Type>,
    ) {
        if let Expr::Ident(name) = &template.node {
            // An identifier still standing in the case was not
            // substituted — a match arm rebound the name, so the given's
            // type does not describe it.
            if matches!(&case.node, Expr::Ident(same) if same == name) {
                return;
            }
            if let Some(ty) = declared.get(name).cloned() {
                let mark = self.error_mark();
                self.infer_type_with_expected(case, Some(&ty));
                self.discard_errors_since(mark);
            }
            return;
        }

        match (&template.node, &case.node) {
            (Expr::Attr(t, _), Expr::Attr(c, _))
            | (Expr::Neg(t), Expr::Neg(c))
            | (Expr::ErrorProp(t), Expr::ErrorProp(c))
            | (Expr::Constructor(_, Some(t)), Expr::Constructor(_, Some(c))) => {
                self.pin_law_case_samples(t, c, declared)
            }
            (Expr::BinOp(_, tl, tr), Expr::BinOp(_, cl, cr)) => {
                self.pin_law_case_samples(tl, cl, declared);
                self.pin_law_case_samples(tr, cr, declared);
            }
            (Expr::FnCall(t_callee, t_args), Expr::FnCall(c_callee, c_args)) => {
                self.pin_law_case_samples(t_callee, c_callee, declared);
                self.pin_law_case_sample_pairs(t_args, c_args, declared);
            }
            (Expr::List(t), Expr::List(c))
            | (Expr::Tuple(t), Expr::Tuple(c))
            | (Expr::IndependentProduct(t, _), Expr::IndependentProduct(c, _)) => {
                self.pin_law_case_sample_pairs(t, c, declared)
            }
            (Expr::MapLiteral(t), Expr::MapLiteral(c)) => {
                for ((t_key, t_val), (c_key, c_val)) in t.iter().zip(c.iter()) {
                    self.pin_law_case_samples(t_key, c_key, declared);
                    self.pin_law_case_samples(t_val, c_val, declared);
                }
            }
            (
                Expr::RecordCreate { fields: t, .. },
                Expr::RecordCreate {
                    fields: c_fields, ..
                },
            ) => {
                for ((_, t_val), (_, c_val)) in t.iter().zip(c_fields.iter()) {
                    self.pin_law_case_samples(t_val, c_val, declared);
                }
            }
            (
                Expr::RecordUpdate {
                    base: t_base,
                    updates: t_updates,
                    ..
                },
                Expr::RecordUpdate {
                    base: c_base,
                    updates: c_updates,
                    ..
                },
            ) => {
                self.pin_law_case_samples(t_base, c_base, declared);
                for ((_, t_val), (_, c_val)) in t_updates.iter().zip(c_updates.iter()) {
                    self.pin_law_case_samples(t_val, c_val, declared);
                }
            }
            (
                Expr::Match {
                    subject: t_subject,
                    arms: t_arms,
                },
                Expr::Match {
                    subject: c_subject,
                    arms: c_arms,
                },
            ) => {
                self.pin_law_case_samples(t_subject, c_subject, declared);
                for (t_arm, c_arm) in t_arms.iter().zip(c_arms.iter()) {
                    self.pin_law_case_samples(&t_arm.body, &c_arm.body, declared);
                }
            }
            (Expr::InterpolatedStr(t), Expr::InterpolatedStr(c)) => {
                for (t_part, c_part) in t.iter().zip(c.iter()) {
                    if let (
                        crate::ast::StrPart::Parsed(t_expr),
                        crate::ast::StrPart::Parsed(c_expr),
                    ) = (t_part, c_part)
                    {
                        self.pin_law_case_samples(t_expr, c_expr, declared);
                    }
                }
            }
            _ => {}
        }
    }

    /// [`Self::pin_law_case_samples`] over two positionally matched
    /// operand lists — a call's arguments, a list or tuple's elements.
    fn pin_law_case_sample_pairs(
        &mut self,
        template: &[Spanned<Expr>],
        case: &[Spanned<Expr>],
        declared: &std::collections::HashMap<String, Type>,
    ) {
        for (t, c) in template.iter().zip(case.iter()) {
            self.pin_law_case_samples(t, c, declared);
        }
    }

    fn verify_case_calls_target(expr: &Spanned<Expr>, fn_name: &str) -> bool {
        match &expr.node {
            Expr::FnCall(callee, args) => {
                Self::callee_is_verify_target(&callee.node, fn_name)
                    || Self::verify_case_calls_target(callee, fn_name)
                    || args
                        .iter()
                        .any(|arg| Self::verify_case_calls_target(arg, fn_name))
            }
            Expr::BinOp(_, left_expr, right_expr) => {
                Self::verify_case_calls_target(left_expr, fn_name)
                    || Self::verify_case_calls_target(right_expr, fn_name)
            }
            Expr::Neg(inner) => Self::verify_case_calls_target(inner, fn_name),
            Expr::Match { subject, arms, .. } => {
                Self::verify_case_calls_target(subject, fn_name)
                    || arms
                        .iter()
                        .any(|arm| Self::verify_case_calls_target(&arm.body, fn_name))
            }
            Expr::Constructor(_, Some(inner)) => Self::verify_case_calls_target(inner, fn_name),
            Expr::ErrorProp(inner) => Self::verify_case_calls_target(inner, fn_name),
            Expr::List(elems) => elems
                .iter()
                .any(|elem| Self::verify_case_calls_target(elem, fn_name)),
            Expr::Tuple(items) | Expr::IndependentProduct(items, _) => items
                .iter()
                .any(|item| Self::verify_case_calls_target(item, fn_name)),
            Expr::MapLiteral(entries) => entries.iter().any(|(k, v)| {
                Self::verify_case_calls_target(k, fn_name)
                    || Self::verify_case_calls_target(v, fn_name)
            }),
            Expr::Attr(obj, _) => Self::verify_case_calls_target(obj, fn_name),
            Expr::RecordCreate { fields, .. } => fields
                .iter()
                .any(|(_, expr)| Self::verify_case_calls_target(expr, fn_name)),
            Expr::RecordUpdate { base, updates, .. } => {
                Self::verify_case_calls_target(base, fn_name)
                    || updates
                        .iter()
                        .any(|(_, expr)| Self::verify_case_calls_target(expr, fn_name))
            }
            Expr::TailCall(boxed) => {
                boxed.target == fn_name
                    || boxed
                        .args
                        .iter()
                        .any(|arg| Self::verify_case_calls_target(arg, fn_name))
            }
            Expr::Literal(_)
            | Expr::Ident(_)
            | Expr::InterpolatedStr(_)
            | Expr::Resolved { .. }
            | Expr::Constructor(_, None) => false,
        }
    }

    fn callee_is_verify_target(callee: &Expr, fn_name: &str) -> bool {
        matches!(callee, Expr::Ident(name) if name == fn_name)
    }

    pub(super) fn check_fn(&mut self, f: &FnDef) {
        self.current_fn_line = Some(f.line);
        self.current_fn_generated = f.name.starts_with("__");
        // Start with globals and overlay parameter bindings.
        self.locals = self.globals.clone();
        if let Some(sig) = self.find_fn_sig(&f.name).cloned() {
            for ((param_name, _), param_type) in f.params.iter().zip(sig.params.iter()) {
                self.locals.insert(param_name.clone(), param_type.clone());
            }

            let declared_ret = sig.ret.clone();
            let declared_effects = sig.effects.clone();
            self.current_fn_effectful = !declared_effects.is_empty();

            self.current_fn_ret = Some(declared_ret.clone());

            // Clear unused-binding tracking for this function.
            self.used_names.clear();
            self.fn_bindings.clear();

            let errors_before = self.errors.len();
            self.settled_bindings = self.settled_binding_types(f, &declared_effects);
            let last_type = self.check_stmts(f.body.stmts(), &f.name, &declared_effects);
            self.settled_bindings.clear();
            if self.errors.len() == errors_before && !self.current_fn_generated {
                self.report_unsettled_bindings(f.body.stmts(), &f.name);
            }
            if !self.compatible(&last_type, &declared_ret) {
                // Find line of the last expression in body for secondary span.
                let body_last_line = f.body.stmts().last().map(|stmt| match stmt {
                    Stmt::Expr(e) => e.line,
                    Stmt::Binding(_, _, e) => e.line,
                });
                let secondary = body_last_line.map(|line| TypeErrorSpan {
                    line,
                    col: 0,
                    label: format!("returns {}", last_type.display()),
                });
                let (got, want) = self.describe_type_pair(&last_type, &declared_ret);
                self.errors.push(TypeError {
                    message: format!(
                        "Function '{}': body returns {} but declared return type is {}",
                        f.name, got, want
                    ),
                    line: f.line,
                    col: 0,
                    origin: None,
                    secondary,
                });
            }

            // Detect unused bindings (skip names starting with '_').
            for (binding_name, binding_line) in &self.fn_bindings {
                if !binding_name.starts_with('_') && !self.used_names.contains(binding_name) {
                    self.unused_warnings.push((
                        binding_name.clone(),
                        f.name.clone(),
                        *binding_line,
                    ));
                }
            }

            self.current_fn_ret = None;
            self.current_fn_line = None;
        }
        self.current_fn_generated = false;
        self.current_fn_effectful = false;
    }

    /// A `match` outside every fn has no frame for the names its patterns
    /// bind, and no backend lowers one there: the VM failed with an
    /// internal error, compiled Rust and wasm-gc with a backend gap. The
    /// value belongs in a fn, bound by calling it.
    fn reject_module_level_match(&mut self, expr: &Spanned<Expr>) {
        let mut line = None;
        crate::call_graph::walk_spanned(expr, &mut |e| {
            if line.is_none() && matches!(e.node, Expr::Match { .. }) {
                line = Some(if e.line > 0 { e.line } else { expr.line });
            }
        });
        if let Some(line) = line {
            self.error_at_line(
                line,
                "`match` is not allowed outside a fn: move it into a fn and bind its result, \
                 `x = f()`"
                    .to_string(),
            );
        }
    }

    pub(super) fn check_top_level_stmts(&mut self, items: &[TopLevel]) {
        self.locals.clear();
        let no_effects: Vec<String> = vec![];
        for item in items {
            if let TopLevel::Stmt(stmt) = item {
                match stmt {
                    Stmt::Binding(name, type_ann, expr) => {
                        if self.locals.contains_key(name) {
                            self.error(format!("'{}' is already defined", name));
                        } else {
                            if matches!(expr.node, Expr::List(ref elems) if elems.is_empty())
                                && type_ann.is_none()
                            {
                                self.error(format!(
                                    "Binding '{}' to empty list literal is not allowed — immutable empty collection is dead code",
                                    name
                                ));
                            }
                            let inferred = self.infer_type(expr);
                            // Per `docs/language.md:228`: top-level fns are
                            // first-class *as call arguments*
                            // (`HttpServer.listen(port, handler)`) but not as
                            // local bindings or standalone refs. Every
                            // backend treats `h = <fn>` as unimplemented —
                            // VM has no slot, wasm-gc emit reaches the
                            // backend with "not implemented yet — bare Ident
                            // reached emitter", `<namespace>.<method>`
                            // (`Vector.set`) used to panic codegen entirely
                            // before Iron 0.21. Lift the rejection into
                            // typecheck so the same message lands on every
                            // target.
                            if self.type_contains_fn(&inferred) {
                                self.error(format!(
                                    "Binding '{}' to a fn reference is not supported. Aver allows top-level fns as first-class values only in call-argument position (e.g. `HttpServer.listen(port, {})`). For local use, call it: `{} = <fn>(...)`.",
                                    name, name, name
                                ));
                            }
                            let ty = if let Some(ann_src) = type_ann {
                                match crate::types::parse_type_str_strict(ann_src) {
                                    Ok(annotated) => {
                                        let annotated = self.canonicalize_named(annotated);
                                        let ctx = format!("Binding '{}' annotation", name);
                                        self.report_ambiguous_named(&annotated, expr.line, &ctx);
                                        self.reject_fn_in_type(&annotated, false, expr.line, &ctx);
                                        if !self.compatible(&inferred, &annotated) {
                                            let (got, want) =
                                                self.describe_type_pair(&inferred, &annotated);
                                            self.error(format!(
                                                "Binding '{}': expression has type {}, annotation says {}",
                                                name, got, want
                                            ));
                                        }
                                        annotated
                                    }
                                    Err(unknown) => {
                                        self.error(format!(
                                            "Unknown type '{}' in binding annotation",
                                            unknown
                                        ));
                                        inferred
                                    }
                                }
                            } else {
                                inferred
                            };
                            self.check_effects_in_expr(expr, "<top-level>", &no_effects);
                            self.reject_module_level_match(expr);
                            self.locals.insert(name.clone(), ty);
                        }
                    }
                    Stmt::Expr(expr) => {
                        let _ = self.infer_type(expr);
                        self.check_effects_in_expr(expr, "<top-level>", &no_effects);
                        self.reject_module_level_match(expr);
                    }
                }
            }
        }
        self.globals = self.locals.clone();
        self.check_binding_reads(items);
    }

    pub(super) fn check_verify_blocks(&mut self, items: &[TopLevel]) {
        // Allow `?` in verify cases: treat each case as if inside a Result-returning
        // function so ErrorProp type-checks. At runtime, `?` hitting Err means
        // "test failed" rather than error propagation.
        let prev_ret = self.current_fn_ret.take();
        self.current_fn_ret = Some(Type::Result(
            Box::new(Type::Var("VerifyOk".to_string())),
            Box::new(Type::Var("VerifyErr".to_string())),
        ));
        // Oracle v1: identify recursive functions once. A `verify fn trace law`
        // targeting an effectful recursive function is rejected because the
        // caller_fn filter used to scope fn.trace cannot distinguish the
        // outermost invocation from recursive self-calls. Result-only laws
        // for the same function remain fully supported.
        let recursive_fns = crate::call_graph::find_recursive_fns(items);
        for item in items {
            if let TopLevel::Verify(vb) = item {
                self.current_fn_line = Some(vb.line);
                let shrink_law =
                    matches!(&vb.kind, crate::ast::VerifyKind::Law(law) if law.shrinks.is_some());
                if vb.cases.is_empty() && !shrink_law {
                    self.error(format!(
                        "Verify block '{}' must contain at least one case",
                        vb.fn_name
                    ));
                    continue;
                }
                // Oracle v1: classify the verified function's effects to
                // decide whether this verify block is in the proof subset.
                let fn_effects: Vec<String> = self
                    .find_fn_sig(&vb.fn_name)
                    .map(|sig| sig.effects.clone())
                    .unwrap_or_default();
                let classified_effects: Vec<String> = fn_effects
                    .iter()
                    .filter(|e| self.effect_is_classified(e.as_str()))
                    .cloned()
                    .collect();
                let unclassified_effects: Vec<String> = fn_effects
                    .iter()
                    .filter(|e| !self.effect_is_classified(e.as_str()))
                    .cloned()
                    .collect();

                // Rejection 1: trace-aware law on a recursive effectful function.
                if vb.trace && recursive_fns.contains(&vb.fn_name) && !classified_effects.is_empty()
                {
                    self.error_at_line(
                        vb.line,
                        format!(
                            "verify '{fn_name} trace {kind}' targets a recursive effectful function \
                             (effects: {effects}). Trace-aware laws on effectful recursion are not \
                             supported in Oracle v1 — the caller_fn filter that scopes fn.trace to \
                             direct emissions cannot distinguish the outermost invocation from \
                             recursive self-calls. Drop the 'trace' keyword to use a result-only \
                             law, or refactor the effect-emitting work into a non-recursive helper \
                             and verify the helper's trace separately.",
                            fn_name = vb.fn_name,
                            kind = match &vb.kind {
                                crate::ast::VerifyKind::Law(law) => format!("law {}", law.name),
                                crate::ast::VerifyKind::Cases => String::new(),
                            },
                            effects = classified_effects.join(", "),
                        ),
                    );
                }

                // Rejection 2: verify on a function using effects outside
                // the Oracle v1 proof subset (stateful / interactive /
                // higher-order-callback). Applies to any law and to
                // cases-form `verify fn trace` — trace-aware assertions
                // on unclassified effects can't be lifted or emulated.
                let enforces_proof_subset =
                    matches!(vb.kind, crate::ast::VerifyKind::Law(_)) || vb.trace;
                if !unclassified_effects.is_empty() && enforces_proof_subset {
                    let kind_label = match &vb.kind {
                        crate::ast::VerifyKind::Law(_) => "verify law",
                        crate::ast::VerifyKind::Cases if vb.trace => "verify trace",
                        crate::ast::VerifyKind::Cases => "verify",
                    };
                    self.error_at_line(
                        vb.line,
                        format!(
                            "{kind_label} '{fn_name}' uses effect(s) outside Oracle v1's proof subset: \
                             {effects}. These effects are ambient state, protocol/session state, modal \
                             terminal state, or higher-order callbacks and cannot be lifted to pure form. \
                             Use 'aver record' / 'aver replay' for deterministic reproduction. \
                             Oracle v1's classified effects: {classified}.",
                            kind_label = kind_label,
                            fn_name = vb.fn_name,
                            effects = unclassified_effects.join(", "),
                            classified =
                                super::effect_classification::classified_effects_summary_with_registry(&self.capabilities),
                        ),
                    );
                }
                // An operation-shaped `given` must resolve exactly. Before
                // this gate, `Probe.answer` could parse as a named type while
                // the real operation was `Sub.Probe.answer`; verify then
                // installed no stub and failed much later at provider dispatch.
                {
                    let givens: Box<dyn Iterator<Item = &crate::ast::VerifyGiven>> = match &vb.kind
                    {
                        crate::ast::VerifyKind::Law(law) => Box::new(law.givens.iter()),
                        crate::ast::VerifyKind::Cases => Box::new(vb.cases_givens.iter()),
                    };
                    for given in givens {
                        if !Self::verify_given_is_operation_reference(&given.type_name)
                            || self.verify_given_targets_operation(&given.type_name)
                        {
                            continue;
                        }

                        let suffix = format!(".{}", given.type_name);
                        let mut candidates: Vec<&str> = self
                            .capabilities
                            .operations()
                            .map(|operation| operation.canonical_name.as_str())
                            .filter(|canonical| canonical.ends_with(&suffix))
                            .collect();
                        candidates.sort_unstable();
                        let hint = match candidates.as_slice() {
                            [only] => format!(" Did you mean the full canonical path '{only}'?"),
                            [] => " Use the full canonical operation path shown by capability diagnostics."
                                .to_string(),
                            _ => format!(
                                " Use one of the matching full canonical paths: {}.",
                                candidates.join(", ")
                            ),
                        };
                        self.error_at_line(
                            vb.line,
                            format!(
                                "given '{}': unknown capability operation or classified effect '{}'.{}",
                                given.name, given.type_name, hint
                            ),
                        );
                    }
                }
                // Rejection 2b: duplicate operation-shaped `given`
                // bindings. The runtime stub map has one slot per
                // operation, as does the proof lifter's Oracle map, so
                // a second binding would silently overwrite the first.
                // Plain-type givens remain independent value domains.
                {
                    let mut given_operations: std::collections::HashMap<&str, (bool, Vec<&str>)> =
                        std::collections::HashMap::new();
                    let givens: Box<dyn Iterator<Item = &crate::ast::VerifyGiven>> = match &vb.kind
                    {
                        crate::ast::VerifyKind::Law(law) => Box::new(law.givens.iter()),
                        crate::ast::VerifyKind::Cases => Box::new(vb.cases_givens.iter()),
                    };
                    for given in givens {
                        if self.verify_given_targets_operation(&given.type_name) {
                            let is_effect = self.classify_effect(&given.type_name).is_some();
                            given_operations
                                .entry(given.type_name.as_str())
                                .or_insert_with(|| (is_effect, Vec::new()))
                                .1
                                .push(given.name.as_str());
                        }
                    }
                    for (operation, (is_effect, names)) in &given_operations {
                        if names.len() > 1 {
                            let target_kind = if *is_effect {
                                "effect"
                            } else {
                                "capability operation"
                            };
                            self.error_at_line(
                                vb.line,
                                format!(
                                    "verify '{fn_name}' has {count} `given` bindings for the same \
                                     {target_kind} '{operation}': {names}. Each operation has one \
                                     verify-time stub slot, so a second stub has no slot to \
                                     bind to. To test multiple stub behaviours, use a multi-value \
                                     domain: `given {first}: {operation} = [stub1, stub2, ...]`, \
                                     which expands into a separate case per stub.",
                                    fn_name = vb.fn_name,
                                    count = names.len(),
                                    target_kind = target_kind,
                                    operation = operation,
                                    names = names.join(", "),
                                    first = names[0],
                                ),
                            );
                        }
                    }
                }

                // A capability resource has no literal domain. In particular,
                // verify must not resurrect the old Tcp.Connection record hack
                // by hiding a forged constructor inside a plain-type `given`.
                // Resource-producing operation stubs receive one fresh token
                // from the Oracle boundary and may return that token instead.
                {
                    let givens: Box<dyn Iterator<Item = &crate::ast::VerifyGiven>> = match &vb.kind
                    {
                        crate::ast::VerifyKind::Law(law) => Box::new(law.givens.iter()),
                        crate::ast::VerifyKind::Cases => Box::new(vb.cases_givens.iter()),
                    };
                    for given in givens {
                        if self.verify_given_targets_operation(&given.type_name) {
                            continue;
                        }
                        let Ok(expected) = parse_type_str_strict(&given.type_name) else {
                            continue;
                        };
                        let expected = self.canonicalize_named(expected);
                        if !self.type_contains_capability_resource(&expected) {
                            continue;
                        }
                        if let crate::ast::VerifyGivenDomain::Explicit(values) = &given.domain {
                            for value in values {
                                let actual = self.infer_type_with_expected(value, Some(&expected));
                                if !self.compatible(&actual, &expected) {
                                    let (want, got) = self.describe_type_pair(&expected, &actual);
                                    self.error_at_line(
                                        value.line,
                                        format!(
                                            "given '{}: {}' expects {}, got {}",
                                            given.name, given.type_name, want, got
                                        ),
                                    );
                                }
                            }
                        }
                    }
                }

                // Every operation-shaped `given` must select Aver fns with
                // the callable shape that dispatch will use. Pure provider
                // operations keep their contract signature; effectful ones
                // use the existing Oracle signature. Validate this even for
                // plain cases where the binding name need not occur in the
                // assertion — its purpose may be solely to install a provider
                // stub for a reached operation.
                {
                    let givens: Box<dyn Iterator<Item = &crate::ast::VerifyGiven>> = match &vb.kind
                    {
                        crate::ast::VerifyKind::Law(law) => Box::new(law.givens.iter()),
                        crate::ast::VerifyKind::Cases => Box::new(vb.cases_givens.iter()),
                    };
                    for given in givens {
                        if !self.verify_given_targets_operation(&given.type_name) {
                            continue;
                        }
                        let Some(expected) = self.verify_given_stub_signature(&given.type_name)
                        else {
                            self.error_at_line(
                                vb.line,
                                format!(
                                    "given '{}': operation '{}' is output-only and has no result \
                                     stub — output operations are asserted about through the trace \
                                     API, not bound via `given`",
                                    given.name, given.type_name
                                ),
                            );
                            continue;
                        };
                        if let crate::ast::VerifyGivenDomain::Explicit(vals) = &given.domain {
                            for value in vals {
                                let actual = self.infer_type(value);
                                if !self.compatible(&actual, &expected) {
                                    let (want, got) = self.describe_type_pair(&expected, &actual);
                                    let shape_hint = self
                                        .capabilities
                                        .operation(&given.type_name)
                                        .filter(|operation| !operation.is_effectful())
                                        .map(|_| {
                                            "Pure capability stubs use the operation's contract signature unchanged."
                                        })
                                        .unwrap_or(
                                            "Snapshot effects take no BranchPath / counter; generative effects take a leading (BranchPath, Int).",
                                        );
                                    self.error_at_line(
                                        value.line,
                                        format!(
                                            "given '{name}: {operation}' expects a stub of type {exp}, \
                                             got {act}. {shape_hint}",
                                            name = given.name,
                                            operation = given.type_name,
                                            exp = want,
                                            act = got,
                                            shape_hint = shape_hint,
                                        ),
                                    );
                                }
                            }
                        }
                    }
                }

                // Rejection 3: under `verify fn trace`, every generative
                // (or generative+output) effect the fn uses must have a
                // `given` binding. Without a stub, each verify run would
                // dispatch the real effect and the law would check
                // against non-deterministic values — the failure looks
                // spooky (`expected: 4 actual: 5`) because the user
                // didn't realise Random.int was live. A loud rejection
                // at check time points straight at the fix.
                if vb.trace {
                    use super::effect_classification::EffectDimension;
                    let given_names: std::collections::HashSet<&str> = match &vb.kind {
                        crate::ast::VerifyKind::Law(law) => {
                            law.givens.iter().map(|g| g.type_name.as_str()).collect()
                        }
                        crate::ast::VerifyKind::Cases => vb
                            .cases_givens
                            .iter()
                            .map(|g| g.type_name.as_str())
                            .collect(),
                    };
                    let needs_stub: Vec<String> = fn_effects
                        .iter()
                        .filter_map(|e| {
                            let c = self.classify_effect(e)?;
                            matches!(
                                c.dimension,
                                EffectDimension::Generative | EffectDimension::GenerativeOutput
                            )
                            .then(|| e.clone())
                        })
                        .filter(|e| !given_names.contains(e.as_str()))
                        .collect();
                    if !needs_stub.is_empty() {
                        self.error_at_line(
                            vb.line,
                            format!(
                                "verify trace '{fn_name}' needs a `given` stub for each generative \
                                 effect the fn uses; missing: {missing}. Without stubs the verify \
                                 run dispatches the real effect (e.g. a live random value) and \
                                 assertions compare against non-deterministic output. Add e.g. \
                                 `given name: {first} = [stubFn]`, where stubFn has signature \
                                 `(BranchPath, Int, args...) -> T`.",
                                fn_name = vb.fn_name,
                                missing = needs_stub.join(", "),
                                first = needs_stub[0],
                            ),
                        );
                    }
                }

                // Inherit effects from the tested function so verify blocks
                // can call effectful functions without declaring effects.
                let inherited_effects: Vec<String> = self
                    .find_fn_sig(&vb.fn_name)
                    .map(|sig| sig.effects.clone())
                    .unwrap_or_default();
                let caller = format!("<verify:{}>", vb.fn_name);
                if let crate::ast::VerifyKind::Law(law) = &vb.kind {
                    let target_fd = items.iter().find_map(|item| match item {
                        TopLevel::FnDef(fd) if fd.name == vb.fn_name => Some(fd),
                        _ => None,
                    });
                    if let Some(entries) = &law.shrinks {
                        let Some(target_fd) = target_fd else {
                            self.error_at_line(
                                vb.line,
                                format!(
                                    "Verify termination law '{}.{}' targets an unknown function",
                                    vb.fn_name, law.name
                                ),
                            );
                            continue;
                        };
                        if !target_fd.effects.is_empty() {
                            self.error_at_line(
                                vb.line,
                                format!(
                                    "Verify termination law '{}.{}' requires a pure function",
                                    vb.fn_name, law.name
                                ),
                            );
                        }
                        let params: std::collections::HashMap<&str, &str> = target_fd
                            .params
                            .iter()
                            .map(|(name, ty)| (name.as_str(), ty.as_str()))
                            .collect();
                        let mut seen = std::collections::HashSet::new();
                        for given in &law.givens {
                            let Some(param_ty) = params.get(given.name.as_str()) else {
                                self.error_at_line(
                                    vb.line,
                                    format!(
                                        "Verify termination law '{}.{}' sample 'given {}' does not name a parameter of '{}'",
                                        vb.fn_name, law.name, given.name, vb.fn_name
                                    ),
                                );
                                continue;
                            };
                            if !seen.insert(given.name.as_str()) {
                                self.error_at_line(
                                    vb.line,
                                    format!(
                                        "Verify termination law '{}.{}' samples parameter '{}' more than once",
                                        vb.fn_name, law.name, given.name
                                    ),
                                );
                            }
                            let declared = parse_type_str_strict(&given.type_name)
                                .ok()
                                .map(|ty| self.canonicalize_named(ty));
                            let actual = parse_type_str_strict(param_ty)
                                .ok()
                                .map(|ty| self.canonicalize_named(ty));
                            if let (Some(declared), Some(actual)) = (declared, actual)
                                && !self.compatible(&declared, &actual)
                            {
                                self.error_at_line(
                                    vb.line,
                                    format!(
                                        "Verify termination law '{}.{}' sample '{}' declares {}, but the parameter has type {}",
                                        vb.fn_name,
                                        law.name,
                                        given.name,
                                        declared.display(),
                                        actual.display()
                                    ),
                                );
                            }
                        }
                        self.with_verify_shrinks_params(target_fd, vb.line, |checker| {
                            if let Some(when_expr) = &law.when {
                                let ty = checker.infer_type(when_expr);
                                if !checker.compatible(&ty, &Type::Bool) {
                                    checker.error_at_line(
                                        when_expr.line,
                                        format!(
                                            "Verify termination law '{}.{}' when condition must have type Bool, got {}",
                                            vb.fn_name,
                                            law.name,
                                            ty.display()
                                        ),
                                    );
                                }
                                checker.check_effects_in_expr(when_expr, &caller, &[]);
                            }
                            for (index, entry) in entries.iter().enumerate() {
                                let ty = checker.infer_type(entry);
                                if !checker.compatible(&ty, &Type::Int) {
                                    checker.error_at_line(
                                        entry.line,
                                        format!(
                                            "Verify termination law '{}.{}' shrinks entry #{} must have type Int, got {}",
                                            vb.fn_name,
                                            law.name,
                                            index + 1,
                                            ty.display()
                                        ),
                                    );
                                }
                                checker.check_effects_in_expr(entry, &caller, &[]);
                            }
                        });
                    } else {
                        self.with_verify_law_givens(&law.givens, vb.line, |checker| {
                        // Proof exporters render the uninstantiated templates,
                        // not just the separately cloned finite cases. Infer
                        // their types from declared givens and normal scoped
                        // signatures, including match binders and call results.
                        // Samples retain their independent literal-discharge
                        // types; no sampled values become proof assumptions.
                        let previous_trace = checker.in_verify_trace_context;
                        checker.in_verify_trace_context = true;
                        let left_ty = checker.infer_type(&law.lhs);
                        let expected = super::infer::type_is_fully_concrete(&left_ty)
                            .then_some(&left_ty);
                        checker.infer_type_with_expected(&law.rhs, expected);
                        checker.in_verify_trace_context = previous_trace;
                        for reason in &law.because {
                            let ty = checker.infer_type(reason);
                            if !checker.compatible(&ty, &Type::Bool) {
                                checker.error_at_line(reason.line, format!(
                                    "Verify law '{}.{}' because must have type Bool, got {}",
                                    vb.fn_name, law.name, ty.display()
                                ));
                            }
                            checker.check_effects_in_expr(reason, &caller, &[]);
                        }
                        if let Some(when_expr) = &law.when {
                            let when_ty = checker.infer_type(when_expr);
                            if !checker.compatible(&when_ty, &Type::Bool) {
                                checker.error_at_line(
                                    vb.line,
                                    format!(
                                        "Verify law '{}.{}' when condition must have type Bool, got {}",
                                        vb.fn_name,
                                        law.name,
                                        when_ty.display()
                                    ),
                                );
                            }
                            checker.check_effects_in_expr(when_expr, &caller, &inherited_effects);
                        }
                    });
                    }
                    if law.when.is_some() && law.sample_guards.len() != vb.cases.len() {
                        self.error_at_line(
                            vb.line,
                            format!(
                                "Verify law '{}.{}' internal guard expansion mismatch: {} guards for {} cases",
                                vb.fn_name,
                                law.name,
                                law.sample_guards.len(),
                                vb.cases.len()
                            ),
                        );
                    }
                }
                // Oracle v1: `.result` / `.trace.*` projections are
                // typechecker-valid only inside verify-trace cases.
                // Flip the flag for the whole case loop so LHS / RHS
                // inference sees it; reset after. Applies to both
                // cases-form `verify fn trace` and law-form (where
                // the law body can use `.result` on `fn_name()` RHS).
                let prev_in_verify_trace = self.in_verify_trace_context;
                self.in_verify_trace_context =
                    vb.trace || matches!(vb.kind, crate::ast::VerifyKind::Law(_));
                // A law's `given` annotations are the only place the
                // element type of a sample like `[]` is written down.
                // Collect them once for the case loop below, which pins
                // each substituted sample before inferring the case.
                let law_declared_givens = match &vb.kind {
                    crate::ast::VerifyKind::Law(law) => self.law_given_declared_types(&law.givens),
                    crate::ast::VerifyKind::Cases => std::collections::HashMap::new(),
                };
                for (idx, (left, right)) in vb.cases.iter().enumerate() {
                    // Use case-specific line if available, fall back to block line
                    let case_line = vb
                        .case_spans
                        .get(idx)
                        .map(|s| s.line)
                        .filter(|l| *l > 0)
                        .unwrap_or(vb.line);
                    self.current_fn_line = Some(case_line);
                    if matches!(vb.kind, crate::ast::VerifyKind::Cases)
                        && !Self::verify_case_calls_target(left, &vb.fn_name)
                    {
                        self.error_at_line(
                            case_line,
                            format!(
                                "Verify block '{}' case #{} must call '{}' on the left side",
                                vb.fn_name,
                                idx + 1,
                                vb.fn_name
                            ),
                        );
                    }
                    if let crate::ast::VerifyKind::Law(law) = &vb.kind
                        && !law_declared_givens.is_empty()
                    {
                        self.pin_law_case_samples(&law.lhs, left, &law_declared_givens);
                        self.pin_law_case_samples(&law.rhs, right, &law_declared_givens);
                        if let Some(when_expr) = &law.when
                            && let Some(guard) = law.sample_guards.get(idx)
                        {
                            self.pin_law_case_samples(when_expr, guard, &law_declared_givens);
                        }
                    }
                    let left_ty = self.infer_type(left);
                    self.check_effects_in_expr(left, &caller, &inherited_effects);
                    // Bidirectional: generic constructors on the expected
                    // side (`Option.None`, but also `Option.None` nested
                    // inside `Option.Some(…)`, list literals like
                    // `[Option.None, …]`, or `Map.set({}, k, Option.None)`)
                    // have no payload to fix their `T`, so plain
                    // inference stamps them `Option<T>` — and the stamp
                    // is set-once, so the imprecision survives into every
                    // backend that clones this expression (the wasm-gc
                    // verify runner's synthesized `__verify_X_check`
                    // helpers in particular, which then cannot resolve
                    // the `Option<T>` instantiation slot). The LHS calls
                    // the verified fn, so its inferred type is exactly
                    // the expected type for the RHS; propagate it
                    // whenever it is fully concrete.
                    // `infer_type_with_expected` falls back to plain
                    // inference for shapes that don't need the hint.
                    let right_ty = if super::infer::type_is_fully_concrete(&left_ty) {
                        self.infer_type_with_expected(right, Some(&left_ty))
                    } else {
                        self.infer_type(right)
                    };
                    self.check_effects_in_expr(right, &caller, &inherited_effects);
                    // `left => right` asserts the two sides are EQUAL: `aver
                    // verify` compares them and every proof backend receives
                    // `left = right`. So their types must agree, by the rule
                    // `==` itself uses. Without this a case across types
                    // reached `aver verify` as a failing case, and a law across
                    // types reached the proof backends, where a `Nat`-returning
                    // fn equated with the `Int`-returning `List.len` lost the
                    // Int and proved a false `Nat = Nat`.
                    //
                    // The other half of `==`, its refusal to compare capability
                    // resources, is deliberately not applied: a case such as
                    // `sockets({}, [], {}) => {}` is the only way to cover a
                    // function that returns a collection of resources, and
                    // `aver check` asks every such function for a verify block.
                    if !self.equality_types_agree(&left_ty, &right_ty) {
                        let (subject, claim) = match &vb.kind {
                            crate::ast::VerifyKind::Law(law) => {
                                (format!("Verify law '{}.{}'", vb.fn_name, law.name), "law")
                            }
                            crate::ast::VerifyKind::Cases => {
                                (format!("Verify block '{}'", vb.fn_name), "case")
                            }
                        };
                        let (left, right) = self.describe_type_pair(&left_ty, &right_ty);
                        self.error_at_line(
                            case_line,
                            format!(
                                "{subject} case #{}: the two sides of `=>` have incompatible types ({left} vs {right}) — a {claim} asserts they are equal, so both sides must have the same type",
                                idx + 1
                            ),
                        );
                    }
                    if let crate::ast::VerifyKind::Law(law) = &vb.kind
                        && let Some(sample_guard) = law.sample_guards.get(idx)
                    {
                        let guard_ty = self.infer_type(sample_guard);
                        if !self.compatible(&guard_ty, &Type::Bool) {
                            self.error_at_line(
                                vb.line,
                                format!(
                                    "Verify law '{}.{}' when-expanded case #{} must have type Bool, got {}",
                                    vb.fn_name,
                                    law.name,
                                    idx + 1,
                                    guard_ty.display()
                                ),
                            );
                        }
                    }
                }
                self.in_verify_trace_context = prev_in_verify_trace;
            }
        }
        self.current_fn_line = None;
        self.current_fn_ret = prev_ret;
    }

    pub(super) fn check_stmts(
        &mut self,
        stmts: &[Stmt],
        fn_name: &str,
        caller_effects: &[String],
    ) -> Type {
        let mut last = Type::Unit;
        for stmt in stmts {
            match stmt {
                Stmt::Binding(name, type_ann, expr) => {
                    if self.locals.contains_key(name) {
                        self.error(format!("'{}' is already defined in '{}'", name, fn_name));
                    } else {
                        if matches!(expr.node, Expr::List(ref elems) if elems.is_empty())
                            && type_ann.is_none()
                        {
                            self.error(format!(
                                "Binding '{}' to empty list literal is not allowed — immutable empty collection is dead code",
                                name
                            ));
                        }
                        // Bidirectional: if the binding is annotated, parse
                        // the annotation first and pass it as the expected
                        // type so generic constructor RHS (`Map.empty()`,
                        // `Option.None`, `[]`) picks up T from the
                        // annotation rather than stamping `Unknown`.
                        let parsed_ann = type_ann
                            .as_ref()
                            .and_then(|src| crate::types::parse_type_str_strict(src).ok())
                            .map(|ty| self.canonicalize_named(ty))
                            .or_else(|| self.settled_bindings.get(name).cloned());
                        let inferred = self.infer_type_with_expected(expr, parsed_ann.as_ref());
                        // Mirror the top-level rejection above — fn refs
                        // aren't supported as local bindings, period. See
                        // `flow.rs:175` for the rationale.
                        if self.type_contains_fn(&inferred) {
                            self.error(format!(
                                "Binding '{}' to a fn reference is not supported. Aver allows top-level fns as first-class values only in call-argument position (e.g. `HttpServer.listen(port, {})`). For local use, call it: `{} = <fn>(...)`.",
                                name, name, name
                            ));
                        }
                        let ty = if let Some(ann_src) = type_ann {
                            match crate::types::parse_type_str_strict(ann_src) {
                                Ok(annotated) => {
                                    let annotated = self.canonicalize_named(annotated);
                                    let ctx = format!("Binding '{}' annotation", name);
                                    self.report_ambiguous_named(&annotated, expr.line, &ctx);
                                    self.reject_fn_in_type(&annotated, false, expr.line, &ctx);
                                    if !self.compatible(&inferred, &annotated) {
                                        let (got, want) =
                                            self.describe_type_pair(&inferred, &annotated);
                                        self.error(format!(
                                            "Binding '{}': expression has type {}, annotation says {}",
                                            name, got, want
                                        ));
                                    }
                                    annotated
                                }
                                Err(unknown) => {
                                    self.error(format!(
                                        "Unknown type '{}' in binding annotation",
                                        unknown
                                    ));
                                    inferred
                                }
                            }
                        } else {
                            inferred
                        };
                        self.check_effects_in_expr(expr, fn_name, caller_effects);
                        self.locals.insert(name.clone(), ty);
                        // Track binding for unused detection.
                        let line = if expr.line > 0 {
                            expr.line
                        } else {
                            self.current_fn_line.unwrap_or(1)
                        };
                        self.fn_bindings.push((name.clone(), line));
                    }
                    last = Type::Unit;
                }
                Stmt::Expr(expr) => {
                    // Bidirectional: pass fn return type as expected so
                    // generic constructors in tail position (last stmt of
                    // body) pick up T. Match arms inside also propagate
                    // via current_fn_ret already.
                    let expected = self.current_fn_ret.clone();
                    last = self.infer_type_with_expected(expr, expected.as_ref());
                    self.check_effects_in_expr(expr, fn_name, caller_effects);
                }
            }
        }
        last
    }

    // -----------------------------------------------------------------------
    // Effect propagation: ERROR (not warning) if callee has effect caller lacks
    // -----------------------------------------------------------------------
    pub(super) fn callee_key(fn_expr: &Expr) -> Option<String> {
        Self::attr_key(fn_expr)
    }

    pub(super) fn callable_effects(&self, fn_expr: &Expr) -> Option<(String, Vec<String>)> {
        if let Some(callee_name) = Self::callee_key(fn_expr)
            && let Some(callee_sig) = self.find_fn_sig(&callee_name)
        {
            return Some((callee_name, callee_sig.effects.clone()));
        }
        if let Expr::Ident(name) = fn_expr
            && let Some(ty) = self.binding_type(name)
            && let Type::Fn(_, _, effects) = ty
        {
            return Some((name.clone(), effects));
        }
        None
    }

    /// Charge one call site with the effects its target declares.
    ///
    /// `callee` is the call target as the checker resolves it, `effects` that
    /// target's declared effect list, and `call_line` the line the call sits on.
    /// Every call site goes through here, in tail position or not: the obligation
    /// a call carries is a property of the call, not of where the result goes.
    fn check_callee_effect_obligation(
        &mut self,
        callee_name: &str,
        effects: &[String],
        call_line: usize,
        caller_name: &str,
        caller_effects: &[String],
    ) {
        let err_line = if call_line > 0 {
            call_line
        } else {
            self.current_fn_line.unwrap_or(1)
        };
        // An imported process is entered only from another process, which
        // declares what it requests and so is one itself. `main` never is: it
        // gets the recipe, not a list of effects that would not help it.
        let entered = (caller_name == "main")
            .then(|| {
                self.imported_processes
                    .get(callee_name)
                    .map(|protocol| {
                        crate::yield_lowering::imported_reason(protocol, &self.program_answers)
                    })
                    .or_else(|| self.dependency_processes.get(callee_name).cloned())
            })
            .flatten();
        let calls_a_process = if let Some(reason) = entered {
            self.error_at_line(
                err_line,
                crate::yield_lowering::direct_call_recipe(caller_name, callee_name, &reason),
            );
            true
        } else {
            false
        };
        for effect in effects.iter().filter(|_| !calls_a_process) {
            // A direct callback parameter typed `Fn(...) ! [_]`
            // forwards the concrete callback's effects to the
            // outer call site. `_` is not an effect the helper
            // itself performs, so its body does not declare it.
            if effect == crate::effects::FORWARDED_CALLBACK_EFFECT {
                continue;
            }
            if !self.caller_has_effect(caller_effects, effect) {
                self.error_at_line(err_line, format!(
                    "Function '{}' calls '{}' which has effect '{}', but '{}' does not declare it",
                    caller_name, callee_name, effect, caller_name
                ));
            }
        }
    }

    /// The other half of forwarding: at `helper(..., namedFn)`, pair callback
    /// parameters marked `! [_]` with their direct named arguments and require the
    /// argument's exact effects from the caller. Function values cannot escape
    /// argument position in Aver, so this remains fully static.
    fn check_forwarded_callback_arguments(
        &mut self,
        callee_name: &str,
        args: &[Spanned<Expr>],
        caller_name: &str,
        caller_effects: &[String],
    ) {
        let Some(sig) = self.find_fn_sig(callee_name).cloned() else {
            return;
        };
        for (expected, argument) in sig.params.iter().zip(args.iter()) {
            let Type::Fn(_, _, expected_effects) = expected else {
                continue;
            };
            if !crate::effects::forwards_callback_effects(expected_effects) {
                continue;
            }
            let Some((callback_name, callback_effects)) = self.callable_effects(&argument.node)
            else {
                continue;
            };
            let err_line = if argument.line > 0 {
                argument.line
            } else {
                self.current_fn_line.unwrap_or(1)
            };
            for effect in callback_effects {
                if effect == crate::effects::FORWARDED_CALLBACK_EFFECT {
                    continue;
                }
                if !self.caller_has_effect(caller_effects, &effect) {
                    self.error_at_line(
                        err_line,
                        format!(
                            "Function '{}' passes callback '{}' with effect '{}' to '{}', but '{}' does not declare it",
                            caller_name, callback_name, effect, callee_name, caller_name
                        ),
                    );
                }
            }
        }
    }

    pub(super) fn check_effects_in_expr(
        &mut self,
        expr: &Spanned<Expr>,
        caller_name: &str,
        caller_effects: &[String],
    ) {
        match &expr.node {
            Expr::FnCall(fn_expr, args) => {
                if let Some((callee_name, effects)) = self.callable_effects(&fn_expr.node) {
                    self.check_callee_effect_obligation(
                        &callee_name,
                        &effects,
                        expr.line,
                        caller_name,
                        caller_effects,
                    );
                }
                if let Some(callee_name) = Self::callee_key(&fn_expr.node) {
                    self.check_forwarded_callback_arguments(
                        &callee_name,
                        args,
                        caller_name,
                        caller_effects,
                    );
                }
                self.check_effects_in_expr(fn_expr, caller_name, caller_effects);
                for arg in args {
                    self.check_effects_in_expr(arg, caller_name, caller_effects);
                }
            }
            Expr::BinOp(_, left, right) => {
                self.check_effects_in_expr(left, caller_name, caller_effects);
                self.check_effects_in_expr(right, caller_name, caller_effects);
            }
            Expr::Neg(inner) => self.check_effects_in_expr(inner, caller_name, caller_effects),
            Expr::Match { subject, arms, .. } => {
                self.check_effects_in_expr(subject, caller_name, caller_effects);
                for arm in arms {
                    self.check_effects_in_expr(&arm.body, caller_name, caller_effects);
                }
            }
            Expr::Constructor(_, Some(inner)) => {
                self.check_effects_in_expr(inner, caller_name, caller_effects);
            }
            Expr::ErrorProp(inner) => {
                self.check_effects_in_expr(inner, caller_name, caller_effects);
            }
            Expr::List(elems) => {
                for elem in elems {
                    self.check_effects_in_expr(elem, caller_name, caller_effects);
                }
            }
            Expr::Tuple(items) | Expr::IndependentProduct(items, _) => {
                for item in items {
                    self.check_effects_in_expr(item, caller_name, caller_effects);
                }
            }
            Expr::MapLiteral(entries) => {
                for (key, value) in entries {
                    self.check_effects_in_expr(key, caller_name, caller_effects);
                    self.check_effects_in_expr(value, caller_name, caller_effects);
                }
            }
            Expr::Attr(obj, _) => {
                self.check_effects_in_expr(obj, caller_name, caller_effects);
            }
            Expr::RecordCreate { fields, .. } => {
                for (_, expr) in fields {
                    self.check_effects_in_expr(expr, caller_name, caller_effects);
                }
            }
            Expr::RecordUpdate { base, updates, .. } => {
                self.check_effects_in_expr(base, caller_name, caller_effects);
                for (_, expr) in updates {
                    self.check_effects_in_expr(expr, caller_name, caller_effects);
                }
            }
            Expr::TailCall(boxed) => {
                // The tail-call rewrite runs before the checker does, so this node
                // was `target(args)` in the source. It carries the same obligation:
                // the caller declares what the target declares. Resolving the target
                // through the same door an ordinary call uses keeps the two from
                // drifting apart, which is how this edge went unchecked before.
                let target = crate::ast::Expr::Ident(boxed.target.clone());
                if let Some((callee_name, effects)) = self.callable_effects(&target) {
                    self.check_callee_effect_obligation(
                        &callee_name,
                        &effects,
                        expr.line,
                        caller_name,
                        caller_effects,
                    );
                }
                self.check_forwarded_callback_arguments(
                    &boxed.target,
                    &boxed.args,
                    caller_name,
                    caller_effects,
                );
                for arg in &boxed.args {
                    self.check_effects_in_expr(arg, caller_name, caller_effects);
                }
            }
            Expr::InterpolatedStr(parts) => {
                // `"x = {fn_call()}"` — interpolated call sites must
                // propagate their effects to the enclosing fn. Without
                // this, `Console.print("{roll()}")` type-checks even
                // though main lacks Random.int; the VM then crashes at
                // runtime when roll() actually emits Random.int.
                for part in parts {
                    if let crate::ast::StrPart::Parsed(inner) = part {
                        self.check_effects_in_expr(inner, caller_name, caller_effects);
                    }
                }
            }
            _ => {}
        }
    }
}
