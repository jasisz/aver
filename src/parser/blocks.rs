use super::*;

use crate::ast_rewrite::rewrite_idents_scoped;

/// Verify-trace local bindings: walk an expression and replace bare
/// `Ident(name)` with `value`. Pattern-bound shadowing in `match` arms
/// is handled by [`rewrite_idents_scoped`] — an inner pattern that
/// binds the same name hides the substitution for its body. The
/// helper returns a fresh expression; we `*expr = ...` back in place
/// so call sites keep their mutable-rewrite ergonomics.
fn substitute_ident(expr: &mut Spanned<Expr>, name: &str, value: &Spanned<Expr>) {
    *expr = rewrite_idents_scoped(expr, |n| if n == name { Some(value.clone()) } else { None });
}

struct ExpandedLawCases {
    cases: Vec<(Spanned<Expr>, Spanned<Expr>)>,
    sample_guards: Vec<Spanned<Expr>>,
    /// Per-case given bindings: vec of (name, value_expr) pairs.
    case_givens: Vec<Vec<(String, Spanned<Expr>)>>,
}

impl Parser {
    fn current_ident_is(&self, expected: &str) -> bool {
        matches!(&self.current().kind, TokenKind::Ident(name) if name == expected)
    }

    /// True when the current line is `induction <name>`: the word, one
    /// identifier, and the end of the line. A claim that calls a function
    /// named `induction` does not match.
    fn induction_line_ahead(&self) -> bool {
        self.current_ident_is("induction")
            && matches!(self.peek(1).kind, TokenKind::Ident(_))
            && matches!(
                self.peek(2).kind,
                TokenKind::Newline | TokenKind::Dedent | TokenKind::Eof
            )
    }

    /// True when the current line is `by Module.plan`: the word, a dotted
    /// name, and the end of the line. A claim that calls a function named
    /// `by` does not match.
    fn by_line_ahead(&self) -> bool {
        if !self.current_ident_is("by") || !matches!(self.peek(1).kind, TokenKind::Ident(_)) {
            return false;
        }
        let mut at = 2;
        let mut dotted = false;
        while matches!(self.peek(at).kind, TokenKind::Dot)
            && matches!(self.peek(at + 1).kind, TokenKind::Ident(_))
        {
            dotted = true;
            at += 2;
        }
        dotted
            && matches!(
                self.peek(at).kind,
                TokenKind::Newline | TokenKind::Dedent | TokenKind::Eof
            )
    }

    /// `shrinks` is contextual. A valid ordinary law assertion beginning
    /// with an identifier or function named `shrinks` contains `=>` or the
    /// `holds` suffix on that line; only the other form starts a termination
    /// measure clause.
    fn shrinks_line_ahead(&self) -> bool {
        if !self.current_ident_is("shrinks") {
            return false;
        }
        let mut at = 1;
        loop {
            match &self.peek(at).kind {
                TokenKind::FatArrow => return false,
                TokenKind::Ident(name) if name == "holds" => return false,
                TokenKind::Newline | TokenKind::Dedent | TokenKind::Eof => return true,
                _ => at += 1,
            }
        }
    }

    /// True when current position looks like `name = expr` — an Ident
    /// followed by `=` (Assign), not `=>` (FatArrow). Used in
    /// verify-trace blocks to distinguish local bindings from case
    /// assertions (`lhs => rhs`). `given` / `where` idents are
    /// excluded so they stay handled by their own parsers.
    fn looks_like_binding(&self) -> bool {
        let TokenKind::Ident(name) = &self.current().kind else {
            return false;
        };
        if name == "given" || name == "where" {
            return false;
        }
        matches!(self.peek_skip_formatting(1).kind, TokenKind::Assign)
    }

    fn signed_int_at_offset(&self, offset: usize) -> Option<(i64, usize)> {
        match self.peek(offset).kind.clone() {
            TokenKind::Int(n) => Some((n, 1)),
            TokenKind::Minus => match self.peek(offset + 1).kind.clone() {
                TokenKind::Int(n) => Some((-n, 2)),
                _ => None,
            },
            _ => None,
        }
    }

    fn int_range_domain_ahead(&self) -> bool {
        let Some((_, consumed_start)) = self.signed_int_at_offset(0) else {
            return false;
        };
        matches!(self.peek(consumed_start).kind, TokenKind::Dot)
            && matches!(self.peek(consumed_start + 1).kind, TokenKind::Dot)
            && self.signed_int_at_offset(consumed_start + 2).is_some()
    }

    fn parse_signed_int_literal(&mut self) -> Result<i64, ParseError> {
        match self.current().kind.clone() {
            TokenKind::Int(n) => {
                self.advance();
                Ok(n)
            }
            TokenKind::Minus => {
                self.advance();
                match self.current().kind.clone() {
                    TokenKind::Int(n) => {
                        self.advance();
                        Ok(-n)
                    }
                    _ => Err(self.error(format!(
                        "Expected integer after '-', found {}",
                        self.current().kind
                    ))),
                }
            }
            _ => Err(self.error(format!(
                "Expected integer literal in given domain, found {}",
                self.current().kind
            ))),
        }
    }

    fn domain_len(domain: &VerifyGivenDomain) -> usize {
        match domain {
            VerifyGivenDomain::IntRange { start, end } => {
                if start > end {
                    0
                } else {
                    (*end as i128 - *start as i128 + 1) as usize
                }
            }
            VerifyGivenDomain::Explicit(values) => values.len(),
        }
    }

    fn domain_values(domain: &VerifyGivenDomain) -> Vec<Spanned<Expr>> {
        match domain {
            VerifyGivenDomain::IntRange { start, end } => (*start..=*end)
                .map(|n| Spanned::bare(Expr::Literal(Literal::Int(n))))
                .collect(),
            VerifyGivenDomain::Explicit(values) => values.clone(),
        }
    }

    fn substitute_expr(
        expr: &Spanned<Expr>,
        bindings: &std::collections::HashMap<String, Spanned<Expr>>,
    ) -> Spanned<Expr> {
        rewrite_idents_scoped(expr, |name| bindings.get(name).cloned())
    }

    fn expand_law_cases_rec(
        givens: &[VerifyGiven],
        idx: usize,
        bindings: &mut std::collections::HashMap<String, Spanned<Expr>>,
        when: Option<&Spanned<Expr>>,
        left: &Spanned<Expr>,
        right: &Spanned<Expr>,
        out: &mut ExpandedLawCases,
    ) {
        if idx == givens.len() {
            if let Some(when_expr) = when {
                out.sample_guards
                    .push(Self::substitute_expr(when_expr, bindings));
            }
            out.cases.push((
                Self::substitute_expr(left, bindings),
                Self::substitute_expr(right, bindings),
            ));
            // Snapshot current given bindings for this case
            out.case_givens.push(
                givens
                    .iter()
                    .filter_map(|g| bindings.get(&g.name).map(|e| (g.name.clone(), e.clone())))
                    .collect(),
            );
            return;
        }

        let given = &givens[idx];
        for value in Self::domain_values(&given.domain) {
            bindings.insert(given.name.clone(), value);
            Self::expand_law_cases_rec(givens, idx + 1, bindings, when, left, right, out);
            bindings.remove(&given.name);
        }
    }

    fn expand_law_cases(
        &self,
        fn_name: &str,
        givens: &[VerifyGiven],
        when: Option<&Spanned<Expr>>,
        left: &Spanned<Expr>,
        right: &Spanned<Expr>,
    ) -> Result<ExpandedLawCases, ParseError> {
        let max_cases = self.verify_max_cases_for(fn_name);
        let mut total = 1usize;
        for given in givens {
            let len = Self::domain_len(&given.domain);
            if len == 0 {
                return Err(self.error(format!(
                    "given '{}' has empty domain in law verify block",
                    given.name
                )));
            }
            total = total.checked_mul(len).ok_or_else(|| {
                self.error(format!(
                    "Law verify expands to too many cases (> {})",
                    max_cases
                ))
            })?;
            if total > max_cases {
                return Err(self.error(format!(
                    "Law verify expands to {} cases (max {})",
                    total, max_cases
                )));
            }
        }

        let mut out = ExpandedLawCases {
            cases: Vec::with_capacity(total),
            sample_guards: Vec::with_capacity(total),
            case_givens: Vec::with_capacity(total),
        };
        let mut bindings = std::collections::HashMap::new();
        Self::expand_law_cases_rec(givens, 0, &mut bindings, when, left, right, &mut out);
        Ok(out)
    }

    /// Parse a `given` clause's type annotation.
    ///
    /// Accepts two forms:
    /// - Regular type annotation (`Int`, `List<Int>`, `Domain.Tcp.Connection`).
    /// - Canonical operation reference (`Random.int`, `Sub.Probe.answer`) —
    ///   one or more capitalized module segments followed by a lowercase
    ///   operation. Oracle/capability verification treats these as type-like
    ///   annotations whose callable signature comes from the active registry.
    fn parse_given_type_annotation(&mut self) -> Result<String, ParseError> {
        if self.canonical_operation_annotation_ahead() {
            return self.parse_qualified_ident();
        }
        self.parse_type()
    }

    /// Whether the annotation at the cursor has the unambiguous operation
    /// shape `Upper(.Upper)*.lower` and ends immediately before `=`.
    /// Looking through the complete path is essential: stopping after the
    /// first pair makes `Sub.Probe.answer` look like the type `Sub.Probe` and
    /// leaves `.answer` to become a misleading parse error.
    fn canonical_operation_annotation_ahead(&self) -> bool {
        let TokenKind::Ident(first) = &self.current().kind else {
            return false;
        };

        let mut segment_count = 1usize;
        let mut previous = first.as_str();
        let mut module_segments_are_capitalized = true;
        let mut cursor = self.pos;

        while matches!(
            self.tokens.get(cursor + 1).map(|token| &token.kind),
            Some(TokenKind::Dot)
        ) {
            let Some(Token {
                kind: TokenKind::Ident(next),
                ..
            }) = self.tokens.get(cursor + 2)
            else {
                return false;
            };
            module_segments_are_capitalized &=
                previous.chars().next().is_some_and(|c| c.is_uppercase());
            previous = next;
            segment_count += 1;
            cursor += 2;
        }

        segment_count >= 2
            && module_segments_are_capitalized
            && previous.chars().next().is_some_and(|c| c.is_lowercase())
            && matches!(
                self.tokens.get(cursor + 1).map(|token| &token.kind),
                Some(TokenKind::Assign)
            )
    }

    fn parse_verify_given(&mut self) -> Result<VerifyGiven, ParseError> {
        if !self.current_ident_is("given") {
            return Err(self.error("Expected 'given'".to_string()));
        }
        self.advance(); // given
        let name_tok = self.expect_kind(
            &TokenKind::Ident(String::new()),
            "Expected variable name after 'given'",
        )?;
        let name = match name_tok.kind {
            TokenKind::Ident(s) => s,
            _ => unreachable!(),
        };
        self.expect_exact(&TokenKind::Colon)?;
        let type_name = self.parse_given_type_annotation()?;
        self.expect_exact(&TokenKind::Assign)?;

        let domain = if self.int_range_domain_ahead() {
            let start = self.parse_signed_int_literal()?;
            self.expect_exact(&TokenKind::Dot)?;
            self.expect_exact(&TokenKind::Dot)?;
            let end = self.parse_signed_int_literal()?;
            if type_name != "Int" {
                return Err(self.error(format!(
                    "Range domain '{}'..'{}' requires given type Int, got {}",
                    start, end, type_name
                )));
            }
            if start > end {
                return Err(self.error(format!(
                    "Range domain start must be <= end, got {}..{}",
                    start, end
                )));
            }
            VerifyGivenDomain::IntRange { start, end }
        } else {
            let domain_expr = self.parse_expr()?;
            let Expr::List(values) = domain_expr.node else {
                return Err(self.error(
                    "Given domain must be list literal ([...]) or Int range (a..b)".to_string(),
                ));
            };
            VerifyGivenDomain::Explicit(crate::ast::Shared::unwrap(values))
        };

        if Self::domain_len(&domain) == 0 {
            return Err(self.error(format!(
                "given '{}' has empty domain in law verify block",
                name
            )));
        }

        Ok(VerifyGiven {
            name,
            type_name,
            domain,
        })
    }

    pub(super) fn parse_verify(&mut self) -> Result<VerifyBlock, ParseError> {
        self.expect_exact(&TokenKind::Verify)?;
        let fn_name_tok = self.expect_kind(
            &TokenKind::Ident(String::new()),
            "Expected function name in verify block",
        )?;
        let fn_name = match fn_name_tok.kind {
            TokenKind::Ident(s) => s,
            _ => unreachable!(),
        };
        let line = fn_name_tok.line;
        let mut kind = VerifyKind::Cases;
        let mut law_name = None;
        // Oracle v1: optional `trace` keyword after fn name enables
        // trace-aware assertions (`.result`, `.trace.*`, event literals).
        // Parses both `verify fn trace` (cases) and `verify fn trace law fnSpec`.
        let trace_mode = if self.current_ident_is("trace") {
            self.advance(); // trace
            true
        } else {
            false
        };
        if self.current_ident_is("law") {
            self.advance(); // law
            let law_name_tok = self.expect_kind(
                &TokenKind::Ident(String::new()),
                "Expected law name after 'law'",
            )?;
            law_name = Some(match law_name_tok.kind {
                TokenKind::Ident(s) => s,
                _ => unreachable!(),
            });
        }
        self.skip_newlines();

        let mut cases = Vec::new();
        let mut case_spans = Vec::new();
        let mut case_givens: Vec<Vec<(String, Spanned<Expr>)>> = Vec::new();
        let mut cases_givens_out: Vec<crate::ast::VerifyGiven> = Vec::new();

        if self.is_indent() {
            self.advance();
            self.skip_newlines();

            if let Some(law_name) = law_name {
                let mut givens = Vec::new();
                while self.current_ident_is("given") {
                    let given = self.parse_verify_given()?;
                    givens.push(given);
                    self.skip_newlines();
                }

                // Multiple `when` predicates compose with `Bool.and` — each
                // line tightens the world. We fold them left-to-right so
                // the runtime / proof / hostile pipelines see one
                // composite predicate they can drop cases against.
                let mut when: Option<Spanned<Expr>> = None;
                while self.current_ident_is("when") {
                    self.advance(); // when
                    let next = self.parse_expr()?;
                    self.skip_newlines();
                    when = Some(match when.take() {
                        None => next,
                        Some(prev) => {
                            let line = prev.line;
                            let bool_and = Spanned::new(
                                Expr::Attr(
                                    crate::ast::Shared::new(Spanned::new(
                                        Expr::Ident("Bool".to_string()),
                                        line,
                                    )),
                                    "and".to_string(),
                                ),
                                line,
                            );
                            Spanned::new(
                                Expr::FnCall(
                                    crate::ast::Shared::new(bool_and),
                                    crate::ast::shared::vec(vec![prev, next]),
                                ),
                                line,
                            )
                        }
                    });
                }

                let mut because = Vec::new();
                let mut using = None;
                let mut induction: Option<String> = None;
                let mut by_plan: Option<String> = None;
                let mut shrinks: Option<Vec<Spanned<Expr>>> = None;
                // Law locals remain ordinary expression shortcuts. Resolve
                // them as they are declared, including in subsequent reasons.
                let mut law_locals: Vec<(String, Spanned<Expr>)> = Vec::new();
                while self.looks_like_binding()
                    || self.current_ident_is("because")
                    || self.current_ident_is("using")
                    || self.induction_line_ahead()
                    || self.by_line_ahead()
                    || self.shrinks_line_ahead()
                {
                    if self.looks_like_binding() {
                        let name = self.expect_user_identifier(
                            "Expected binding name",
                            "law-local binding names",
                        )?;
                        self.expect_exact(&TokenKind::Assign)?;
                        let mut value = self.parse_expr()?;
                        for (local, replacement) in &law_locals {
                            substitute_ident(&mut value, local, replacement);
                        }
                        law_locals.push((name, value));
                    } else if self.current_ident_is("because") {
                        self.advance();
                        let mut reason = self.parse_expr()?;
                        for (name, value) in &law_locals {
                            substitute_ident(&mut reason, name, value);
                        }
                        because.push(reason);
                    } else if self.by_line_ahead() {
                        self.advance(); // by
                        if by_plan.is_some() {
                            return Err(self.error("A law may have only one 'by' line".to_string()));
                        }
                        if induction.is_some() {
                            return Err(self.error(
                                "A law with a 'by' line gets its whole proof from the plan; it cannot also name an 'induction'"
                                    .to_string(),
                            ));
                        }
                        by_plan = Some(self.parse_qualified_ident()?);
                    } else if self.induction_line_ahead() {
                        self.advance(); // induction
                        if by_plan.is_some() {
                            return Err(self.error(
                                "A law with a 'by' line gets its whole proof from the plan; it cannot also name an 'induction'"
                                    .to_string(),
                            ));
                        }
                        if induction.is_some() {
                            return Err(
                                self.error("A law may have only one 'induction' line".to_string())
                            );
                        }
                        let name = self.expect_user_identifier(
                            "Expected a given name after 'induction'",
                            "induction givens",
                        )?;
                        if !givens.iter().any(|g: &VerifyGiven| g.name == name) {
                            let names: Vec<&str> = givens.iter().map(|g| g.name.as_str()).collect();
                            return Err(self.error(format!(
                                "'induction {name}' must name one of the law's givens ({})",
                                names.join(", ")
                            )));
                        }
                        induction = Some(name);
                    } else if self.shrinks_line_ahead() {
                        self.advance();
                        if shrinks.is_some() {
                            return Err(self.error(
                                "A termination law may have only one 'shrinks' clause".to_string(),
                            ));
                        }
                        let mut entries = Vec::new();
                        if self.is_newline() {
                            self.skip_newlines();
                            self.expect_exact(&TokenKind::Indent)?;
                            self.skip_newlines();
                            while !self.is_dedent() && !self.is_eof() {
                                entries.push(self.parse_expr()?);
                                if !self.is_newline() && !self.is_dedent() && !self.is_eof() {
                                    return Err(self.error(
                                        "Each 'shrinks' entry must be on its own line".to_string(),
                                    ));
                                }
                                self.skip_newlines();
                            }
                            self.expect_exact(&TokenKind::Dedent)?;
                        } else {
                            entries.push(self.parse_expr()?);
                        }
                        if entries.is_empty() {
                            return Err(self.error(
                                "'shrinks' must contain at least one expression".to_string(),
                            ));
                        }
                        shrinks = Some(entries);
                    } else {
                        self.advance();
                        if using.is_some() {
                            return Err(
                                self.error("A law may have only one 'using' list".to_string())
                            );
                        }
                        self.expect_exact(&TokenKind::LBracket)?;
                        self.skip_formatting();
                        let mut names = Vec::new();
                        while !self.check_exact(&TokenKind::RBracket) {
                            let mut name = self
                                .expect_user_identifier("Expected law name", "law dependencies")?;
                            while self.check_exact(&TokenKind::Dot) {
                                self.advance();
                                name.push('.');
                                name.push_str(&self.expect_user_identifier(
                                    "Expected law name after '.'",
                                    "law dependencies",
                                )?);
                            }
                            if !name.contains('.') || names.contains(&name) {
                                return Err(self.error(
                                    "'using' requires distinct function.law names".to_string(),
                                ));
                            }
                            names.push(name);
                            self.skip_formatting();
                            if !self.check_exact(&TokenKind::Comma) {
                                break;
                            }
                            self.advance();
                            self.skip_formatting();
                        }
                        self.expect_exact(&TokenKind::RBracket)?;
                        using = Some(names);
                    }
                    self.skip_newlines();
                }

                if by_plan.is_some() && !because.is_empty() {
                    return Err(self.error(
                        "A law with a 'by' line gets its whole proof from the plan; it cannot also have 'because' lines"
                            .to_string(),
                    ));
                }
                if shrinks.is_some()
                    && (!because.is_empty()
                        || using.is_some()
                        || induction.is_some()
                        || by_plan.is_some()
                        || !law_locals.is_empty())
                {
                    return Err(self.error(
                        "A 'shrinks' termination law cannot also use law locals, 'because', 'using', 'induction', or 'by'"
                            .to_string(),
                    ));
                }
                if givens.is_empty() && shrinks.is_none() {
                    return Err(self.error(
                        "Law verify block must contain at least one 'given' line".to_string(),
                    ));
                }
                let law_start_line = self.current().line;
                let law_start_col = self.current().col;
                let mut left = if shrinks.is_some() {
                    Spanned::bare(Expr::Literal(Literal::Unit))
                } else {
                    self.parse_expr()?
                };
                // Claim form: `lhs => rhs` (Yields — an operational equation) OR
                // `P holds` (Holds — the Bool predicate `P` is true, sugar for
                // `P => true`). Both lower to the same `lhs`/`rhs` pair, so the
                // downstream case-expansion and codegen are unchanged.
                let mut right = if shrinks.is_some() {
                    Spanned::bare(Expr::Literal(Literal::Unit))
                } else if self.current_ident_is("holds") {
                    self.advance(); // holds
                    Spanned::bare(Expr::Literal(Literal::Bool(true)))
                } else {
                    self.expect_exact(&TokenKind::FatArrow)?;
                    self.skip_formatting();
                    self.parse_expr()?
                };

                // Substitute locals into the single assertion.
                for (name, value) in &law_locals {
                    substitute_ident(&mut left, name, value);
                    substitute_ident(&mut right, name, value);
                }
                let law_end_line = self.current().line;
                let law_end_col = self.current().col;
                self.skip_newlines();

                if !self.is_dedent() && !self.is_eof() {
                    return Err(self.error(
                        "Law verify block must contain exactly one assertion line (lhs => rhs)"
                            .to_string(),
                    ));
                }

                let ExpandedLawCases {
                    cases: expanded_cases,
                    sample_guards,
                    case_givens: expanded_givens,
                } = if shrinks.is_some() {
                    ExpandedLawCases {
                        cases: Vec::new(),
                        sample_guards: Vec::new(),
                        case_givens: Vec::new(),
                    }
                } else {
                    self.expand_law_cases(&fn_name, &givens, when.as_ref(), &left, &right)?
                };
                // All generated cases share the law assertion's span
                let law_span = SourceSpan {
                    line: law_start_line,
                    col: law_start_col,
                    end_line: law_end_line,
                    end_col: law_end_col,
                };
                case_spans = vec![law_span; expanded_cases.len()];
                case_givens = expanded_givens;
                cases = expanded_cases;
                kind = VerifyKind::Law(Box::new(VerifyLaw {
                    name: law_name,
                    givens,
                    when,
                    because,
                    using,
                    induction,
                    by_plan,
                    shrinks,
                    lhs: left,
                    rhs: right,
                    sample_guards,
                }));
            } else {
                // Cases-form blocks may declare `given` clauses at the
                // top. Besides ordinary value domains, an operation-shaped
                // annotation (`Hash160.digest`, `Random.int`) installs the
                // selected Aver fn as that operation's verify-time stub.
                // This works for plain result cases as well as trace cases;
                // trace controls projections, not provider binding.
                let mut cases_givens: Vec<crate::ast::VerifyGiven> = Vec::new();
                let mut local_bindings: Vec<(String, Spanned<Expr>)> = Vec::new();
                while self.current_ident_is("given") {
                    cases_givens.push(self.parse_verify_given()?);
                    self.skip_newlines();
                }
                if trace_mode {
                    // Oracle v1: local bindings in verify-trace block —
                    // `expect = rnd(BranchPath.root, 0, 1, 6)`. Parsed as
                    // `name = expr` lines between `given` clauses and
                    // case assertions. Substituted into each case's LHS
                    // / RHS at plan-build time.
                    while let TokenKind::Ident(_) = &self.current().kind {
                        // Must be a binding `name = expr`, not a case
                        // assertion `expr => expr`. Peek ahead for `=`
                        // before the FatArrow / end-of-line.
                        if !self.looks_like_binding() {
                            break;
                        }
                        let name_tok = self.expect_kind(
                            &TokenKind::Ident(String::new()),
                            "Expected binding name",
                        )?;
                        let name = match name_tok.kind {
                            TokenKind::Ident(s) => s,
                            _ => unreachable!(),
                        };
                        self.expect_exact(&TokenKind::Assign)?;
                        let expr = self.parse_expr()?;
                        local_bindings.push((name, expr));
                        self.skip_newlines();
                    }
                }

                while !self.is_dedent() && !self.is_eof() {
                    if self.is_newline() {
                        self.advance();
                        continue;
                    }

                    let start_line = self.current().line;
                    let start_col = self.current().col;
                    let left = self.parse_expr()?;
                    // Misplaced local binding (verify-trace only):
                    // `name = expr` inside the cases area parses `name`
                    // as the case LHS and then chokes on `=` where it
                    // expects `=>`. The raw "Expected '=>', found '='"
                    // message doesn't tell the user what to do. Detect
                    // the shape and surface a pointed repair.
                    if trace_mode && matches!(self.current().kind, TokenKind::Assign) {
                        return Err(self.error(
                            "verify-trace local bindings (`name = expr`) must come before \
                             any `lhs => rhs` case. Move this binding above the cases, \
                             then reference it by name in the cases."
                                .to_string(),
                        ));
                    }
                    self.expect_exact(&TokenKind::FatArrow)?;
                    // Oracle v1: allow the RHS to wrap to the next (indented) line.
                    // Long event-literal records (Http responses, nested records)
                    // don't fit on one line. COUNT the net INDENT depth crossed to
                    // reach the RHS so exactly the matching DEDENT(s) can be consumed
                    // AFTER it (below) — otherwise a wrapped RHS's closing DEDENT is
                    // taken as the end of the whole case block, and every case after a
                    // wrapped one is orphaned (parsed at the top level, surfacing a
                    // cryptic "expected expression, found '=>'" on the next case).
                    // Same-line RHS crosses no INDENT, so the depth is 0 and the post
                    // logic is a no-op — byte-identical to before for unwrapped cases.
                    let mut wrap_depth = 0i32;
                    loop {
                        match self.current().kind {
                            TokenKind::Indent => wrap_depth += 1,
                            TokenKind::Dedent => wrap_depth -= 1,
                            TokenKind::Newline => {}
                            _ => break,
                        }
                        self.advance();
                    }
                    let right = self.parse_expr()?;
                    // Span ends at the RHS (capture before skipping trailing
                    // formatting, which would otherwise point the span at the next
                    // case's start).
                    let end_line = self.current().line;
                    let end_col = self.current().col;
                    self.skip_newlines();
                    // Consume the DEDENT(s) that close the wrap; a further DEDENT that
                    // ends the case block is left for the loop's `is_dedent` check.
                    while wrap_depth > 0 && matches!(self.current().kind, TokenKind::Dedent) {
                        self.advance();
                        wrap_depth -= 1;
                    }
                    cases.push((left, right));
                    case_spans.push(SourceSpan {
                        line: start_line,
                        col: start_col,
                        end_line,
                        end_col,
                    });
                    self.skip_newlines();
                }

                // Oracle v1: cartesian expand explicit cases × given
                // domains. A user-written case list of M entries with
                // K givens whose domain sizes are [n_1, …, n_K] gets
                // M·Π n_k expanded cases, each carrying its own per-
                // given binding snapshot. This matches the law-form
                // expansion rule and lets a single verify block cover
                // multiple stub combinations (happy / error / edge).
                // Locals substitute first inside each expansion because
                // they may reference given names (e.g.
                // `expect = rnd(root, 0, 1, 6)`).
                if cases_givens.iter().any(|g| {
                    matches!(
                        &g.domain,
                        crate::ast::VerifyGivenDomain::Explicit(_)
                            | crate::ast::VerifyGivenDomain::IntRange { .. }
                    )
                }) {
                    let max_cases = self.verify_max_cases_for(&fn_name);
                    let mut total = cases.len();
                    for g in &cases_givens {
                        let len = Self::domain_len(&g.domain);
                        if len == 0 {
                            return Err(self.error(format!(
                                "given '{}' has empty domain in cases-form verify block",
                                g.name
                            )));
                        }
                        // A product that overflows `usize` is past the ceiling
                        // by any reading, and the ceiling it is past is this
                        // block's own — never the compiled-in one.
                        total = total.checked_mul(len).ok_or_else(|| {
                            self.error(format!(
                                "verify block expands to too many cases (> {})",
                                max_cases
                            ))
                        })?;
                    }
                    if total > max_cases {
                        return Err(self.error(format!(
                            "verify block expands to {} cases (max {})",
                            total, max_cases
                        )));
                    }

                    let original_cases = std::mem::take(&mut cases);
                    let original_spans = std::mem::take(&mut case_spans);
                    let original_locals = local_bindings.clone();
                    let mut expanded_cases: Vec<(Spanned<Expr>, Spanned<Expr>)> =
                        Vec::with_capacity(total);
                    let mut expanded_spans: Vec<SourceSpan> = Vec::with_capacity(total);
                    let mut expanded_case_givens: Vec<Vec<(String, Spanned<Expr>)>> =
                        Vec::with_capacity(total);

                    #[allow(clippy::too_many_arguments)]
                    fn expand_one(
                        givens: &[crate::ast::VerifyGiven],
                        idx: usize,
                        bindings: &mut std::collections::HashMap<String, Spanned<Expr>>,
                        base_left: &Spanned<Expr>,
                        base_right: &Spanned<Expr>,
                        base_span: &SourceSpan,
                        locals: &[(String, Spanned<Expr>)],
                        out_cases: &mut Vec<(Spanned<Expr>, Spanned<Expr>)>,
                        out_spans: &mut Vec<SourceSpan>,
                        out_givens: &mut Vec<Vec<(String, Spanned<Expr>)>>,
                    ) {
                        if idx == givens.len() {
                            let mut left =
                                super::blocks::Parser::substitute_expr(base_left, bindings);
                            let mut right =
                                super::blocks::Parser::substitute_expr(base_right, bindings);
                            for (name, value) in locals {
                                // Substitute bindings into the local's value
                                // first (locals may reference givens).
                                let mut resolved_value = value.clone();
                                for (g_name, g_val) in bindings.iter() {
                                    substitute_ident(&mut resolved_value, g_name, g_val);
                                }
                                substitute_ident(&mut left, name, &resolved_value);
                                substitute_ident(&mut right, name, &resolved_value);
                            }
                            out_cases.push((left, right));
                            out_spans.push(base_span.clone());
                            out_givens.push(
                                givens
                                    .iter()
                                    .filter_map(|g| {
                                        bindings.get(&g.name).map(|e| (g.name.clone(), e.clone()))
                                    })
                                    .collect(),
                            );
                            return;
                        }
                        let given = &givens[idx];
                        for value in super::blocks::Parser::domain_values(&given.domain) {
                            bindings.insert(given.name.clone(), value);
                            expand_one(
                                givens,
                                idx + 1,
                                bindings,
                                base_left,
                                base_right,
                                base_span,
                                locals,
                                out_cases,
                                out_spans,
                                out_givens,
                            );
                            bindings.remove(&given.name);
                        }
                    }

                    for ((base_left, base_right), base_span) in
                        original_cases.iter().zip(original_spans.iter())
                    {
                        let mut bindings = std::collections::HashMap::new();
                        expand_one(
                            &cases_givens,
                            0,
                            &mut bindings,
                            base_left,
                            base_right,
                            base_span,
                            &original_locals,
                            &mut expanded_cases,
                            &mut expanded_spans,
                            &mut expanded_case_givens,
                        );
                    }

                    cases = expanded_cases;
                    case_spans = expanded_spans;
                    case_givens = expanded_case_givens;
                    cases_givens_out = cases_givens.clone();
                    local_bindings.clear();
                } else if !local_bindings.is_empty() {
                    // No multi-value givens: legacy path, just
                    // substitute locals (keeps tests green).
                    for (left, right) in cases.iter_mut() {
                        for (name, value) in &local_bindings {
                            substitute_ident(left, name, value);
                            substitute_ident(right, name, value);
                        }
                    }
                }

                // Per-case given bindings fallback for the verify
                // runner: expansion above only kicks in when a given
                // has Explicit or IntRange domain. For any other shape
                // (or if `cases_givens` is empty after expansion
                // cleared it), layer given-bound first-value bindings
                // on top of each case.
                if !cases_givens.is_empty() && case_givens.is_empty() {
                    let per_case_bindings: Vec<(String, Spanned<Expr>)> = cases_givens
                        .iter()
                        .filter_map(|g| match &g.domain {
                            crate::ast::VerifyGivenDomain::Explicit(vs) => {
                                vs.first().map(|v| (g.name.clone(), v.clone()))
                            }
                            _ => None,
                        })
                        .collect();
                    case_givens = vec![per_case_bindings; cases.len()];
                    cases_givens_out = cases_givens.clone();
                }
                if cases_givens_out.is_empty() && !cases_givens.is_empty() {
                    cases_givens_out = cases_givens;
                }
            }

            if self.is_dedent() {
                self.advance();
            }
        } else if law_name.is_some() {
            return Err(self.error("Law verify block requires an indented block body".to_string()));
        }

        debug_assert_eq!(cases.len(), case_spans.len());
        let case_hostile_origins = vec![false; cases.len()];
        let case_hostile_profiles = vec![Vec::new(); cases.len()];
        let case_reverse_order = vec![false; cases.len()];
        let case_ids = (0..cases.len())
            .map(|case_index| {
                Some(crate::ast::VerifyCaseId {
                    block_line: line,
                    case_index,
                    explanation_index: None,
                })
            })
            .collect();
        Ok(VerifyBlock {
            process_verification: None,
            fn_name,
            line,
            cases,
            case_spans,
            case_ids,
            case_givens,
            case_hostile_origins,
            case_hostile_profiles,
            case_reverse_order,
            kind,
            trace: trace_mode,
            cases_givens: cases_givens_out,
        })
    }

    // -------------------------------------------------------------------------
    // Decision block
    // -------------------------------------------------------------------------
    pub(super) fn parse_decision(&mut self) -> Result<DecisionBlock, ParseError> {
        let line = self.current().line;
        self.expect_exact(&TokenKind::Decision)?;
        let name = self.expect_user_identifier("Expected decision name", "decision names")?;
        self.skip_newlines();

        let mut date = String::new();
        let mut reason = String::new();
        let mut chosen = Spanned::bare(DecisionImpact::Semantic(String::new()));
        let mut rejected = Vec::new();
        let mut impacts = Vec::new();
        let mut author = None;

        if self.is_indent() {
            self.advance();
            self.skip_newlines();

            while !self.is_dedent() && !self.is_eof() {
                if self.is_newline() {
                    self.advance();
                    continue;
                }

                let field_tok = self.expect_kind(
                    &TokenKind::Ident(String::new()),
                    "Expected decision field name",
                )?;
                let field_name = match field_tok.kind {
                    TokenKind::Ident(s) => s,
                    _ => unreachable!(),
                };

                self.expect_exact(&TokenKind::Assign)?;
                match field_name.as_str() {
                    "date" => {
                        if let TokenKind::Str(s) = self.current().kind.clone() {
                            date = s;
                            self.advance();
                        } else {
                            return Err(
                                self.error("Expected string value for decision 'date'".to_string())
                            );
                        }
                        self.skip_newlines();
                    }
                    "reason" => {
                        self.skip_newlines();
                        reason = self.parse_multiline_text()?;
                    }
                    "chosen" => {
                        chosen = self.parse_decision_ref("chosen")?;
                        self.skip_newlines();
                    }
                    "rejected" => {
                        rejected = self.parse_decision_refs_list("rejected")?;
                        self.skip_newlines();
                    }
                    "impacts" => {
                        impacts = self.parse_decision_refs_list("impacts")?;
                        self.skip_newlines();
                    }
                    "author" => {
                        if let TokenKind::Str(s) = self.current().kind.clone() {
                            author = Some(s);
                            self.advance();
                        } else {
                            return Err(self
                                .error("Expected string value for decision 'author'".to_string()));
                        }
                        self.skip_newlines();
                    }
                    _ => {
                        return Err(self.error(format!(
                            "Unknown decision field '{}'. Allowed: date, reason, chosen, rejected, impacts, author",
                            field_name
                        )));
                    }
                }
            }

            if self.is_dedent() {
                self.advance();
            }
        }

        Ok(DecisionBlock {
            name,
            line,
            date,
            reason,
            chosen,
            rejected,
            impacts,
            author,
        })
    }

    pub(super) fn parse_multiline_text(&mut self) -> Result<String, ParseError> {
        let mut parts = Vec::new();

        if self.is_indent() {
            self.advance();
            self.skip_newlines();

            while !self.is_dedent() && !self.is_eof() {
                match self.current().kind.clone() {
                    TokenKind::Str(s) => {
                        parts.push(s);
                        self.advance();
                    }
                    TokenKind::Newline => {
                        self.advance();
                    }
                    _ => break,
                }
            }

            if self.is_dedent() {
                self.advance();
            }
        }

        Ok(parts.join(" "))
    }

    pub(super) fn parse_inline_string_with_continuations(&mut self) -> Result<String, ParseError> {
        if let TokenKind::Str(first) = self.current().kind.clone() {
            let mut parts = vec![first];
            self.advance();
            let checkpoint = self.pos;
            self.skip_newlines();
            if self.is_indent() {
                let tail = self.parse_multiline_text()?;
                if !tail.is_empty() {
                    parts.push(tail);
                }
            } else {
                self.pos = checkpoint;
            }

            return Ok(parts.join(" "));
        }

        Err(self.error("Expected string literal".to_string()))
    }

    pub(super) fn parse_inline_or_block_text(&mut self) -> Result<String, ParseError> {
        if matches!(self.current().kind, TokenKind::Str(_)) {
            return self.parse_inline_string_with_continuations();
        }

        self.skip_newlines();
        self.parse_multiline_text()
    }

    fn parse_decision_ref(
        &mut self,
        field_name: &str,
    ) -> Result<Spanned<DecisionImpact>, ParseError> {
        let line = self.current().line;
        match self.current().kind.clone() {
            TokenKind::Ident(s) => {
                self.advance();
                let sym = self.collect_dotted_name(s);
                Ok(Spanned::new(DecisionImpact::Symbol(sym), line))
            }
            TokenKind::Str(s) => {
                self.advance();
                Ok(Spanned::new(DecisionImpact::Semantic(s), line))
            }
            _ => Err(self.error(format!(
                "Expected identifier or string value for decision '{}'",
                field_name
            ))),
        }
    }

    fn parse_decision_refs_list(
        &mut self,
        field_name: &str,
    ) -> Result<Vec<Spanned<DecisionImpact>>, ParseError> {
        let mut items = Vec::new();

        if self.check_exact(&TokenKind::LBracket) {
            self.advance();
            while !self.check_exact(&TokenKind::RBracket) && !self.is_eof() {
                let line = self.current().line;
                match self.current().kind.clone() {
                    TokenKind::Ident(s) => {
                        self.advance();
                        let sym = self.collect_dotted_name(s);
                        items.push(Spanned::new(DecisionImpact::Symbol(sym), line));
                    }
                    TokenKind::Str(s) => {
                        items.push(Spanned::new(DecisionImpact::Semantic(s), line));
                        self.advance();
                    }
                    TokenKind::Comma => {
                        self.advance();
                    }
                    _ => {
                        return Err(self.error(format!(
                            "Expected identifier or string in decision '{}' list",
                            field_name
                        )));
                    }
                }
            }
            self.expect_exact(&TokenKind::RBracket)?;
        } else {
            return Err(self.error("Expected '[' to start list".to_string()));
        }

        Ok(items)
    }

    /// Consume `.Ident` suffixes after an initial identifier to build `"Foo.Bar.Baz"`.
    fn collect_dotted_name(&mut self, prefix: String) -> String {
        let mut name = prefix;
        while self.check_exact(&TokenKind::Dot) {
            self.advance();
            if let TokenKind::Ident(s) = self.current().kind.clone() {
                name.push('.');
                name.push_str(&s);
                self.advance();
            } else {
                break;
            }
        }
        name
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bare(e: Expr) -> Spanned<Expr> {
        Spanned::new(e, 1)
    }

    fn int(n: i64) -> Spanned<Expr> {
        bare(Expr::Literal(Literal::Int(n)))
    }

    fn ident(s: &str) -> Spanned<Expr> {
        bare(Expr::Ident(s.to_string()))
    }

    #[test]
    fn substitute_ident_respects_pattern_shadowing_constructor() {
        // let x = 1; match Option.Some(2) { Option.Some(x) -> x, None -> 0 }
        // The pattern arm binds `x` to 2, so the outer `x = 1`
        // substitution must NOT rewrite `x` in that arm's body.
        let mut expr = bare(Expr::Match {
            subject: crate::ast::Shared::new(bare(Expr::Constructor(
                "Option.Some".to_string(),
                Some(crate::ast::Shared::new(int(2))),
            ))),
            arms: crate::ast::shared::vec(vec![
                MatchArm {
                    pattern: Pattern::Constructor("Option.Some".to_string(), vec!["x".to_string()]),
                    body: crate::ast::Shared::new(ident("x")),
                    binding_slots: std::sync::OnceLock::new(),
                },
                MatchArm {
                    pattern: Pattern::Constructor("Option.None".to_string(), vec![]),
                    body: crate::ast::Shared::new(int(0)),
                    binding_slots: std::sync::OnceLock::new(),
                },
            ]),
        });
        substitute_ident(&mut expr, "x", &int(1));
        let Expr::Match { arms, .. } = &expr.node else {
            panic!("expected match");
        };
        // The Some(x) arm body must still be `Ident("x")`, not `Literal(1)`.
        match &arms[0].body.node {
            Expr::Ident(s) => assert_eq!(s, "x"),
            other => panic!(
                "pattern-bound x was clobbered by outer substitution: {:?}",
                other
            ),
        }
    }

    #[test]
    fn substitute_ident_still_rewrites_non_shadowed_arm() {
        // match Option.Some(2) { Option.Some(_) -> x, _ -> 0 }
        // None arm binds nothing; outer `x` should be rewritten there.
        let mut expr = bare(Expr::Match {
            subject: crate::ast::Shared::new(bare(Expr::Constructor(
                "Option.Some".to_string(),
                Some(crate::ast::Shared::new(int(2))),
            ))),
            arms: crate::ast::shared::vec(vec![
                MatchArm {
                    pattern: Pattern::Wildcard,
                    body: crate::ast::Shared::new(ident("x")),
                    binding_slots: std::sync::OnceLock::new(),
                },
                MatchArm {
                    pattern: Pattern::Constructor("Option.None".to_string(), vec![]),
                    body: crate::ast::Shared::new(ident("x")),
                    binding_slots: std::sync::OnceLock::new(),
                },
            ]),
        });
        substitute_ident(&mut expr, "x", &int(7));
        let Expr::Match { arms, .. } = &expr.node else {
            panic!("expected match");
        };
        for arm in arms {
            assert!(
                matches!(&arm.body.node, Expr::Literal(Literal::Int(7))),
                "non-shadowing arm body should be substituted; got {:?}",
                arm.body.node
            );
        }
    }

    #[test]
    fn substitute_expr_respects_pattern_shadowing_tuple() {
        // match (1, 2) { (a, b) -> a + b }
        // Outer `a = 99` must NOT overwrite the pattern's a.
        let input = bare(Expr::Match {
            subject: crate::ast::Shared::new(bare(Expr::Tuple(crate::ast::shared::vec(vec![
                int(1),
                int(2),
            ])))),
            arms: crate::ast::shared::vec(vec![MatchArm {
                pattern: Pattern::Tuple(vec![
                    Pattern::Ident("a".to_string()),
                    Pattern::Ident("b".to_string()),
                ]),
                body: crate::ast::Shared::new(bare(Expr::BinOp(
                    BinOp::Add,
                    crate::ast::Shared::new(ident("a")),
                    crate::ast::Shared::new(ident("b")),
                ))),
                binding_slots: std::sync::OnceLock::new(),
            }]),
        });
        let mut bindings = std::collections::HashMap::new();
        bindings.insert("a".to_string(), int(99));
        let out = Parser::substitute_expr(&input, &bindings);
        let Expr::Match { arms, .. } = &out.node else {
            panic!("expected match");
        };
        let Expr::BinOp(_, left, _) = &arms[0].body.node else {
            panic!("expected BinOp body");
        };
        assert!(
            matches!(&left.node, Expr::Ident(s) if s == "a"),
            "pattern-bound `a` shadowed outer binding but substitute_expr \
             clobbered it: {:?}",
            left.node
        );
    }
}
