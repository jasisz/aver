#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

/// The kernel's verdict on one step script.
#[inline(always)]
pub fn verdict(text @ _: AverStr) -> Result<AverStr, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::verdict::verdict(text)
}

/// Check a termination proof and its complete citation closure.
#[inline(always)]
pub fn terminationCitations(
    text @ _: AverStr,
    mut evidence @ _: aver_rt::AverList<AverStr>,
) -> Result<AverStr, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::citations::check(text, evidence)
}

/// The producer can ask for goals; acceptance always reconstructs them again.
pub fn jointGoals(text @ _: AverStr) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let s @ _ = {
        let __arg6 @ _ = crate::proof_kernel::aver_generated::kernel::sexp::readAll(text)?;
        crate::proof_kernel::aver_generated::kernel::decode::script(&__arg6)
    }?;
    {
        let __t = &s.proof;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PJoint(
                __root_fields,
            ) => {
                let root = __root_fields.0.clone();
                let results = &__root_fields.1;
                let proofs = __root_fields.2.clone();
                let evidence = __root_fields.3.clone();
                {
                    let __arg7 @ _ = crate::proof_kernel::aver_generated::kernel::joint::goals(
                        &s, root, results,
                    )?;
                    goalTexts(&__arg7)
                }
            }
            _ => Err(::aver_rt::str_lit!("expected a joint request")),
        }
    }
}

/// The hypotheses each claim of a measure induction may cite, for the producer to search with; acceptance always reconstructs them again.
pub fn measureHypotheses(
    text @ _: AverStr,
) -> Result<aver_rt::AverList<aver_rt::AverList<AverStr>>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let s @ _ = {
        let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::sexp::readAll(text)?;
        crate::proof_kernel::aver_generated::kernel::decode::script(&__arg3)
    }?;
    {
        let __t = &s.proof;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PMeasure(
                __claims_fields,
            ) => {
                let claims = &__claims_fields.0;
                Ok({
                    let __arg4 @ _ =
                        crate::proof_kernel::aver_generated::kernel::measure::hypotheses(
                            &s, claims,
                        )?;
                    hypothesisTexts(&__arg4)
                })
            }
            _ => Err(::aver_rt::str_lit!("expected a measure induction")),
        }
    }
}

#[inline(always)]
pub fn hypothesisTexts(
    lss @ _: &aver_rt::AverList<
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    >,
) -> aver_rt::AverList<aver_rt::AverList<AverStr>> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = lss;
        match aver_rt::list_uncons(__list_subject) {
            Some((ls, rest)) => {
                aver_rt::AverList::prepend_owned(lawTexts(ls), hypothesisTexts(&rest))
            }
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn lawTexts(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b = {
                                                    let mut __b = {
                                                        let mut __b = {
                                                            let mut __b =
                                                                aver_rt::Buffer::with_capacity(
                                                                    90usize,
                                                                );
                                                            __b.push_str(&::aver_rt::str_lit!("("));
                                                            __b
                                                        };
                                                        __b.push_display(&(l.key));
                                                        __b
                                                    };
                                                    __b.push_str(&::aver_rt::str_lit!(" ("));
                                                    __b
                                                };
                                                __b.push_display(
                                                    &(aver_rt::string_join(
                                                        &givenTexts(&l.givens),
                                                        &::aver_rt::str_lit!(" "),
                                                    )),
                                                );
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(") ("));
                                            __b
                                        };
                                        __b.push_display(
                                            &(aver_rt::string_join(
                                                &termTexts(&l.premise),
                                                &::aver_rt::str_lit!(" "),
                                            )),
                                        );
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(") "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        &l.lhs,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(&l.rhs)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                lawTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn goalTexts(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, rest)) => Ok(aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b = {
                                                    let mut __b =
                                                        aver_rt::Buffer::with_capacity(73usize);
                                                    __b.push_str(&::aver_rt::str_lit!("("));
                                                    __b
                                                };
                                                __b.push_display(&(l.key));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" ("));
                                            __b
                                        };
                                        __b.push_display(
                                            &(aver_rt::string_join(
                                                &givenTexts(&l.givens),
                                                &::aver_rt::str_lit!(" "),
                                            )),
                                        );
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(") ("));
                                    __b
                                };
                                __b.push_display(
                                    &(aver_rt::string_join(
                                        &termTexts(&l.premise),
                                        &::aver_rt::str_lit!(" "),
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(") "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(&l.lhs)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                goalTexts(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn givenTexts(
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = gs;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                    __b.push_str(&::aver_rt::str_lit!("("));
                                    __b
                                };
                                __b.push_display(&(g.name));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(&g.ty)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                givenTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn termTexts(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::wire::termText(t),
                termTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}
