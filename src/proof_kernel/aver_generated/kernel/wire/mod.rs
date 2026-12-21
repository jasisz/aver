#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

/// The goal a step script states, its proof left out. A goal the compiler poses has no hypotheses: the law's `when` stays its premise.
pub fn goal(
    text @ _: AverStr,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Goal, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    Ok({
        let __arg2 @ _ = {
            let __arg1 @ _ = crate::proof_kernel::aver_generated::kernel::sexp::readAll(text)?;
            crate::proof_kernel::aver_generated::kernel::decode::script(&__arg1)
        }?;
        crate::proof_kernel::aver_generated::kernel::wire::goalOf(&__arg2)
    })
}

/// The goal of a read script: everything but its proof, no hypotheses yet, each given listed by what its type is.
#[inline(always)]
pub fn goalOf(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> crate::proof_kernel::aver_generated::kernel::proof::Goal {
    crate::proof_kernel::cancel_checkpoint();
    let __arg1 @ _ = aver_rt::Counted::new(
        crate::proof_kernel::aver_generated::kernel::proof::Goal__Fields {
            __count: aver_rt::Count::new(),
            obligation: crate::proof_kernel::aver_generated::kernel::proof::Law {
                givens: aver_rt::AverList::empty(),
                ..s.obligation.clone()
            },
            finite: aver_rt::AverList::empty(),
            lists: aver_rt::AverList::empty(),
            ints: aver_rt::AverList::empty(),
            defs: s.defs.clone(),
            consts: s.consts.clone(),
            sums: s.sums.clone(),
            recs: s.recs.clone(),
            laws: s.laws.clone(),
            facts: s.facts.clone(),
            hyps: aver_rt::AverList::empty(),
        },
    );
    crate::proof_kernel::aver_generated::kernel::wire::withGivens(__arg1, &s.obligation.givens)
}

/// The goal with these givens after its own, in order.
#[inline(always)]
pub fn withGivens(
    mut g0 @ _: crate::proof_kernel::aver_generated::kernel::proof::Goal,
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
) -> crate::proof_kernel::aver_generated::kernel::proof::Goal {
    let mut __hold1: aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::term::TypedVar,
    > = <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>>::empty();
    let mut gs @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::term::TypedVar,
    > = gs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = gs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((g, rest)) => {
                    let __tco0 =
                        crate::proof_kernel::aver_generated::kernel::wire::withGiven(&g0, g);
                    let __tco1 = rest;
                    g0 = __tco0;
                    match __tco1 {
                        aver_rt::ListRest::Lent(__rest) => {
                            gs = __rest;
                        }
                        aver_rt::ListRest::Owned(__rest) => {
                            __hold1 = __rest;
                            gs = &__hold1;
                        }
                        aver_rt::ListRest::Next => {
                            if ::core::ptr::eq(gs, &__hold1) {
                                aver_rt::list_step_rest(&mut __hold1);
                            } else {
                                __hold1 = aver_rt::list_rest(gs);
                            }
                            gs = &__hold1;
                        }
                    }
                    continue;
                }
                None => {
                    return g0;
                }
            }
        }
    }
}

/// The goal with one more given, also listed among its list, Int or finite givens when its type is one of those: the views a plan reads to choose a split.
pub fn withGiven(
    g0 @ _: &crate::proof_kernel::aver_generated::kernel::proof::Goal,
    g @ _: &crate::proof_kernel::aver_generated::kernel::term::TypedVar,
) -> crate::proof_kernel::aver_generated::kernel::proof::Goal {
    crate::proof_kernel::cancel_checkpoint();
    let base @ _ = {
        let __field0 = crate::proof_kernel::aver_generated::kernel::proof::Law {
            givens: aver_rt::AverList::concat(
                &g0.obligation.givens.clone(),
                &aver_rt::AverList::prepend_owned(g.clone(), aver_rt::AverList::empty()),
            ),
            ..g0.obligation.clone()
        };
        let mut __record0 = aver_rt::Counted::into_box(g0.clone());
        __record0.obligation = __field0;
        aver_rt::Counted::from_box(__record0)
    };
    {
        let __subject = (g.ty.clone(), {
            let __arg5 @ _ = Box::new(
                crate::proof_kernel::aver_generated::kernel::types::TyEnv__Fields {
                    vars: aver_rt::AverList::empty(),
                    defs: aver_rt::AverList::empty(),
                    consts: aver_rt::AverList::empty(),
                    sums: g0.sums.clone(),
                    recs: g0.recs.clone(),
                    sigs: aver_rt::AverList::empty(),
                },
            );
            {
                let __arg6 @ _ = <aver_rt::AverList<AverStr>>::empty();
                crate::proof_kernel::aver_generated::kernel::types::finOf(&g.ty, &__arg5, __arg6)
            }
        });
        {
            let __t = __subject;
            match (__t.0.view(), &__t.1) {
                (
                    crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyList(__e_fields),
                    _,
                ) => {
                    let e = __e_fields.0.clone();
                    {
                        let mut __record0 = aver_rt::Counted::into_box(base);
                        __record0.lists = aver_rt::AverList::concat(
                            &__record0.lists,
                            &aver_rt::AverList::prepend_owned(
                                g.name.clone(),
                                aver_rt::AverList::empty(),
                            ),
                        );
                        aver_rt::Counted::from_box(__record0)
                    }
                }
                (crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyInt, _) => {
                    let mut __record0 = aver_rt::Counted::into_box(base);
                    __record0.ints = aver_rt::AverList::concat(
                        &__record0.ints,
                        &aver_rt::AverList::prepend_owned(
                            g.name.clone(),
                            aver_rt::AverList::empty(),
                        ),
                    );
                    aver_rt::Counted::from_box(__record0)
                }
                (_, Some(f)) => {
                    let mut __record0 = aver_rt::Counted::into_box(base);
                    __record0.finite = aver_rt::AverList::concat(
                        &__record0.finite,
                        &aver_rt::AverList::prepend_owned(
                            crate::proof_kernel::aver_generated::kernel::proof::Given {
                                name: g.name.clone(),
                                fin: f.clone(),
                            },
                            aver_rt::AverList::empty(),
                        ),
                    );
                    aver_rt::Counted::from_box(__record0)
                }
                _ => base,
            }
        }
    }
}

/// A type in the step grammar; a type the grammar cannot state is _.
pub fn tyText(t @ _: &crate::proof_kernel::aver_generated::kernel::term::Ty) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyInt => {
                ::aver_rt::str_lit!("int")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyBool => {
                ::aver_rt::str_lit!("bool")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyStr => {
                ::aver_rt::str_lit!("str")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyFloat => {
                ::aver_rt::str_lit!("float")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyUnit => {
                ::aver_rt::str_lit!("unit")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyList(__a_fields) => {
                let a = &__a_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(23usize);
                            __b.push_str(&::aver_rt::str_lit!("(list "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(a)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyOption(__a_fields) => {
                let a = &__a_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(25usize);
                            __b.push_str(&::aver_rt::str_lit!("(option "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(a)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyVector(__a_fields) => {
                let a = &__a_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(25usize);
                            __b.push_str(&::aver_rt::str_lit!("(vector "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(a)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyResult(__a_fields) => {
                let a = &__a_fields.0;
                let b = &__a_fields.1;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(42usize);
                                    __b.push_str(&::aver_rt::str_lit!("(result "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::tyText(a)),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(b)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyMap(__a_fields) => {
                let a = &__a_fields.0;
                let b = &__a_fields.1;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(39usize);
                                    __b.push_str(&::aver_rt::str_lit!("(map "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::tyText(a)),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::tyText(b)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyTuple(__xs_fields) => {
                let xs = &__xs_fields.0;
                {
                    let __arg14 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::tyTexts(xs);
                    crate::proof_kernel::aver_generated::kernel::wire::headed(
                        ::aver_rt::str_lit!("tuple"),
                        &__arg14,
                    )
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyNamed(__n_fields) => {
                let n = __n_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(24usize);
                            __b.push_str(&::aver_rt::str_lit!("(named "));
                            __b
                        };
                        __b.push_display(&(n));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyRigid(__n_fields) => {
                let n = __n_fields.0.clone();
                let eq = __n_fields.1.clone();
                ::aver_rt::str_lit!("_")
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyVar(__n_fields) => {
                let n = __n_fields.0.clone();
                let eq = __n_fields.1.clone();
                if eq {
                    aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(25usize);
                                __b.push_str(&::aver_rt::str_lit!("(var "));
                                __b
                            };
                            __b.push_display(&(n));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" eq)"));
                        __b
                    })
                } else {
                    aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(22usize);
                                __b.push_str(&::aver_rt::str_lit!("(var "));
                                __b
                            };
                            __b.push_display(&(n));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    })
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyAny => {
                ::aver_rt::str_lit!("_")
            }
        }
    }
}

/// Each type in the step grammar.
#[inline(always)]
pub fn tyTexts(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Ty>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::wire::tyText(t),
                crate::proof_kernel::aver_generated::kernel::wire::tyTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// What the compiler reads back from a plan: `proof` and the proof, or `refused` and the plan's reason, each on the line after the word.
#[inline(always)]
pub fn answer(
    r @ _: &Result<crate::proof_kernel::aver_generated::kernel::proof::Proof, AverStr>,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    match r {
        Ok(p @ _) => aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(22usize);
                __b.push_str(&::aver_rt::str_lit!("proof\n"));
                __b
            };
            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::proofText(p)));
            __b
        }),
        Err(why @ _) => {
            let why = why.clone();
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(24usize);
                    __b.push_str(&::aver_rt::str_lit!("refused\n"));
                    __b
                };
                __b.push_display(&(why));
                __b
            })
        }
    }
}

/// A text in quotes; a quote, a backslash and a line break are escaped.
#[inline(always)]
pub fn quote(s @ _: AverStr) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    aver_rt::AverStr::from({
        let mut __b = {
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(18usize);
                __b.push_str(&::aver_rt::str_lit!("\""));
                __b
            };
            __b.push_display(
                &(crate::proof_kernel::aver_generated::kernel::wire::escaped__cursor(
                    s,
                    0i64,
                    ::aver_rt::str_lit!(""),
                )),
            );
            __b
        };
        __b.push_str(&::aver_rt::str_lit!("\""));
        __b
    })
}

/// The characters with quotes, backslashes and line breaks escaped.
#[inline(always)]
pub fn escaped(mut cs @ _: aver_rt::AverList<AverStr>, mut acc @ _: AverStr) -> AverStr {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        aver_list_match!(cs, [] => { return acc; }, [c, rest] => { {
            let __tco0 = rest;
            let __tco1 = (acc + &crate::proof_kernel::aver_generated::kernel::wire::escapeOne(c));
            cs = __tco0;
            acc = __tco1;
            continue;
        } })
    }
}

/// One character, escaped when it has to be.
#[inline(always)]
pub fn escapeOne(c @ _: AverStr) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __dispatch_subject = aver_rt::AverInt::from_i64(aver_rt::str_code1(&c));
        match __dispatch_subject.to_i64() {
            Some(34i64) => {
                ::aver_rt::str_lit!("\\\"")
            }
            Some(92i64) => {
                ::aver_rt::str_lit!("\\\\")
            }
            Some(10i64) => {
                ::aver_rt::str_lit!("\\n")
            }
            _ => c,
        }
    }
}

/// Items separated by single spaces.
#[inline(always)]
pub fn spaced(xs @ _: &aver_rt::AverList<AverStr>) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    aver_rt::string_join(&xs, &::aver_rt::str_lit!(" "))
}

/// (HEAD X…), or (HEAD) when there is nothing after the head.
pub fn headed(head @ _: AverStr, xs @ _: &aver_rt::AverList<AverStr>) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        if __list_subject.is_empty() {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(18usize);
                        __b.push_str(&::aver_rt::str_lit!("("));
                        __b
                    };
                    __b.push_display(&(head));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        } else {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                __b.push_str(&::aver_rt::str_lit!("("));
                                __b
                            };
                            __b.push_display(&(head));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" "));
                        __b
                    };
                    __b.push_display(
                        &(crate::proof_kernel::aver_generated::kernel::wire::spaced(xs)),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
    }
}

/// One term in the step grammar.
pub fn termText(t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TInt(__i_fields) => {
                let i = __i_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(20usize);
                            __b.push_str(&::aver_rt::str_lit!("(i "));
                            __b
                        };
                        __b.push_display(&(i));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(__b_fields) => {
                let b = __b_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(20usize);
                            __b.push_str(&::aver_rt::str_lit!("(b "));
                            __b
                        };
                        __b.push_display(&(b));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TStr(__s_fields) => {
                let s = __s_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(20usize);
                            __b.push_str(&::aver_rt::str_lit!("(s "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::quote(s)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TUnit => {
                ::aver_rt::str_lit!("(unit)")
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
                let n = __n_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(20usize);
                            __b.push_str(&::aver_rt::str_lit!("(v "));
                            __b
                        };
                        __b.push_display(&(n));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::THole => {
                ::aver_rt::str_lit!("(hole)")
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                let o = &__o_fields.0;
                let f = __o_fields.1.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(39usize);
                                    __b.push_str(&::aver_rt::str_lit!("(get "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        o,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(&(f));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                {
                    let __arg27 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(21usize);
                            __b.push_str(&::aver_rt::str_lit!("call "));
                            __b
                        };
                        __b.push_display(&(f));
                        __b
                    });
                    {
                        let __arg28 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg27, &__arg28)
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                {
                    let __arg29 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(19usize);
                            __b.push_str(&::aver_rt::str_lit!("bi "));
                            __b
                        };
                        __b.push_display(&(f));
                        __b
                    });
                    {
                        let __arg30 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg29, &__arg30)
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(__c_fields) => {
                let c = __c_fields.1.clone();
                let xs = &__c_fields.0;
                {
                    let __arg31 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(21usize);
                            __b.push_str(&::aver_rt::str_lit!("ctor "));
                            __b
                        };
                        __b.push_display(&(c));
                        __b
                    });
                    {
                        let __arg32 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg31, &__arg32)
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                let o = __o_fields.0.clone();
                let a = &__o_fields.1;
                let b = &__o_fields.2;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = aver_rt::Buffer::with_capacity(55usize);
                                            __b.push_str(&::aver_rt::str_lit!("(op "));
                                            __b
                                        };
                                        __b.push_display(&(o));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        a,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(b)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__a_fields) => {
                let a = &__a_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(22usize);
                            __b.push_str(&::aver_rt::str_lit!("(neg "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(a)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(__s_fields) => {
                let s = &__s_fields.0;
                let arms = &__s_fields.1;
                {
                    let __arg33 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(22usize);
                            __b.push_str(&::aver_rt::str_lit!("match "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(s)),
                        );
                        __b
                    });
                    {
                        let __arg34 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::armTexts(arms);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg33, &__arg34)
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(__xs_fields) => {
                let xs = &__xs_fields.0;
                {
                    let __arg35 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                    crate::proof_kernel::aver_generated::kernel::wire::headed(
                        ::aver_rt::str_lit!("str"),
                        &__arg35,
                    )
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(__xs_fields) => {
                let xs = &__xs_fields.0;
                {
                    let __arg36 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                    crate::proof_kernel::aver_generated::kernel::wire::headed(
                        ::aver_rt::str_lit!("list"),
                        &__arg36,
                    )
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(__xs_fields) => {
                let xs = &__xs_fields.0;
                {
                    let __arg37 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs);
                    crate::proof_kernel::aver_generated::kernel::wire::headed(
                        ::aver_rt::str_lit!("tuple"),
                        &__arg37,
                    )
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__ty_fields) => {
                let ty = __ty_fields.0.clone();
                let fs = &__ty_fields.1;
                {
                    let __arg38 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(20usize);
                            __b.push_str(&::aver_rt::str_lit!("rec "));
                            __b
                        };
                        __b.push_display(&(ty));
                        __b
                    });
                    {
                        let __arg39 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::fieldTexts(fs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg38, &__arg39)
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__ty_fields) => {
                let ty = __ty_fields.0.clone();
                let b = &__ty_fields.1;
                let fs = &__ty_fields.2;
                {
                    let __arg40 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(37usize);
                                    __b.push_str(&::aver_rt::str_lit!("upd "));
                                    __b
                                };
                                __b.push_display(&(ty));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(b)),
                        );
                        __b
                    });
                    {
                        let __arg41 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::fieldTexts(fs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(__arg40, &__arg41)
                    }
                }
            }
        }
    }
}

/// Each term in the step grammar.
#[inline(always)]
pub fn termTexts(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::wire::termText(x),
                crate::proof_kernel::aver_generated::kernel::wire::termTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// (FIELD TERM) for each field.
#[inline(always)]
pub fn fieldTexts(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                    __b.push_str(&::aver_rt::str_lit!("("));
                                    __b
                                };
                                __b.push_display(&(f.name));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                &f.value,
                            )),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::fieldTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// (arm PAT TERM) for each arm.
#[inline(always)]
pub fn armTexts(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => {
                aver_rt::AverList::prepend_owned(
                    aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(39usize);
                                        __b.push_str(&::aver_rt::str_lit!("(arm "));
                                        __b
                                    };
                                    __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::patText(&a.pattern)));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(" "));
                                __b
                            };
                            __b.push_display(
                                &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                    &a.body,
                                )),
                            );
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    }),
                    crate::proof_kernel::aver_generated::kernel::wire::armTexts(&rest),
                )
            }
            None => aver_rt::AverList::empty(),
        }
    }
}

/// One pattern in the step grammar.
pub fn patText(p @ _: &crate::proof_kernel::aver_generated::kernel::term::Pat) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    match p {
        crate::proof_kernel::aver_generated::kernel::term::Pat::PWild => {
            ::aver_rt::str_lit!("(pw)")
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PVar(n) => {
            let n = n.clone();
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(21usize);
                        __b.push_str(&::aver_rt::str_lit!("(pv "));
                        __b
                    };
                    __b.push_display(&(n));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PLit(t) => {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(21usize);
                        __b.push_str(&::aver_rt::str_lit!("(pl "));
                        __b
                    };
                    __b.push_display(
                        &(crate::proof_kernel::aver_generated::kernel::wire::termText(t)),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PNil => {
            ::aver_rt::str_lit!("(pnil)")
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCons(h, t) => {
            let h = h.clone();
            let t = t.clone();
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(41usize);
                                __b.push_str(&::aver_rt::str_lit!("(pcons "));
                                __b
                            };
                            __b.push_display(&(h));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" "));
                        __b
                    };
                    __b.push_display(&(t));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PTuple(ps) => {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(21usize);
                        __b.push_str(&::aver_rt::str_lit!("(pt "));
                        __b
                    };
                    __b.push_display(
                        &({
                            let __arg8 @ _ =
                                crate::proof_kernel::aver_generated::kernel::wire::patTexts(ps);
                            crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg8)
                        }),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(c, ns) => {
            let c = c.clone();
            {
                let __arg9 @ _ = aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(19usize);
                        __b.push_str(&::aver_rt::str_lit!("pc "));
                        __b
                    };
                    __b.push_display(&(c));
                    __b
                });
                crate::proof_kernel::aver_generated::kernel::wire::headed(__arg9, ns)
            }
        }
    }
}

/// Each pattern.
#[inline(always)]
pub fn patTexts(
    ps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Pat>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ps;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::wire::patText(p),
                crate::proof_kernel::aver_generated::kernel::wire::patTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// ((NAME TERM)…)
#[inline(always)]
pub fn bindingsText(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    aver_rt::AverStr::from({
        let mut __b = {
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(18usize);
                __b.push_str(&::aver_rt::str_lit!("("));
                __b
            };
            __b.push_display(
                &({
                    let __arg1 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::bindingTexts(bs);
                    crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg1)
                }),
            );
            __b
        };
        __b.push_str(&::aver_rt::str_lit!(")"));
        __b
    })
}

/// (NAME TERM) for each binding.
#[inline(always)]
pub fn bindingTexts(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = bs;
        match aver_rt::list_uncons(__list_subject) {
            Some((b, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                    __b.push_str(&::aver_rt::str_lit!("("));
                                    __b
                                };
                                __b.push_display(&(b.name));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                &b.value,
                            )),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::bindingTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// One proof in the step grammar.
pub fn proofText(p @ _: &crate::proof_kernel::aver_generated::kernel::proof::Proof) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = p;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PJoint(
                __root_fields,
            ) => {
                let root = __root_fields.0.clone();
                let results = __root_fields.1.clone();
                let proofs = __root_fields.2.clone();
                let evidence = __root_fields.3.clone();
                ::aver_rt::str_lit!("(joint-requires-a-whole-script)")
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PMeasure(
                __claims_fields,
            ) => {
                let claims = __claims_fields.0.clone();
                ::aver_rt::str_lit!("(measure-requires-a-whole-script)")
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PRefl(__t_fields) => {
                let t = &__t_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(23usize);
                            __b.push_str(&::aver_rt::str_lit!("(refl "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(t)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PSymm(__q_fields) => {
                let q = &__q_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(23usize);
                            __b.push_str(&::aver_rt::str_lit!("(symm "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(q)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PTrans(
                __ts_fields,
            ) => {
                let ts = &__ts_fields.0;
                let ps = &__ts_fields.1;
                {
                    let __arg104 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(24usize);
                                __b.push_str(&::aver_rt::str_lit!("trans ("));
                                __b
                            };
                            __b.push_display(&({ let __arg103 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(ts); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg103) }));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    });
                    {
                        let __arg105 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::proofTexts(ps);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg104, &__arg105,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PCongr(__c_fields) => {
                let c = &__c_fields.0;
                let q = &__c_fields.1;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(41usize);
                                    __b.push_str(&::aver_rt::str_lit!("(congr "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        c,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(q)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PUnfold(
                __f_fields,
            ) => {
                let f = __f_fields.1.clone();
                let k = __f_fields.0.clone();
                let xs = &__f_fields.2;
                let ys = &__f_fields.3;
                let pre = &__f_fields.4;
                {
                    let __arg108 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b = {
                                                    let mut __b = {
                                                        let mut __b =
                                                            aver_rt::Buffer::with_capacity(78usize);
                                                        __b.push_str(&::aver_rt::str_lit!(
                                                            "unfold "
                                                        ));
                                                        __b
                                                    };
                                                    __b.push_display(&(f));
                                                    __b
                                                };
                                                __b.push_str(&::aver_rt::str_lit!(" "));
                                                __b
                                            };
                                            __b.push_display(&(k));
                                            __b
                                        };
                                        __b.push_str(&::aver_rt::str_lit!(" ("));
                                        __b
                                    };
                                    __b.push_display(&({ let __arg106 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg106) }));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(") ("));
                                __b
                            };
                            __b.push_display(&({ let __arg107 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(ys); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg107) }));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    });
                    {
                        let __arg109 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::proofTexts(pre);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg108, &__arg109,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PConst(__n_fields) => {
                let n = __n_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(24usize);
                            __b.push_str(&::aver_rt::str_lit!("(const "));
                            __b
                        };
                        __b.push_display(&(n));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PArm(__k_fields) => {
                let k = __k_fields.0.clone();
                let ys = &__k_fields.1;
                let t = &__k_fields.2;
                let q = &__k_fields.3;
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
                                                        aver_rt::Buffer::with_capacity(75usize);
                                                    __b.push_str(&::aver_rt::str_lit!("(arm "));
                                                    __b
                                                };
                                                __b.push_display(&(k));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" ("));
                                            __b
                                        };
                                        __b.push_display(&({ let __arg110 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(ys); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg110) }));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(") "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        t,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(q)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PProj(__t_fields) => {
                let t = &__t_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(23usize);
                            __b.push_str(&::aver_rt::str_lit!("(proj "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(t)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PCell(__t_fields) => {
                let t = &__t_fields.0;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(23usize);
                            __b.push_str(&::aver_rt::str_lit!("(cell "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(t)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PHyp(__h_fields) => {
                let h = __h_fields.0.clone();
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(22usize);
                            __b.push_str(&::aver_rt::str_lit!("(hyp "));
                            __b
                        };
                        __b.push_display(&(h));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PRule(__id_fields) => {
                let id = __id_fields.0.clone();
                let bs = &__id_fields.1;
                let ps = &__id_fields.2;
                {
                    let __arg111 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(38usize);
                                    __b.push_str(&::aver_rt::str_lit!("rule "));
                                    __b
                                };
                                __b.push_display(&(id));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::bindingsText(bs)),
                        );
                        __b
                    });
                    {
                        let __arg112 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::proofTexts(ps);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg111, &__arg112,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PLaw(__k_fields) => {
                let k = __k_fields.0.clone();
                let bs = &__k_fields.1;
                let ps = &__k_fields.2;
                {
                    let __arg113 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(37usize);
                                    __b.push_str(&::aver_rt::str_lit!("law "));
                                    __b
                                };
                                __b.push_display(&(k));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::bindingsText(bs)),
                        );
                        __b
                    });
                    {
                        let __arg114 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::proofTexts(ps);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg113, &__arg114,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PCompute(
                __a_fields,
            ) => {
                let a = &__a_fields.0;
                let b = &__a_fields.1;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(43usize);
                                    __b.push_str(&::aver_rt::str_lit!("(compute "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        a,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(b)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PCases(
                __on_fields,
            ) => {
                let on = &__on_fields.0;
                let h = __on_fields.1.clone();
                let t = &__on_fields.2;
                let f = &__on_fields.3;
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
                                                        aver_rt::Buffer::with_capacity(75usize);
                                                    __b.push_str(&::aver_rt::str_lit!("(cases "));
                                                    __b
                                                };
                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(on)));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" "));
                                            __b
                                        };
                                        __b.push_display(&(h));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::proofText(
                                        t,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(f)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PSplit(
                __on_fields,
            ) => {
                let on = &__on_fields.0;
                let h = __on_fields.1.clone();
                let ks = &__on_fields.2;
                let cs = &__on_fields.3;
                {
                    let __arg116 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b =
                                                    aver_rt::Buffer::with_capacity(58usize);
                                                __b.push_str(&::aver_rt::str_lit!("split "));
                                                __b
                                            };
                                            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(on)));
                                            __b
                                        };
                                        __b.push_str(&::aver_rt::str_lit!(" "));
                                        __b
                                    };
                                    __b.push_display(&(h));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(" ("));
                                __b
                            };
                            __b.push_display(&({ let __arg115 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(ks); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg115) }));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    });
                    {
                        let __arg117 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::splitCaseTexts(cs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg116, &__arg117,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PHave(__n_fields) => {
                let n = __n_fields.0.clone();
                let fact = &__n_fields.1;
                let q = &__n_fields.2;
                let body = &__n_fields.3;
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
                                                        aver_rt::Buffer::with_capacity(74usize);
                                                    __b.push_str(&::aver_rt::str_lit!("(have "));
                                                    __b
                                                };
                                                __b.push_display(&(n));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" "));
                                            __b
                                        };
                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(fact)));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::proofText(
                                        q,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(body)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PEnum(__v_fields) => {
                let v = __v_fields.0.clone();
                let l = &__v_fields.1;
                let r = &__v_fields.2;
                let cs = &__v_fields.3;
                {
                    let __arg118 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = aver_rt::Buffer::with_capacity(55usize);
                                            __b.push_str(&::aver_rt::str_lit!("enum "));
                                            __b
                                        };
                                        __b.push_display(&(v));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        l,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(r)),
                        );
                        __b
                    });
                    {
                        let __arg119 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::proofTexts(cs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg118, &__arg119,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PAbsurd(
                __q_fields,
            ) => {
                let q = &__q_fields.0;
                let l = &__q_fields.1;
                let r = &__q_fields.2;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = aver_rt::Buffer::with_capacity(59usize);
                                            __b.push_str(&::aver_rt::str_lit!("(absurd "));
                                            __b
                                        };
                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::proofText(q)));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        l,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(r)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PInduct(
                __f_fields,
            ) => {
                let f = __f_fields.0.clone();
                let xs = &__f_fields.1;
                let l = &__f_fields.2;
                let r = &__f_fields.3;
                let carried = &__f_fields.4;
                let cs = &__f_fields.5;
                {
                    let __arg121 @ _ = aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b = {
                                                    let mut __b = {
                                                        let mut __b =
                                                            aver_rt::Buffer::with_capacity(92usize);
                                                        __b.push_str(&::aver_rt::str_lit!(
                                                            "induct "
                                                        ));
                                                        __b
                                                    };
                                                    __b.push_display(&(f));
                                                    __b
                                                };
                                                __b.push_str(&::aver_rt::str_lit!(" ("));
                                                __b
                                            };
                                            __b.push_display(&({ let __arg120 @ _ = crate::proof_kernel::aver_generated::kernel::wire::termTexts(xs); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg120) }));
                                            __b
                                        };
                                        __b.push_str(&::aver_rt::str_lit!(") "));
                                        __b
                                    };
                                    __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(l)));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(" "));
                                __b
                            };
                            __b.push_display(
                                &(crate::proof_kernel::aver_generated::kernel::wire::termText(r)),
                            );
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::carryText(
                                carried,
                            )),
                        );
                        __b
                    });
                    {
                        let __arg122 @ _ =
                            crate::proof_kernel::aver_generated::kernel::wire::inductCaseTexts(cs);
                        crate::proof_kernel::aver_generated::kernel::wire::headed(
                            __arg121, &__arg122,
                        )
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PListInduct(
                __subject_fields,
            ) => {
                let subject = &__subject_fields.0;
                let l = &__subject_fields.1;
                let r = &__subject_fields.2;
                let carried = &__subject_fields.3;
                let n = &__subject_fields.4;
                let h = __subject_fields.5.clone();
                let t = __subject_fields.6.clone();
                let general = &__subject_fields.7;
                let ihs = &__subject_fields.8;
                let c = &__subject_fields.9;
                crate::proof_kernel::aver_generated::kernel::wire::listInductText(
                    subject, l, r, carried, n, h, t, general, ihs, c,
                )
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PListCases(
                __v_fields,
            ) => {
                let v = __v_fields.0.clone();
                let l = &__v_fields.1;
                let r = &__v_fields.2;
                let n = &__v_fields.3;
                let h = __v_fields.4.clone();
                let t = __v_fields.5.clone();
                let c = &__v_fields.6;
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
                                                            let mut __b = {
                                                                let mut __b = {
                                                                    let mut __b = {
                                                                        let mut __b = {
                                                                            let mut __b = aver_rt::Buffer::with_capacity(132usize);
                                                                            __b.push_str(&::aver_rt::str_lit!("(listcases "));
                                                                            __b
                                                                        };
                                                                        __b.push_display(&(v));
                                                                        __b
                                                                    };
                                                                    __b.push_str(
                                                                        &::aver_rt::str_lit!(" "),
                                                                    );
                                                                    __b
                                                                };
                                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(l)));
                                                                __b
                                                            };
                                                            __b.push_str(&::aver_rt::str_lit!(" "));
                                                            __b
                                                        };
                                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(r)));
                                                        __b
                                                    };
                                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                                    __b
                                                };
                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::proofText(n)));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" ("));
                                            __b
                                        };
                                        __b.push_display(&(h));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(&(t));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(") "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(c)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PLenInduct(
                __v_fields,
            ) => {
                let v = __v_fields.0.clone();
                let l = &__v_fields.1;
                let r = &__v_fields.2;
                let carried = &__v_fields.3;
                let general = &__v_fields.4;
                let n = __v_fields.5.clone();
                let hn = __v_fields.6.clone();
                let ih = __v_fields.7.clone();
                let c = &__v_fields.8;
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
                                                            let mut __b = {
                                                                let mut __b = {
                                                                    let mut __b = {
                                                                        let mut __b = {
                                                                            let mut __b = {
                                                                                let mut __b = {
                                                                                    let mut __b = {
                                                                                        let mut __b = aver_rt::Buffer::with_capacity(167usize);
                                                                                        __b.push_str(&::aver_rt::str_lit!("(leninduct "));
                                                                                        __b
                                                                                    };
                                                                                    __b.push_display(&(v));
                                                                                    __b
                                                                                };
                                                                                __b.push_str(&::aver_rt::str_lit!(" "));
                                                                                __b
                                                                            };
                                                                            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(l)));
                                                                            __b
                                                                        };
                                                                        __b.push_str(
                                                                            &::aver_rt::str_lit!(
                                                                                " "
                                                                            ),
                                                                        );
                                                                        __b
                                                                    };
                                                                    __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(r)));
                                                                    __b
                                                                };
                                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::carryText(carried)));
                                                                __b
                                                            };
                                                            __b.push_str(&::aver_rt::str_lit!(
                                                                " ("
                                                            ));
                                                            __b
                                                        };
                                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(general)));
                                                        __b
                                                    };
                                                    __b.push_str(&::aver_rt::str_lit!(") ("));
                                                    __b
                                                };
                                                __b.push_display(&(n));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" "));
                                            __b
                                        };
                                        __b.push_display(&(hn));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(&(ih));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(") "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(c)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PSizeInduct(
                __v_fields,
            ) => {
                let v = __v_fields.0.clone();
                let l = &__v_fields.1;
                let r = &__v_fields.2;
                let carried = &__v_fields.3;
                let general = &__v_fields.4;
                let n = __v_fields.5.clone();
                let hn = __v_fields.6.clone();
                let ih = __v_fields.7.clone();
                let c = &__v_fields.8;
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
                                                            let mut __b = {
                                                                let mut __b = {
                                                                    let mut __b = {
                                                                        let mut __b = {
                                                                            let mut __b = {
                                                                                let mut __b = {
                                                                                    let mut __b = {
                                                                                        let mut __b = aver_rt::Buffer::with_capacity(168usize);
                                                                                        __b.push_str(&::aver_rt::str_lit!("(sizeinduct "));
                                                                                        __b
                                                                                    };
                                                                                    __b.push_display(&(v));
                                                                                    __b
                                                                                };
                                                                                __b.push_str(&::aver_rt::str_lit!(" "));
                                                                                __b
                                                                            };
                                                                            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(l)));
                                                                            __b
                                                                        };
                                                                        __b.push_str(
                                                                            &::aver_rt::str_lit!(
                                                                                " "
                                                                            ),
                                                                        );
                                                                        __b
                                                                    };
                                                                    __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(r)));
                                                                    __b
                                                                };
                                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::carryText(carried)));
                                                                __b
                                                            };
                                                            __b.push_str(&::aver_rt::str_lit!(
                                                                " ("
                                                            ));
                                                            __b
                                                        };
                                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(general)));
                                                        __b
                                                    };
                                                    __b.push_str(&::aver_rt::str_lit!(") ("));
                                                    __b
                                                };
                                                __b.push_display(&(n));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" "));
                                            __b
                                        };
                                        __b.push_display(&(hn));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(&(ih));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(") "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(c)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PSubterm(
                __a_fields,
            ) => {
                let a = &__a_fields.0;
                let b = &__a_fields.1;
                let hs = &__a_fields.2;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = aver_rt::Buffer::with_capacity(62usize);
                                            __b.push_str(&::aver_rt::str_lit!("(subterm "));
                                            __b
                                        };
                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(a)));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        b,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" ("));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::spaced(hs)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!("))"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PRing(__l_fields) => {
                let l = &__l_fields.0;
                let r = &__l_fields.1;
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(40usize);
                                    __b.push_str(&::aver_rt::str_lit!("(ring "));
                                    __b
                                };
                                __b.push_display(
                                    &(crate::proof_kernel::aver_generated::kernel::wire::termText(
                                        l,
                                    )),
                                );
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::termText(r)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PLinear(
                __g_fields,
            ) => {
                let g = &__g_fields.1;
                let v = __g_fields.0.clone();
                let hs = &__g_fields.2;
                let ws = &__g_fields.3;
                let cs = &__g_fields.4;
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
                                                                    96usize,
                                                                );
                                                            __b.push_str(&::aver_rt::str_lit!(
                                                                "(linear "
                                                            ));
                                                            __b
                                                        };
                                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(g)));
                                                        __b
                                                    };
                                                    __b.push_str(&::aver_rt::str_lit!(" "));
                                                    __b
                                                };
                                                __b.push_display(&(v));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(" ("));
                                            __b
                                        };
                                        __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(hs)));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(") ("));
                                    __b
                                };
                                __b.push_display(&({ let __arg123 @ _ = crate::proof_kernel::aver_generated::kernel::wire::intTexts(ws); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg123) }));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(")"));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::cutTexts(cs)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                })
            }
        }
    }
}

/// The wire spelling of list induction, including its computed subject and fresh generalisation name.
pub fn listInductText(
    subject @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    l @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    r @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    carried @ _: &aver_rt::AverList<AverStr>,
    n @ _: &crate::proof_kernel::aver_generated::kernel::proof::Proof,
    h @ _: AverStr,
    t @ _: AverStr,
    general @ _: &aver_rt::AverList<AverStr>,
    ihs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::IhAt>,
    c @ _: &crate::proof_kernel::aver_generated::kernel::proof::Proof,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = subject;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                ____pat0_fields,
            ) => {
                let __pat0 = &____pat0_fields.0;
                {
                    let __list_subject = __pat0;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((on, __pat1)) => {
                            let __list_subject = __pat1;
                            match aver_rt::list_uncons(&__list_subject) {
                                Some((__pat2, __pat3)) => {
                                    let __t = __pat2;
                                    match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__v_fields) => {
            let v = __v_fields.0.clone();
            { let __list_subject = __pat3; if __list_subject.is_empty() { aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(204usize); __b.push_str(&::aver_rt::str_lit!("(listinduct ")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(on))); __b }; __b.push_str(&::aver_rt::str_lit!(" ")); __b }; __b.push_display(&(v)); __b }; __b.push_str(&::aver_rt::str_lit!(" ")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(l))); __b }; __b.push_str(&::aver_rt::str_lit!(" ")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::termText(r))); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::carryText(carried))); __b }; __b.push_str(&::aver_rt::str_lit!(" ")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::proofText(n))); __b }; __b.push_str(&::aver_rt::str_lit!(" (")); __b }; __b.push_display(&(h)); __b }; __b.push_str(&::aver_rt::str_lit!(" ")); __b }; __b.push_display(&(t)); __b }; __b.push_str(&::aver_rt::str_lit!(") (")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(general))); __b }; __b.push_str(&::aver_rt::str_lit!(") (")); __b }; __b.push_display(&({ let __arg16 @ _ = crate::proof_kernel::aver_generated::kernel::wire::ihAtTexts(ihs); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg16) })); __b }; __b.push_str(&::aver_rt::str_lit!(") ")); __b }; __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::proofText(c))); __b }; __b.push_str(&::aver_rt::str_lit!(")")); __b }) } else { ::aver_rt::str_lit!("(malformed-listinduct)") } }
        },
        _ => {
            ::aver_rt::str_lit!("(malformed-listinduct)")
        }
    }
                                }
                                None => {
                                    ::aver_rt::str_lit!("(malformed-listinduct)")
                                }
                            }
                        }
                        None => {
                            ::aver_rt::str_lit!("(malformed-listinduct)")
                        }
                    }
                }
            }
            _ => {
                ::aver_rt::str_lit!("(malformed-listinduct)")
            }
        }
    }
}

/// Each cut of a linear step, a space before each.
#[inline(always)]
pub fn cutTexts(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Cut>,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(58usize);
                                    __b.push_str(&::aver_rt::str_lit!(" (cut "));
                                    __b
                                };
                                __b.push_display(&(c.divisor));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" ("));
                            __b
                        };
                        __b.push_display(
                            &({
                                let __arg3 @ _ =
                                    crate::proof_kernel::aver_generated::kernel::wire::intTexts(
                                        &c.weights,
                                    );
                                crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg3)
                            }),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!("))"));
                    __b
                };
                __b.push_display(
                    &(crate::proof_kernel::aver_generated::kernel::wire::cutTexts(&rest)),
                );
                __b
            }),
            None => {
                ::aver_rt::str_lit!("")
            }
        }
    }
}

/// Each proof.
#[inline(always)]
pub fn proofTexts(
    ps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Proof>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ps;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::wire::proofText(p),
                crate::proof_kernel::aver_generated::kernel::wire::proofTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Each integer as an atom.
#[inline(always)]
pub fn intTexts(ws @ _: &aver_rt::AverIntList) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ws;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((w, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = aver_rt::Buffer::with_capacity(16usize);
                    __b.push_display(&(w));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::intTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// (case CTOR (NAME…) PROOF) for each case.
#[inline(always)]
pub fn splitCaseTexts(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::SplitCase>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => {
                aver_rt::AverList::prepend_owned(
                    aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b =
                                                    aver_rt::Buffer::with_capacity(59usize);
                                                __b.push_str(&::aver_rt::str_lit!("(case "));
                                                __b
                                            };
                                            __b.push_display(&(c.ctor));
                                            __b
                                        };
                                        __b.push_str(&::aver_rt::str_lit!(" ("));
                                        __b
                                    };
                                    __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(&c.binders)));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(") "));
                                __b
                            };
                            __b.push_display(
                                &(crate::proof_kernel::aver_generated::kernel::wire::proofText(
                                    &c.proof,
                                )),
                            );
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(")"));
                        __b
                    }),
                    crate::proof_kernel::aver_generated::kernel::wire::splitCaseTexts(&rest),
                )
            }
            None => aver_rt::AverList::empty(),
        }
    }
}

/// ` (carry NAME…)` when an induction carries hypotheses, nothing otherwise.
pub fn carryText(ns @ _: &aver_rt::AverList<AverStr>) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ns;
        if __list_subject.is_empty() {
            ::aver_rt::str_lit!("")
        } else {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(25usize);
                        __b.push_str(&::aver_rt::str_lit!(" (carry "));
                        __b
                    };
                    __b.push_display(
                        &(crate::proof_kernel::aver_generated::kernel::wire::spaced(ns)),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
    }
}

/// (case (NAME…) (IH…) ((K IH (TERM…) (PROOF…))…) PROOF) for each case.
#[inline]
pub fn inductCaseTexts(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Case>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => aver_rt::AverList::prepend_owned(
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
                                                        aver_rt::Buffer::with_capacity(80usize);
                                                    __b.push_str(&::aver_rt::str_lit!("(case ("));
                                                    __b
                                                };
                                                __b.push_display(&(crate::proof_kernel::aver_generated::kernel::wire::spaced(&c.binders)));
                                                __b
                                            };
                                            __b.push_str(&::aver_rt::str_lit!(") ("));
                                            __b
                                        };
                                        __b.push_display(&({ let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::wire::ihTexts(&c.ihs, &c.carry); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg3) }));
                                        __b
                                    };
                                    __b.push_str(&::aver_rt::str_lit!(") ("));
                                    __b
                                };
                                __b.push_display(&({ let __arg4 @ _ = crate::proof_kernel::aver_generated::kernel::wire::moreTexts(&c.more); crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg4) }));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(") "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::proofText(
                                &c.proof,
                            )),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::inductCaseTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Each hypothesis name, with the proofs of its carried hypotheses when it has any.
#[inline(always)]
pub fn ihTexts(
    ihs @ _: &aver_rt::AverList<AverStr>,
    carry @ _: &aver_rt::AverList<
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Proof>,
    >,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ihs;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((h, rest)) => {
                let __list_subject = carry;
                match aver_rt::list_uncons(__list_subject) {
                    Some((ps, more)) => aver_rt::AverList::prepend_owned(
                        crate::proof_kernel::aver_generated::kernel::wire::ihText(h, ps),
                        crate::proof_kernel::aver_generated::kernel::wire::ihTexts(&rest, &more),
                    ),
                    None => aver_rt::AverList::prepend_owned(h, {
                        let __arg6 @ _ = <aver_rt::AverList<
                            aver_rt::AverList<
                                crate::proof_kernel::aver_generated::kernel::proof::Proof,
                            >,
                        >>::empty();
                        crate::proof_kernel::aver_generated::kernel::wire::ihTexts(&rest, &__arg6)
                    }),
                }
            }
            None => aver_rt::AverList::empty(),
        }
    }
}

/// NAME, or (NAME PROOF…).
pub fn ihText(
    h @ _: AverStr,
    ps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Proof>,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ps;
        if __list_subject.is_empty() {
            h
        } else {
            aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                __b.push_str(&::aver_rt::str_lit!("("));
                                __b
                            };
                            __b.push_display(&(h));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" "));
                        __b
                    };
                    __b.push_display(
                        &({
                            let __arg2 @ _ =
                                crate::proof_kernel::aver_generated::kernel::wire::proofTexts(ps);
                            crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg2)
                        }),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(")"));
                __b
            })
        }
    }
}

/// (K IH (TERM…) (PROOF…)) for each further hypothesis.
#[inline(always)]
pub fn moreTexts(
    ms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::More>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ms;
        match aver_rt::list_uncons(__list_subject) {
            Some((m, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(35usize);
                                    __b.push_str(&::aver_rt::str_lit!("("));
                                    __b
                                };
                                __b.push_display(&(m.call));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" "));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::ihAtBody(&m.ih)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::moreTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// (IH (TERM…) (PROOF…)) for each hypothesis.
#[inline(always)]
pub fn ihAtTexts(
    ihs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::IhAt>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ihs;
        match aver_rt::list_uncons(__list_subject) {
            Some((ih, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(18usize);
                            __b.push_str(&::aver_rt::str_lit!("("));
                            __b
                        };
                        __b.push_display(
                            &(crate::proof_kernel::aver_generated::kernel::wire::ihAtBody(ih)),
                        );
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(")"));
                    __b
                }),
                crate::proof_kernel::aver_generated::kernel::wire::ihAtTexts(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// IH (TERM…) (PROOF…), without the outer parentheses.
#[inline(always)]
pub fn ihAtBody(ih @ _: &crate::proof_kernel::aver_generated::kernel::proof::IhAt) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    aver_rt::AverStr::from({
        let mut __b = {
            let mut __b = {
                let mut __b = {
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(54usize);
                            __b.push_display(&(ih.name));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" ("));
                        __b
                    };
                    __b.push_display(
                        &({
                            let __arg1 @ _ =
                                crate::proof_kernel::aver_generated::kernel::wire::termTexts(
                                    &ih.at,
                                );
                            crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg1)
                        }),
                    );
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(") ("));
                __b
            };
            __b.push_display(
                &({
                    let __arg2 @ _ =
                        crate::proof_kernel::aver_generated::kernel::wire::proofTexts(&ih.carry);
                    crate::proof_kernel::aver_generated::kernel::wire::spaced(&__arg2)
                }),
            );
            __b
        };
        __b.push_str(&::aver_rt::str_lit!(")"));
        __b
    })
}

/// Synthesized cursor variant of `escaped`. Call sites that hand it `String.chars(s)` walk `s` directly — a byte offset stepped one codepoint at a time — instead of materialising the list of one-character strings.
#[inline(always)]
pub fn escaped__cursor(
    mut __cur_s @ _: AverStr,
    mut __cur_i @ _: i64,
    mut acc @ _: AverStr,
) -> AverStr {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        if aver_rt::str_cursor_end(&__cur_s, (__cur_i) as usize) {
            return acc;
        } else {
            {
                let c =
                    aver_rt::AverStr::from(aver_rt::str_cursor_head(&__cur_s, (__cur_i) as usize));
                {
                    let __cur_i1 = (aver_rt::str_cursor_next(&__cur_s, (__cur_i) as usize) as i64);
                    {
                        let __tco1 = __cur_i1;
                        let __tco2 = (acc
                            + &crate::proof_kernel::aver_generated::kernel::wire::escapeOne(c));
                        __cur_i = __tco1;
                        acc = __tco2;
                        continue;
                    }
                }
            }
        }
    }
}
