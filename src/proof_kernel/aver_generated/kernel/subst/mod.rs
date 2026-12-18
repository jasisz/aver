#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[allow(non_camel_case_types)]
enum __MutualTco1 {
    Capture(aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>),
    CaptureOne(
        crate::proof_kernel::aver_generated::kernel::term::Binding,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    ),
}

fn __mutual_tco_trampoline_1(
    mut __state: __MutualTco1,
    used @ _: &aver_rt::AverList<AverStr>,
    bound @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    loop {
        __state = match __state {
            __MutualTco1::Capture(mut bs @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                aver_list_match!(bs, [] => { return Ok(()) }, [b, rest] => __MutualTco1::CaptureOne(b, rest))
            }
            __MutualTco1::CaptureOne(mut b @ _, mut rest @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                if used.contains(&b.name) {
                    {
                        let __subject = {
                            let __arg5 @ _ =
                                crate::proof_kernel::aver_generated::kernel::subst::freeVars(
                                    &b.value,
                                );
                            crate::proof_kernel::aver_generated::kernel::subst::firstShared(
                                &__arg5,
                                (*bound).clone(),
                            )
                        };
                        match __subject {
                            Some(c @ _) => {
                                return Err(aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = {
                                            let mut __b = {
                                                let mut __b =
                                                    aver_rt::Buffer::with_capacity(60usize);
                                                __b.push_str(&::aver_rt::str_lit!("substituting "));
                                                __b
                                            };
                                            __b.push_display(&(b.name));
                                            __b
                                        };
                                        __b.push_str(&::aver_rt::str_lit!(" would capture "));
                                        __b
                                    };
                                    __b.push_display(&(c));
                                    __b
                                }));
                            }
                            None => __MutualTco1::Capture(rest),
                        }
                    }
                } else {
                    __MutualTco1::Capture(rest)
                }
            }
        };
    }
}

/// Refuse a binding that is used under the arm and would bring in a bound name.
pub fn capture(
    bs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    used @ _: &aver_rt::AverList<AverStr>,
    bound @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_1(__MutualTco1::Capture(bs), &used, &bound)
}

/// Check one binding, then the rest.
pub fn captureOne(
    b @ _: crate::proof_kernel::aver_generated::kernel::term::Binding,
    used @ _: &aver_rt::AverList<AverStr>,
    bound @ _: &aver_rt::AverList<AverStr>,
    rest @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_1(__MutualTco1::CaptureOne(b, rest), &used, &bound)
}

/// The term bound to a name, if any.
#[inline(always)]
pub fn lookup(
    name @ _: &AverStr,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Option<crate::proof_kernel::aver_generated::kernel::term::Term> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>>::empty();
    let mut bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        bs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = bs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((b, rest)) => {
                    if (&(b.name) == name) {
                        return Some(b.value.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    bs = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    bs = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(bs, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(bs);
                                    }
                                    bs = &__hold1;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return None;
                }
            }
        }
    }
}

/// The names a pattern binds, wildcards excluded.
pub fn patNames(
    p @ _: &crate::proof_kernel::aver_generated::kernel::term::Pat,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    match p {
        crate::proof_kernel::aver_generated::kernel::term::Pat::PVar(n) => {
            let n = n.clone();
            {
                let __arg7 @ _ = aver_rt::AverList::prepend_owned(n, aver_rt::AverList::empty());
                crate::proof_kernel::aver_generated::kernel::subst::dropWild(&__arg7)
            }
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCons(h, t) => {
            let h = h.clone();
            let t = t.clone();
            {
                let __arg8 @ _ = aver_rt::AverList::from_array([h, t]);
                crate::proof_kernel::aver_generated::kernel::subst::dropWild(&__arg8)
            }
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(c, ns) => {
            let c = c.clone();
            crate::proof_kernel::aver_generated::kernel::subst::dropWild(ns)
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PTuple(ps) => {
            crate::proof_kernel::aver_generated::kernel::subst::patNamesAll(ps)
        }
        _ => aver_rt::AverList::empty(),
    }
}

/// Names bound by several patterns.
#[inline(always)]
pub fn patNamesAll(
    ps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Pat>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ps;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::subst::patNames(p),
                &crate::proof_kernel::aver_generated::kernel::subst::patNamesAll(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Names other than the wildcard.
#[inline(always)]
pub fn dropWild(ns @ _: &aver_rt::AverList<AverStr>) -> aver_rt::AverList<AverStr> {
    let mut __hold0: aver_rt::AverList<AverStr>;
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            match aver_rt::list_uncons_cloned(__list_subject) {
                Some((n, rest)) => {
                    if (&*n == "_") {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ns = &__hold0;
                            continue;
                        }
                    } else {
                        return aver_rt::AverList::prepend_owned(
                            n,
                            crate::proof_kernel::aver_generated::kernel::subst::dropWild(&rest),
                        );
                    }
                }
                None => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

/// Variables of a term not bound by a match arm inside it (with repeats); the hole counts as one.
pub fn freeVars(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverList<AverStr> {
    let mut t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term = t;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __t = t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
                    let n = __n_fields.0.clone();
                    return aver_rt::AverList::prepend_owned(n, aver_rt::AverList::empty());
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::THole => {
                    return aver_rt::AverList::prepend_owned(
                        ::aver_rt::str_lit!("□"),
                        aver_rt::AverList::empty(),
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                    let o = &__o_fields.0;
                    let f = __o_fields.1.clone();
                    {
                        let __tco0 = o;
                        t = __tco0;
                        continue;
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                    let o = __o_fields.0.clone();
                    let a = &__o_fields.1;
                    let b = &__o_fields.2;
                    return aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVars(a),
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVars(b),
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__a_fields) => {
                    let a = &__a_fields.0;
                    {
                        let __tco0 = a;
                        t = __tco0;
                        continue;
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(
                    __c_fields,
                ) => {
                    let c = __c_fields.1.clone();
                    let xs = &__c_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                    __s_fields,
                ) => {
                    let s = &__s_fields.0;
                    let arms = &__s_fields.1;
                    return aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVars(s),
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVarsArms(arms),
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let fs = &__n_fields.1;
                    return crate::proof_kernel::aver_generated::kernel::subst::freeVarsFields(fs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let b = &__n_fields.1;
                    let fs = &__n_fields.2;
                    return aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVars(b),
                        &crate::proof_kernel::aver_generated::kernel::subst::freeVarsFields(fs),
                    );
                }
                _ => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

/// Free variables of several terms.
#[inline(always)]
pub fn freeVarsAll(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::subst::freeVars(x),
                &crate::proof_kernel::aver_generated::kernel::subst::freeVarsAll(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Free variables of record fields.
#[inline(always)]
pub fn freeVarsFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::subst::freeVars(&f.value),
                &crate::proof_kernel::aver_generated::kernel::subst::freeVarsFields(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Free variables of match arms, without each arm's own binders.
#[inline(always)]
pub fn freeVarsArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => aver_rt::AverList::concat(
                &{
                    let __arg3 @ _ =
                        crate::proof_kernel::aver_generated::kernel::subst::freeVars(&a.body);
                    {
                        let __arg4 @ _ =
                            crate::proof_kernel::aver_generated::kernel::subst::patNames(
                                &a.pattern,
                            );
                        crate::proof_kernel::aver_generated::kernel::subst::without(&__arg3, __arg4)
                    }
                },
                &crate::proof_kernel::aver_generated::kernel::subst::freeVarsArms(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Whether needle occurs as one free exact subterm of t. A match binder that shadows a free name of needle hides its arm.
#[inline]
pub fn containsExact(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    needle @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> bool {
    let mut t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term = t;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        if (t == needle) {
            return true;
        } else {
            {
                let __t = t;
                match __t.view() {
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(
                        __o_fields,
                    ) => {
                        let o = &__o_fields.0;
                        {
                            let __tco0 = o;
                            t = __tco0;
                            continue;
                        }
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(
                        __a_fields,
                    ) => {
                        let a = &__a_fields.1;
                        let b = &__a_fields.2;
                        return (crate::proof_kernel::aver_generated::kernel::subst::containsExact(
                            a, needle,
                        )
                            || crate::proof_kernel::aver_generated::kernel::subst::containsExact(
                                b, needle,
                            ));
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(
                        __a_fields,
                    ) => {
                        let a = &__a_fields.0;
                        {
                            let __tco0 = a;
                            t = __tco0;
                            continue;
                        }
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                        __s_fields,
                    ) => {
                        let s = &__s_fields.0;
                        let arms = &__s_fields.1;
                        return (crate::proof_kernel::aver_generated::kernel::subst::containsExact(
                            s, needle,
                        ) || {
                            let __arg17 @ _ =
                                crate::proof_kernel::aver_generated::kernel::subst::freeVars(
                                    needle,
                                );
                            crate::proof_kernel::aver_generated::kernel::subst::containsExactArms(
                                arms, needle, &__arg17,
                            )
                        });
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                        __xs_fields,
                    ) => {
                        let xs = &__xs_fields.0;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(xs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(
                        __fs_fields,
                    ) => {
                        let fs = &__fs_fields.1;
                        return crate::proof_kernel::aver_generated::kernel::subst::containsExactFields(fs, needle);
                    }
                    crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(
                        __b_fields,
                    ) => {
                        let b = &__b_fields.1;
                        let fs = &__b_fields.2;
                        return (crate::proof_kernel::aver_generated::kernel::subst::containsExact(b, needle) || crate::proof_kernel::aver_generated::kernel::subst::containsExactFields(fs, needle));
                    }
                    _ => {
                        return false;
                    }
                }
            }
        }
    }
}

#[inline]
pub fn containsExactAll(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    needle @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => {
                (crate::proof_kernel::aver_generated::kernel::subst::containsExact(x, needle)
                    || crate::proof_kernel::aver_generated::kernel::subst::containsExactAll(
                        &rest, needle,
                    ))
            }
            None => false,
        }
    }
}

#[inline]
pub fn containsExactFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
    needle @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => {
                (crate::proof_kernel::aver_generated::kernel::subst::containsExact(
                    &f.value, needle,
                ) || crate::proof_kernel::aver_generated::kernel::subst::containsExactFields(
                    &rest, needle,
                ))
            }
            None => false,
        }
    }
}

#[inline]
pub fn containsExactArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    needle @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    free @ _: &aver_rt::AverList<AverStr>,
) -> bool {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>;
    let mut arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm> =
        arms;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = arms;
            match aver_rt::list_uncons(__list_subject) {
                Some((a, rest)) => {
                    let __subject = {
                        let __arg5 @ _ =
                            crate::proof_kernel::aver_generated::kernel::subst::patNames(
                                &a.pattern,
                            );
                        crate::proof_kernel::aver_generated::kernel::subst::firstShared(
                            free, __arg5,
                        )
                    };
                    match __subject {
                        Some(_) => {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            arms = &__hold0;
                            continue;
                        }
                        None => {
                            return (crate::proof_kernel::aver_generated::kernel::subst::containsExact(&a.body, needle) || crate::proof_kernel::aver_generated::kernel::subst::containsExactArms(&rest, needle, free));
                        }
                    }
                }
                None => {
                    return false;
                }
            }
        }
    }
}

/// Replace every free exact occurrence of from by to, refusing capture by a match binder.
#[inline(always)]
pub fn replace(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut to @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    __lent_replace(&t, from, to)
}

/// Replace every free exact occurrence of from by to, refusing capture by a match binder.
#[inline]
pub fn __lent_replace(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut to @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if (t == from) {
        Ok(to)
    } else {
        {
            let __t = t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                    let o = &__o_fields.0;
                    let f = __o_fields.1.clone();
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TGet(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TGet(
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    o, from, to,
                                )?,
                                f,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TCall({
                            let __field0 = f;
                            let __field1 =
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?;
                            crate::proof_kernel::aver_generated::kernel::term::Term__TCall(
                                __field1, __field0,
                            )
                        }),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TBi({
                            let __field0 = f;
                            let __field1 =
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?;
                            crate::proof_kernel::aver_generated::kernel::term::Term__TBi(
                                __field1, __field0,
                            )
                        }),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                    let o = __o_fields.0.clone();
                    let a = &__o_fields.1;
                    let b = &__o_fields.2;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                                o,
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    a,
                                    from,
                                    to.clone(),
                                )?,
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    b, from, to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__a_fields) => {
                    let a = &__a_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TNeg(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TNeg(
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    a, from, to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(
                    __c_fields,
                ) => {
                    let c = __c_fields.1.clone();
                    let xs = &__c_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TCtor({
                            let __field0 = c;
                            let __field1 =
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?;
                            crate::proof_kernel::aver_generated::kernel::term::Term__TCtor(
                                __field1, __field0,
                            )
                        }),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                    __s_fields,
                ) => {
                    let s = &__s_fields.0;
                    let arms = &__s_fields.1;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    s,
                                    from,
                                    to.clone(),
                                )?,
                                {
                                    let __arg25 @ _ = crate::proof_kernel::aver_generated::kernel::subst::freeVars(from);
                                    {
                                        let __arg26 @ _ = crate::proof_kernel::aver_generated::kernel::subst::freeVars(&to);
                                        crate::proof_kernel::aver_generated::kernel::subst::replaceArms(arms, from, &to, &__arg25, &__arg26)
                                    }
                                }?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TParts(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TParts(
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TList(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TList(
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TTuple(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TTuple(
                                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(
                                    xs, from, &to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let fs = &__n_fields.1;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TRec(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TRec(
                                n,
                                crate::proof_kernel::aver_generated::kernel::subst::replaceFields(
                                    fs, from, &to,
                                )?,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let b = &__n_fields.1;
                    let fs = &__n_fields.2;
                    Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TUpd(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TUpd(
                                n,
                                crate::proof_kernel::aver_generated::kernel::subst::__lent_replace(
                                    b,
                                    from,
                                    to.clone(),
                                )?,
                                crate::proof_kernel::aver_generated::kernel::subst::replaceFields(
                                    fs, from, &to,
                                )?,
                            ),
                        ),
                    )
                }
                _ => Ok(t.clone()),
            }
        }
    }
}

#[inline]
pub fn replaceAll(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    to @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::subst::replace(
                    x.clone(),
                    from,
                    to.clone(),
                )?,
                crate::proof_kernel::aver_generated::kernel::subst::replaceAll(&rest, from, to)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline]
pub fn replaceFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    to @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Field {
                    name: f.name.clone(),
                    value: crate::proof_kernel::aver_generated::kernel::subst::replace(
                        f.value.clone(),
                        from,
                        to.clone(),
                    )?,
                },
                crate::proof_kernel::aver_generated::kernel::subst::replaceFields(&rest, from, to)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline]
pub fn replaceArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    to @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    fromFree @ _: &aver_rt::AverList<AverStr>,
    toFree @ _: &aver_rt::AverList<AverStr>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::subst::replaceArmExact(
                    a.clone(),
                    from,
                    to.clone(),
                    fromFree,
                    toFree,
                )?,
                crate::proof_kernel::aver_generated::kernel::subst::replaceArms(
                    &rest, from, to, fromFree, toFree,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline]
pub fn replaceArmExact(
    mut a @ _: crate::proof_kernel::aver_generated::kernel::term::Arm,
    from @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut to @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    fromFree @ _: &aver_rt::AverList<AverStr>,
    toFree @ _: &aver_rt::AverList<AverStr>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Arm, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let bound @ _ = crate::proof_kernel::aver_generated::kernel::subst::patNames(&a.pattern);
    match crate::proof_kernel::aver_generated::kernel::subst::firstShared(fromFree, bound.clone()) {
        Some(_) => Ok(a),
        None => {
            let __subject = (
                crate::proof_kernel::aver_generated::kernel::subst::firstShared(toFree, bound),
                crate::proof_kernel::aver_generated::kernel::subst::containsExact(&a.body, from),
            );
            match __subject {
                (Some(_), true) => Err(::aver_rt::str_lit!(
                    "replacing a term would capture a match binder"
                )),
                _ => Ok(crate::proof_kernel::aver_generated::kernel::term::Arm {
                    pattern: a.pattern,
                    body: crate::proof_kernel::aver_generated::kernel::subst::replace(
                        a.body, from, to,
                    )?,
                }),
            }
        }
    }
}

/// Names not in the dropped list.
#[inline(always)]
pub fn without(
    ns @ _: &aver_rt::AverList<AverStr>,
    mut drop @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<AverStr> {
    let mut __hold0: aver_rt::AverList<AverStr>;
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            match aver_rt::list_uncons_cloned(__list_subject) {
                Some((n, rest)) => {
                    if drop.contains(&n) {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ns = &__hold0;
                            continue;
                        }
                    } else {
                        return aver_rt::AverList::prepend_owned(
                            n,
                            crate::proof_kernel::aver_generated::kernel::subst::without(
                                &rest, drop,
                            ),
                        );
                    }
                }
                None => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

/// How many holes a term holds.
pub fn holeCount(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverInt {
    let mut t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term = t;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __t = t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::THole => {
                    return aver_rt::AverInt::from_i64(1);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                    let o = &__o_fields.0;
                    let f = __o_fields.1.clone();
                    {
                        let __tco0 = o;
                        t = __tco0;
                        continue;
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                    let o = __o_fields.0.clone();
                    let a = &__o_fields.1;
                    let b = &__o_fields.2;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCount(a)
                        .add_owned(
                            &crate::proof_kernel::aver_generated::kernel::subst::holeCount(b),
                        );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__a_fields) => {
                    let a = &__a_fields.0;
                    {
                        let __tco0 = a;
                        t = __tco0;
                        continue;
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(
                    __c_fields,
                ) => {
                    let c = __c_fields.1.clone();
                    let xs = &__c_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                    __s_fields,
                ) => {
                    let s = &__s_fields.0;
                    let arms = &__s_fields.1;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCount(s)
                        .add_owned(
                            &crate::proof_kernel::aver_generated::kernel::subst::holeCountArms(
                                arms,
                            ),
                        );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(xs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let fs = &__n_fields.1;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCountFields(fs);
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let b = &__n_fields.1;
                    let fs = &__n_fields.2;
                    return crate::proof_kernel::aver_generated::kernel::subst::holeCount(b)
                        .add_owned(
                            &crate::proof_kernel::aver_generated::kernel::subst::holeCountFields(
                                fs,
                            ),
                        );
                }
                _ => {
                    return aver_rt::AverInt::from_i64(0);
                }
            }
        }
    }
}

/// Holes in several terms.
#[inline(always)]
pub fn holeCountAll(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverInt {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => crate::proof_kernel::aver_generated::kernel::subst::holeCount(x)
                .add_owned(
                    &crate::proof_kernel::aver_generated::kernel::subst::holeCountAll(&rest),
                ),
            None => aver_rt::AverInt::from_i64(0),
        }
    }
}

/// Holes in record fields.
#[inline(always)]
pub fn holeCountFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
) -> aver_rt::AverInt {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => crate::proof_kernel::aver_generated::kernel::subst::holeCount(
                &f.value,
            )
            .add_owned(&crate::proof_kernel::aver_generated::kernel::subst::holeCountFields(&rest)),
            None => aver_rt::AverInt::from_i64(0),
        }
    }
}

/// Holes in match arm bodies.
#[inline(always)]
pub fn holeCountArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
) -> aver_rt::AverInt {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => crate::proof_kernel::aver_generated::kernel::subst::holeCount(
                &a.body,
            )
            .add_owned(&crate::proof_kernel::aver_generated::kernel::subst::holeCountArms(&rest)),
            None => aver_rt::AverInt::from_i64(0),
        }
    }
}

/// Replace free variables (and the hole, bound under the name of the hole) by terms.
#[inline(always)]
pub fn subst(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    __lent_subst(&t, bs)
}

/// Replace free variables (and the hole, bound under the name of the hole) by terms.
pub fn __lent_subst(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
                let n = __n_fields.0.clone();
                Ok(
                    crate::proof_kernel::aver_generated::kernel::subst::lookup(&n, bs)
                        .unwrap_or_else(|| t.clone()),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::THole => {
                Ok(crate::proof_kernel::aver_generated::kernel::subst::lookup(
                    &::aver_rt::str_lit!("□"),
                    bs,
                )
                .unwrap_or_else(|| t.clone()))
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                let o = &__o_fields.0;
                let f = __o_fields.1.clone();
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TGet(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TGet(
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                o, bs,
                            )?,
                            f,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TCall({
                        let __field0 = f;
                        let __field1 =
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TCall(
                            __field1, __field0,
                        )
                    }),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TBi({
                        let __field0 = f;
                        let __field1 =
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TBi(
                            __field1, __field0,
                        )
                    }),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                let o = __o_fields.0.clone();
                let a = &__o_fields.1;
                let b = &__o_fields.2;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                            o,
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                a, bs,
                            )?,
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                b, bs,
                            )?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__a_fields) => {
                let a = &__a_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TNeg(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TNeg(
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                a, bs,
                            )?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(__c_fields) => {
                let c = __c_fields.1.clone();
                let xs = &__c_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TCtor({
                        let __field0 = c;
                        let __field1 =
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TCtor(
                            __field1, __field0,
                        )
                    }),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(__s_fields) => {
                let s = &__s_fields.0;
                let arms = &__s_fields.1;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                s, bs,
                            )?,
                            crate::proof_kernel::aver_generated::kernel::subst::substArms(
                                arms, bs,
                            )?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(__xs_fields) => {
                let xs = &__xs_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TParts(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TParts(
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(__xs_fields) => {
                let xs = &__xs_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TList(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TList(
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(__xs_fields) => {
                let xs = &__xs_fields.0;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TTuple(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TTuple(
                            crate::proof_kernel::aver_generated::kernel::subst::substAll(xs, bs)?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                let n = __n_fields.0.clone();
                let fs = &__n_fields.1;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TRec(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TRec(
                            n,
                            crate::proof_kernel::aver_generated::kernel::subst::substFields(
                                fs, bs,
                            )?,
                        ),
                    ),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                let n = __n_fields.0.clone();
                let b = &__n_fields.1;
                let fs = &__n_fields.2;
                Ok(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TUpd(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TUpd(
                            n,
                            crate::proof_kernel::aver_generated::kernel::subst::__lent_subst(
                                b, bs,
                            )?,
                            crate::proof_kernel::aver_generated::kernel::subst::substFields(
                                fs, bs,
                            )?,
                        ),
                    ),
                )
            }
            _ => Ok(t.clone()),
        }
    }
}

/// Substitute in several terms.
#[inline(always)]
pub fn substAll(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((x, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::subst::subst(x.clone(), bs)?,
                crate::proof_kernel::aver_generated::kernel::subst::substAll(&rest, bs)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Substitute in record fields.
#[inline(always)]
pub fn substFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Field {
                    name: f.name.clone(),
                    value: crate::proof_kernel::aver_generated::kernel::subst::subst(
                        f.value.clone(),
                        bs,
                    )?,
                },
                crate::proof_kernel::aver_generated::kernel::subst::substFields(&rest, bs)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Substitute under each arm, minus the names the arm binds.
#[inline(always)]
pub fn substArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::subst::substArm(a.clone(), bs)?,
                crate::proof_kernel::aver_generated::kernel::subst::substArms(&rest, bs)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Substitute in one arm, refusing a capture.
pub fn substArm(
    mut a @ _: crate::proof_kernel::aver_generated::kernel::term::Arm,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Arm, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let bound @ _ = crate::proof_kernel::aver_generated::kernel::subst::patNames(&a.pattern);
    let inner @ _ = crate::proof_kernel::aver_generated::kernel::subst::unbind(bs, bound.clone());
    {
        let __arg5 @ _ = crate::proof_kernel::aver_generated::kernel::subst::freeVars(&a.body);
        crate::proof_kernel::aver_generated::kernel::subst::capture(inner.clone(), &__arg5, &bound)
    }?;
    Ok(crate::proof_kernel::aver_generated::kernel::term::Arm {
        pattern: a.pattern,
        body: crate::proof_kernel::aver_generated::kernel::subst::subst(a.body, &inner)?,
    })
}

/// Drop bindings for names a pattern shadows.
#[inline(always)]
pub fn unbind(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut names @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>;
    let mut bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        bs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = bs;
            match aver_rt::list_uncons(__list_subject) {
                Some((b, rest)) => {
                    if names.contains(&b.name) {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            bs = &__hold0;
                            continue;
                        }
                    } else {
                        return aver_rt::AverList::prepend_owned(
                            b.clone(),
                            crate::proof_kernel::aver_generated::kernel::subst::unbind(
                                &rest, names,
                            ),
                        );
                    }
                }
                None => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

/// The first name also in the other list.
#[inline(always)]
pub fn firstShared(
    ns @ _: &aver_rt::AverList<AverStr>,
    mut others @ _: aver_rt::AverList<AverStr>,
) -> Option<AverStr> {
    let mut __hold0: aver_rt::AverList<AverStr> = <aver_rt::AverList<AverStr>>::empty();
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            match aver_rt::list_uncons_lent(__list_subject) {
                Some((n, rest)) => {
                    if others.contains(&n) {
                        return Some(n);
                    } else {
                        {
                            let __tco0 = rest;
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ns = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    ns = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ns, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(ns);
                                    }
                                    ns = &__hold0;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return None;
                }
            }
        }
    }
}
