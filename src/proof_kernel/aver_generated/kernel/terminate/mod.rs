#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[inline(always)]
pub fn findShrink(
    f @ _: &AverStr,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Option<crate::proof_kernel::aver_generated::kernel::proof::Shrink> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>>::empty();
    let mut hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink> =
        hs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = hs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((h, rest)) => {
                    if (&(h.f) == f) {
                        return Some(h.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    hs = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    hs = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(hs, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(hs);
                                    }
                                    hs = &__hold1;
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

#[allow(dead_code)]
#[inline(always)]
pub fn __ret_findShrink<'a>(
    f @ _: &AverStr,
    hs @ _: &'a aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Option<&'a crate::proof_kernel::aver_generated::kernel::proof::Shrink> {
    let mut __walk = hs.iter();
    loop {
        crate::proof_kernel::cancel_checkpoint();
        match __walk.next() {
            None => {
                return None;
            }
            Some(h @ _) => {
                if (&(h.f) == f) {
                    return Some(h);
                } else {
                    continue;
                }
            }
        }
    }
}

/// The cited law which closes this contract.
#[inline(always)]
pub fn findEnding(
    f @ _: &AverStr,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> Option<crate::proof_kernel::aver_generated::kernel::proof::Law> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>>::empty();
    let mut es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending> =
        es;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = es;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((e, rest)) => {
                    if (&(e.f) == f) {
                        return Some(e.law.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    es = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    es = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(es, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(es);
                                    }
                                    es = &__hold1;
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

#[allow(dead_code)]
#[inline(always)]
pub fn __ret_findEnding<'a>(
    f @ _: &AverStr,
    es @ _: &'a aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> Option<&'a crate::proof_kernel::aver_generated::kernel::proof::Law> {
    let mut __walk = es.iter();
    loop {
        crate::proof_kernel::cancel_checkpoint();
        match __walk.next() {
            None => {
                return None;
            }
            Some(e @ _) => {
                if (&(e.f) == f) {
                    return Some(&e.law);
                } else {
                    continue;
                }
            }
        }
    }
}

/// Every obligation or cited law that says a function ends is exactly the derived condition of that function's complete recursive group.
pub fn check(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __arg3 @ _ = <aver_rt::AverList<AverStr>>::empty();
        crate::proof_kernel::aver_generated::kernel::terminate::uniqueShrinks(&s.shrinks, __arg3)
    }?;
    crate::proof_kernel::aver_generated::kernel::terminate::ownEnding(s.clone())?;
    crate::proof_kernel::aver_generated::kernel::terminate::checkEndings(
        &s.endings, &s.shrinks, &s.defs,
    )
}

pub fn ownEnding(
    mut s @ _: crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __subject = s.ends.clone();
        match &*__subject {
            "" => Ok(()),
            _ => {
                let f = __subject;
                crate::proof_kernel::aver_generated::kernel::terminate::ownContract(f, s)
            }
        }
    }
}

/// A termination obligation, which no cited law of the same recursive component may support.
pub fn ownContract(
    f @ _: AverStr,
    mut s @ _: crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::proof::Ending {
            f: f.clone(),
            law: s.obligation,
        };
        crate::proof_kernel::aver_generated::kernel::terminate::marked(&__arg3, &s.shrinks, &s.defs)
    }?;
    let __arg4 @ _ =
        crate::proof_kernel::aver_generated::kernel::induct::component(&f, &s.defs, &s.defs);
    crate::proof_kernel::aver_generated::kernel::terminate::outside(&s.laws, &s.endings, &__arg4)
}

/// No citation may be about a member of the recursive component being admitted.
#[inline(always)]
pub fn outside(
    laws @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>>::empty();
    let mut laws @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law> =
        laws;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = laws;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((law, rest)) => {
                    if crate::proof_kernel::aver_generated::kernel::terminate::sameOwner(
                        law, es, group,
                    ) {
                        return Err(aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(77usize);
                                    __b.push_str(&::aver_rt::str_lit!("termination citation "));
                                    __b
                                };
                                __b.push_display(&(law.key));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(
                                " belongs to the same recursive component"
                            ));
                            __b
                        }));
                    } else {
                        {
                            let __tco0 = rest;
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    laws = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    laws = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(laws, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(laws);
                                    }
                                    laws = &__hold0;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

/// Whether a law says a member of the group ends, or is stated about one.
#[inline(always)]
pub fn sameOwner(
    law @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = group;
        match aver_rt::list_uncons(__list_subject) {
            Some((d, rest)) => {
                ((crate::proof_kernel::aver_generated::kernel::terminate::saysEnds(
                    law, &d.name, es,
                ) || law.key.starts_with(&*aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(17usize);
                        __b.push_display(&(d.name));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!("."));
                    __b
                }))) || crate::proof_kernel::aver_generated::kernel::terminate::sameOwner(
                    law, es, &rest,
                ))
            }
            None => false,
        }
    }
}

#[inline(always)]
pub fn saysEnds(
    law @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
    f @ _: &AverStr,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = es;
        match aver_rt::list_uncons(__list_subject) {
            Some((e, rest)) => {
                (((&(e.f) == f) && (e.law.key == law.key))
                    || crate::proof_kernel::aver_generated::kernel::terminate::saysEnds(
                        law, f, &rest,
                    ))
            }
            None => false,
        }
    }
}

#[inline(always)]
pub fn uniqueShrinks(
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    mut seen @ _: aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>>::empty();
    let mut hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink> =
        hs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = hs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((h, rest)) => {
                    if seen.contains(&h.f) {
                        return Err(aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(47usize);
                                __b.push_str(&::aver_rt::str_lit!(
                                    "duplicate shrinks contract for "
                                ));
                                __b
                            };
                            __b.push_display(&(h.f));
                            __b
                        }));
                    } else {
                        {
                            let __tco0 = rest;
                            let __tco1 = aver_rt::AverList::prepend_owned(h.f.clone(), seen);
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    hs = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    hs = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(hs, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(hs);
                                    }
                                    hs = &__hold0;
                                }
                            }
                            seen = __tco1;
                            continue;
                        }
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

#[inline(always)]
pub fn checkEndings(
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>>::empty();
    let mut es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending> =
        es;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = es;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((e, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::terminate::marked(e, hs, ds)
                    {
                        Err(why @ _) => {
                            return Err(why);
                        }
                        Ok(_) => {
                            let __tco0 = rest;
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    es = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    es = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(es, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(es);
                                    }
                                    es = &__hold0;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

pub fn marked(
    e @ _: &crate::proof_kernel::aver_generated::kernel::proof::Ending,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let d @ _ = crate::proof_kernel::aver_generated::kernel::proof::findDef(&e.f, ds);
    let h @ _ = crate::proof_kernel::aver_generated::kernel::terminate::findShrink(&e.f, hs);
    match (d, h) {
        (None, _) => Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(66usize);
                        __b.push_str(&::aver_rt::str_lit!("shrinks law "));
                        __b
                    };
                    __b.push_display(&(e.law.key));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(" has no definition of "));
                __b
            };
            __b.push_display(&(e.f));
            __b
        })),
        (_, None) => Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(65usize);
                        __b.push_str(&::aver_rt::str_lit!("shrinks law "));
                        __b
                    };
                    __b.push_display(&(e.law.key));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(" has no contract for "));
                __b
            };
            __b.push_display(&(e.f));
            __b
        })),
        (Some(defn), Some(spec)) => {
            crate::proof_kernel::aver_generated::kernel::terminate::markedWith(
                &e.law, &defn, &spec, hs, ds,
            )
        }
    }
}

pub fn markedWith(
    l @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    h @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let explicit @ _ = crate::proof_kernel::aver_generated::kernel::terminate::shrinkDefs(ds, hs);
    let group @ _ = crate::proof_kernel::aver_generated::kernel::induct::component(
        &d.name, &explicit, &explicit,
    );
    crate::proof_kernel::aver_generated::kernel::terminate::groupContracts(&group, h, hs)?;
    {
        let __arg11 @ _ =
            crate::proof_kernel::aver_generated::kernel::induct::component(&d.name, ds, ds);
        crate::proof_kernel::aver_generated::kernel::terminate::loopEnds(
            __arg11,
            d.name.clone(),
            hs,
            ds,
        )
    }?;
    crate::proof_kernel::aver_generated::kernel::terminate::helpers(h, &group, ds)?;
    let expected @ _ =
        crate::proof_kernel::aver_generated::kernel::terminate::condition(d.clone(), h, hs)?;
    if ((((h.params == crate::proof_kernel::aver_generated::kernel::proof::givenNames(&d.params))
        && (l.givens == d.params))
        && (l.premise == h.guard))
        && ((l.lhs == expected)
            && (l.rhs
                == crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                    crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
                ))))
    {
        Ok(())
    } else {
        Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(80usize);
                        __b.push_str(&::aver_rt::str_lit!("shrinks law "));
                        __b
                    };
                    __b.push_display(&(l.key));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(" is not the obligation derived from "));
                __b
            };
            __b.push_display(&(d.name));
            __b
        }))
    }
}

/// Every function of f's recursive loop has a contract of its own, or opens without one when its recursion is read through all the others. A function that only looks finished because the way back through f is ignored would leave f running for ever under a closed shrinks law.
#[inline(always)]
pub fn loopEnds(
    mut members @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut f @ _: AverStr,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        aver_list_match!(members, [] => { return Ok(()); }, [g, rest] => { match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(&g.name, hs) { Some(_) => { {
            let __tco0 = rest;
            members = __tco0;
            continue;
        } }, None => { match crate::proof_kernel::aver_generated::kernel::induct::openGate(&g, ds) { Ok(_) => { {
            let __tco0 = rest;
            members = __tco0;
            continue;
        } }, Err(why @ _) => { return Err({ let __s = f; let mut __b = aver_rt::Buffer::with_capacity(111usize); __b.push_str(&::aver_rt::str_lit!(" also recurses through ")); __b.push_display(&(g.name)); __b.push_str(&::aver_rt::str_lit!(", which needs a shrinks law of its own: ")); __b.push_display(&(why)); __s.append_buffer(__b) }); } } } } })
    }
}

#[inline(always)]
pub fn shrinkDefs(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>;
    let mut ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        ds;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ds;
            match aver_rt::list_uncons(__list_subject) {
                Some((d, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(
                        &d.name, hs,
                    ) {
                        Some(_) => {
                            return aver_rt::AverList::prepend_owned(
                                d.clone(),
                                crate::proof_kernel::aver_generated::kernel::terminate::shrinkDefs(
                                    &rest, hs,
                                ),
                            );
                        }
                        None => {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ds = &__hold0;
                            continue;
                        }
                    }
                }
                None => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

#[inline(always)]
pub fn endingDefs(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>;
    let mut ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        ds;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ds;
            match aver_rt::list_uncons(__list_subject) {
                Some((d, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::terminate::findEnding(
                        &d.name, ls,
                    ) {
                        Some(_) => {
                            return aver_rt::AverList::prepend_owned(
                                d.clone(),
                                crate::proof_kernel::aver_generated::kernel::terminate::endingDefs(
                                    &rest, ls,
                                ),
                            );
                        }
                        None => {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ds = &__hold0;
                            continue;
                        }
                    }
                }
                None => {
                    return aver_rt::AverList::empty();
                }
            }
        }
    }
}

pub fn groupContracts(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    first @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __subject = (ds.clone(), (((first.entries).len() as i64) > 0i64));
        {
            let __int_match_subject = __subject;
            let (__lit0, __lit1) = &__int_match_subject;
            if (*__lit1) == false {
                Err(::aver_rt::str_lit!("a shrinks contract has no entries"))
            } else if (*__lit0).is_empty() {
                Err(::aver_rt::str_lit!("a shrinks contract is not recursive"))
            } else if !(*__lit0).is_empty() {
                let Some((d, rest)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                    unreachable!("Aver Rust codegen: tuple element list mismatch")
                };
                match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(
                    &d.name, hs,
                ) {
                    None => Err(aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(59usize);
                                __b.push_str(&::aver_rt::str_lit!("recursive function "));
                                __b
                            };
                            __b.push_display(&(d.name));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" has no shrinks contract"));
                        __b
                    })),
                    Some(h @ _) => {
                        if (((h.entries).len() as i64) == ((first.entries).len() as i64)) {
                            if ((aver_rt::AverInt::from_i64(((ds).len() as i64)).add(&aver_rt::AverInt::from_i64(((rest).len() as i64))) > aver_rt::AverInt::from_i64(1)) && (!crate::proof_kernel::aver_generated::kernel::terminate::lastInt(&h.entries))) { Err(::aver_rt::str_lit!("mutual recursion must write a literal step number last")) } else { crate::proof_kernel::aver_generated::kernel::terminate::groupContractsRest(&rest, first, hs) }
                        } else {
                            Err(::aver_rt::str_lit!(
                                "shrinks entry count mismatch in a recursive group"
                            ))
                        }
                    }
                }
            } else {
                unreachable!("Aver Rust codegen: non-exhaustive guard-chain match")
            }
        }
    }
}

#[inline(always)]
pub fn groupContractsRest(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    first @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>>::empty();
    let mut ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        ds;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ds;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((d, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(
                        &d.name, hs,
                    ) {
                        None => {
                            return Err(aver_rt::AverStr::from({
                                let mut __b = {
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(59usize);
                                        __b.push_str(&::aver_rt::str_lit!("recursive function "));
                                        __b
                                    };
                                    __b.push_display(&(d.name));
                                    __b
                                };
                                __b.push_str(&::aver_rt::str_lit!(" has no shrinks contract"));
                                __b
                            }));
                        }
                        Some(h @ _) => {
                            if (((h.entries).len() as i64) == ((first.entries).len() as i64)) {
                                if crate::proof_kernel::aver_generated::kernel::terminate::lastInt(
                                    &h.entries,
                                ) {
                                    {
                                        let __tco0 = rest;
                                        match __tco0 {
                                            aver_rt::ListRest::Lent(__rest) => {
                                                ds = __rest;
                                            }
                                            aver_rt::ListRest::Owned(__rest) => {
                                                __hold0 = __rest;
                                                ds = &__hold0;
                                            }
                                            aver_rt::ListRest::Next => {
                                                if ::core::ptr::eq(ds, &__hold0) {
                                                    aver_rt::list_step_rest(&mut __hold0);
                                                } else {
                                                    __hold0 = aver_rt::list_rest(ds);
                                                }
                                                ds = &__hold0;
                                            }
                                        }
                                        continue;
                                    }
                                } else {
                                    return Err(::aver_rt::str_lit!(
                                        "mutual recursion must write a literal step number last"
                                    ));
                                }
                            } else {
                                return Err(::aver_rt::str_lit!(
                                    "shrinks entry count mismatch in a recursive group"
                                ));
                            }
                        }
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

#[inline(always)]
pub fn lastInt(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> bool {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>;
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons(__list_subject) {
                Some((x, rest)) => {
                    let __t = x;
                    match __t.view() {
                        crate::proof_kernel::aver_generated::kernel::term::Term__view::TInt(
                            __n_fields,
                        ) => {
                            let n = __n_fields.0.clone();
                            {
                                let __list_subject = rest.clone();
                                if __list_subject.is_empty() {
                                    return true;
                                } else {
                                    {
                                        let __tco0 = rest;
                                        __hold0 = __tco0;
                                        xs = &__hold0;
                                        continue;
                                    }
                                }
                            }
                        }
                        _ => {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            xs = &__hold0;
                            continue;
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

#[inline(always)]
pub fn helpers(
    h @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let names @ _ = aver_rt::AverList::concat(
        &crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&h.guard),
        &crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&h.entries),
    );
    let __arg4 @ _ = <aver_rt::AverList<AverStr>>::empty();
    crate::proof_kernel::aver_generated::kernel::terminate::helperNames(&names, group, ds, __arg4)
}

#[inline(always)]
pub fn namesAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::induct::namesCalled(t),
                &crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn defNames(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ds;
        match aver_rt::list_uncons(__list_subject) {
            Some((d, rest)) => aver_rt::AverList::prepend_owned(
                d.name.clone(),
                crate::proof_kernel::aver_generated::kernel::terminate::defNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline]
pub fn helperNames(
    ns @ _: &aver_rt::AverList<AverStr>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut seen @ _: aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<AverStr> = <aver_rt::AverList<AverStr>>::empty();
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            match aver_rt::list_uncons_lent(__list_subject) {
                Some((n, rest)) => {
                    let __subject = (
                        seen.contains(&n),
                        crate::proof_kernel::aver_generated::kernel::terminate::defNames(group)
                            .contains(&n),
                    );
                    match __subject {
                        (_, true) => {
                            return Err(::aver_rt::str_lit!(
                                "a shrinks entry calls its own recursive group"
                            ));
                        }
                        (true, _) => {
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
                        _ => {
                            match crate::proof_kernel::aver_generated::kernel::proof::findDef(&n, ds) { None => { return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(54usize); __b.push_str(&::aver_rt::str_lit!("measure helper ")); __b }; __b.push_display(&(n)); __b }; __b.push_str(&::aver_rt::str_lit!(" has no pure definition")); __b })); }, Some(d @ _) => { match crate::proof_kernel::aver_generated::kernel::induct::recursion(&d, ds) {
        Ok(__pat0) => {
            match __pat0 {
        None => {
            {
            let __tco0 = rest;
            let __tco3 = aver_rt::AverList::prepend_owned(n, seen);
            match __tco0 { aver_rt::ListRest::Lent(__rest) => { ns = __rest; } aver_rt::ListRest::Owned(__rest) => { __hold0 = __rest; ns = &__hold0; } aver_rt::ListRest::Next => { if ::core::ptr::eq(ns, &__hold0) { aver_rt::list_step_rest(&mut __hold0); } else { __hold0 = aver_rt::list_rest(ns); } ns = &__hold0; } }
            seen = __tco3;
            continue;
        }
        },
        _ => {
            match crate::proof_kernel::aver_generated::kernel::induct::openGate(&d, ds) { Ok(_) => { {
            let __tco0 = rest;
            let __tco3 = aver_rt::AverList::prepend_owned(n, seen);
            match __tco0 { aver_rt::ListRest::Lent(__rest) => { ns = __rest; } aver_rt::ListRest::Owned(__rest) => { __hold0 = __rest; ns = &__hold0; } aver_rt::ListRest::Next => { if ::core::ptr::eq(ns, &__hold0) { aver_rt::list_step_rest(&mut __hold0); } else { __hold0 = aver_rt::list_rest(ns); } ns = &__hold0; } }
            seen = __tco3;
            continue;
        } }, Err(_) => { return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(50usize); __b.push_str(&::aver_rt::str_lit!("measure helper ")); __b }; __b.push_display(&(n)); __b }; __b.push_str(&::aver_rt::str_lit!(" is not terminating")); __b })); } }
        }
    }
        },
        _ => {
            match crate::proof_kernel::aver_generated::kernel::induct::openGate(&d, ds) { Ok(_) => { {
            let __tco0 = rest;
            let __tco3 = aver_rt::AverList::prepend_owned(n, seen);
            match __tco0 { aver_rt::ListRest::Lent(__rest) => { ns = __rest; } aver_rt::ListRest::Owned(__rest) => { __hold0 = __rest; ns = &__hold0; } aver_rt::ListRest::Next => { if ::core::ptr::eq(ns, &__hold0) { aver_rt::list_step_rest(&mut __hold0); } else { __hold0 = aver_rt::list_rest(ns); } ns = &__hold0; } }
            seen = __tco3;
            continue;
        } }, Err(_) => { return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(50usize); __b.push_str(&::aver_rt::str_lit!("measure helper ")); __b }; __b.push_display(&(n)); __b }; __b.push_str(&::aver_rt::str_lit!(" is not terminating")); __b })); } }
        }
    } } }
                        }
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

pub fn condition(
    mut d @ _: crate::proof_kernel::aver_generated::kernel::proof::Def,
    h @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let checks @ _ = {
        let __arg5 @ _ = <aver_rt::AverList<
            crate::proof_kernel::aver_generated::kernel::term::Binding,
        >>::empty();
        crate::proof_kernel::aver_generated::kernel::terminate::letChecks(&d.lets, __arg5, h, hs)
    }?;
    let body @ _ = {
        let __arg7 @ _ = {
            let __arg6 @ _ = <aver_rt::AverList<
                crate::proof_kernel::aver_generated::kernel::term::Binding,
            >>::empty();
            crate::proof_kernel::aver_generated::kernel::terminate::bindingsOf(&d.lets, __arg6)
        }?;
        crate::proof_kernel::aver_generated::kernel::subst::subst(d.body, &__arg7)
    }?;
    Ok({
        let __arg8 @ _ = aver_rt::AverList::concat(
            &crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(&h.entries),
            &aver_rt::AverList::concat(
                &checks,
                &aver_rt::AverList::prepend_owned(
                    crate::proof_kernel::aver_generated::kernel::terminate::walk(&body, h, hs)?,
                    aver_rt::AverList::empty(),
                ),
            ),
        );
        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg8)
    })
}

#[inline(always)]
pub fn bindingsOf(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut outer @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>, AverStr>
{
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>>::empty();
    let mut ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        ls;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ls;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((b, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::subst::subst(
                        b.value.clone(),
                        &outer,
                    ) {
                        Err(why @ _) => {
                            return Err(why);
                        }
                        Ok(v @ _) => {
                            let __tco0 = rest;
                            let __tco1 = aver_rt::AverList::prepend_owned(
                                crate::proof_kernel::aver_generated::kernel::term::bind(
                                    b.name.clone(),
                                    v,
                                ),
                                outer,
                            );
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ls = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    ls = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ls, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(ls);
                                    }
                                    ls = &__hold0;
                                }
                            }
                            outer = __tco1;
                            continue;
                        }
                    }
                }
                None => {
                    return Ok(outer);
                }
            }
        }
    }
}

#[inline(always)]
pub fn letChecks(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut outer @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    h @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((b, rest)) => {
                match crate::proof_kernel::aver_generated::kernel::subst::subst(
                    b.value.clone(),
                    &outer,
                ) {
                    Err(why @ _) => Err(why),
                    Ok(v @ _) => Ok(aver_rt::AverList::prepend_owned(
                        crate::proof_kernel::aver_generated::kernel::terminate::walk(&v, h, hs)?,
                        {
                            let __arg8 @ _ = aver_rt::AverList::prepend_owned(
                                crate::proof_kernel::aver_generated::kernel::term::bind(
                                    b.name.clone(),
                                    v,
                                ),
                                outer,
                            );
                            crate::proof_kernel::aver_generated::kernel::terminate::letChecks(
                                &rest, __arg8, h, hs,
                            )
                        }?,
                    )),
                }
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

pub fn walk(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    let mut t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term = t;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __t = t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(&f, hs)
                    {
                        Some(next @ _) => {
                            return crate::proof_kernel::aver_generated::kernel::terminate::callCheck(f, xs, current, &next, hs);
                        }
                        None => {
                            return Ok({
                                let __arg28 @ _ = crate::proof_kernel::aver_generated::kernel::terminate::walkAll(xs, current, hs)?;
                                crate::proof_kernel::aver_generated::kernel::terminate::andAll(
                                    &__arg28,
                                )
                            });
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                    __s_fields,
                ) => {
                    let s = &__s_fields.0;
                    let arms = &__s_fields.1;
                    match crate::proof_kernel::aver_generated::kernel::terminate::walkArms(
                        arms, current, hs,
                    )? {
                        (false, checked) => {
                            return Ok({
                                let __arg29 @ _ = aver_rt::AverList::prepend_owned(
                                    crate::proof_kernel::aver_generated::kernel::terminate::walk(
                                        s, current, hs,
                                    )?,
                                    aver_rt::AverList::empty(),
                                );
                                crate::proof_kernel::aver_generated::kernel::terminate::andAll(
                                    &__arg29,
                                )
                            });
                        }
                        (true, checked) => {
                            return Ok({
                                let __arg30 @ _ = aver_rt::AverList::from_array([crate::proof_kernel::aver_generated::kernel::terminate::walk(s, current, hs)?, crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(s.clone(), checked))]);
                                crate::proof_kernel::aver_generated::kernel::terminate::andAll(
                                    &__arg30,
                                )
                            });
                        }
                    }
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
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                    let f = __f_fields.1.clone();
                    let xs = &__f_fields.0;
                    return Ok({
                        let __arg31 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                                xs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg31)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                    let o = __o_fields.0.clone();
                    let a = &__o_fields.1;
                    let b = &__o_fields.2;
                    return Ok({
                        let __arg32 @ _ = aver_rt::AverList::from_array([
                            crate::proof_kernel::aver_generated::kernel::terminate::walk(
                                a, current, hs,
                            )?,
                            crate::proof_kernel::aver_generated::kernel::terminate::walk(
                                b, current, hs,
                            )?,
                        ]);
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg32)
                    });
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
                    return Ok({
                        let __arg33 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                                xs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg33)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return Ok({
                        let __arg34 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                                xs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg34)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return Ok({
                        let __arg35 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                                xs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg35)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return Ok({
                        let __arg36 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                                xs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg36)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let fs = &__n_fields.1;
                    return Ok({
                        let __arg37 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::walkFields(
                                fs, current, hs,
                            )?;
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg37)
                    });
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let b = &__n_fields.1;
                    let fs = &__n_fields.2;
                    return Ok({
                        let __arg38 @ _ = aver_rt::AverList::prepend_owned(
                            crate::proof_kernel::aver_generated::kernel::terminate::walk(
                                b, current, hs,
                            )?,
                            crate::proof_kernel::aver_generated::kernel::terminate::walkFields(
                                fs, current, hs,
                            )?,
                        );
                        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg38)
                    });
                }
                _ => {
                    return Ok(
                        crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
                        ),
                    );
                }
            }
        }
    }
}

#[inline(always)]
pub fn walkAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::terminate::walk(t, current, hs)?,
                crate::proof_kernel::aver_generated::kernel::terminate::walkAll(
                    &rest, current, hs,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn walkFields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::terminate::walk(
                    &f.value, current, hs,
                )?,
                crate::proof_kernel::aver_generated::kernel::terminate::walkFields(
                    &rest, current, hs,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn walkArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<
    (
        bool,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => {
                let (body, (more, checked)) = (
                    crate::proof_kernel::aver_generated::kernel::terminate::walk(
                        &a.body, current, hs,
                    )?,
                    crate::proof_kernel::aver_generated::kernel::terminate::walkArms(
                        &rest, current, hs,
                    )?,
                );
                Ok((
                    ((!(body
                        == crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
                        )))
                        | more),
                    aver_rt::AverList::prepend_owned(
                        crate::proof_kernel::aver_generated::kernel::term::Arm {
                            pattern: a.pattern.clone(),
                            body: body,
                        },
                        checked,
                    ),
                ))
            }
            None => Ok((false, aver_rt::AverList::empty())),
        }
    }
}

#[inline(always)]
pub fn callCheck(
    f @ _: AverStr,
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    next @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if (((xs).len() as i64) == ((next.params).len() as i64)) {
        {
            let __arg5 @ _ = crate::proof_kernel::aver_generated::kernel::terminate::zip(
                next.params.clone(),
                xs.clone(),
            );
            crate::proof_kernel::aver_generated::kernel::terminate::callWith(
                xs, current, next, hs, &__arg5,
            )
        }
    } else {
        Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(66usize);
                    __b.push_str(&::aver_rt::str_lit!("shrinks call to "));
                    __b
                };
                __b.push_display(&(f));
                __b
            };
            __b.push_str(&::aver_rt::str_lit!(" has the wrong number of arguments"));
            __b
        }))
    }
}

pub fn zip(
    mut ns @ _: aver_rt::AverList<AverStr>,
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __int_match_subject = (ns, xs);
        let (__lit0, __lit1) = &__int_match_subject;
        if !(*__lit0).is_empty() && !(*__lit1).is_empty() {
            let Some((n, rest)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            let Some((x, more)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::bind(n, x),
                crate::proof_kernel::aver_generated::kernel::terminate::zip(rest, more),
            )
        } else {
            aver_rt::AverList::empty()
        }
    }
}

pub fn callWith(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    current @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    next @ _: &crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let es @ _ =
        crate::proof_kernel::aver_generated::kernel::terminate::substAll(&next.entries, bs)?;
    let g @ _ = crate::proof_kernel::aver_generated::kernel::terminate::substAll(&next.guard, bs)?;
    Ok({
        let __arg7 @ _ = aver_rt::AverList::concat(
            &crate::proof_kernel::aver_generated::kernel::terminate::walkAll(xs, current, hs)?,
            &aver_rt::AverList::concat(
                &g,
                &aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(&es),
                    &aver_rt::AverList::prepend_owned(
                        crate::proof_kernel::aver_generated::kernel::terminate::lexLess(
                            es,
                            current.entries.clone(),
                        ),
                        aver_rt::AverList::empty(),
                    ),
                ),
            ),
        );
        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg7)
    })
}

#[inline(always)]
pub fn substAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::subst::subst(t.clone(), bs)?,
                crate::proof_kernel::aver_generated::kernel::terminate::substAll(&rest, bs)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn nonnegative(
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = es;
        match aver_rt::list_uncons(__list_subject) {
            Some((e, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                    crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                        ::aver_rt::str_lit!("<="),
                        crate::proof_kernel::aver_generated::kernel::term::Term::TInt(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TInt(
                                aver_rt::AverInt::from_i64(0),
                            ),
                        ),
                        e.clone(),
                    ),
                ),
                crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

pub fn lexLess(
    mut next @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut before @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> crate::proof_kernel::aver_generated::kernel::term::Term {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __int_match_subject = (next, before);
        let (__lit0, __lit1) = &__int_match_subject;
        if (*__lit0).is_empty() && (*__lit1).is_empty() {
            crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                crate::proof_kernel::aver_generated::kernel::term::Term__TBool(false),
            )
        } else if !(*__lit0).is_empty() && !(*__lit1).is_empty() {
            let Some((n, ns)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            let Some((b, bs)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            crate::proof_kernel::aver_generated::kernel::term::Term::TBi({
                let __field0 = ::aver_rt::str_lit!("Bool.or");
                let __field1 = aver_rt::AverList::from_array([
                    crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                            ::aver_rt::str_lit!("<"),
                            n.clone(),
                            b.clone(),
                        ),
                    ),
                    crate::proof_kernel::aver_generated::kernel::term::Term::TBi({
                        let __field0 = ::aver_rt::str_lit!("Bool.and");
                        let __field1 = aver_rt::AverList::from_array([
                            crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                                    ::aver_rt::str_lit!("=="),
                                    n,
                                    b,
                                ),
                            ),
                            crate::proof_kernel::aver_generated::kernel::terminate::lexLess(ns, bs),
                        ]);
                        crate::proof_kernel::aver_generated::kernel::term::Term__TBi(
                            __field1, __field0,
                        )
                    }),
                ]);
                crate::proof_kernel::aver_generated::kernel::term::Term__TBi(__field1, __field0)
            })
        } else {
            crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                crate::proof_kernel::aver_generated::kernel::term::Term__TBool(false),
            )
        }
    }
}

#[inline(always)]
pub fn andAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> crate::proof_kernel::aver_generated::kernel::term::Term {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>;
    let mut ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> =
        ts;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ts;
            match aver_rt::list_uncons(__list_subject) {
                Some((t, rest)) => {
                    let __t = t;
                    match __t.view() {
                        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(
                            ____pat3_fields,
                        ) => {
                            let __pat3 = ____pat3_fields.0.clone();
                            if __pat3 {
                                {
                                    let __tco0 = rest;
                                    __hold0 = __tco0;
                                    ts = &__hold0;
                                    continue;
                                }
                            } else {
                                {
                                    let __pat0 = crate::proof_kernel::aver_generated::kernel::terminate::andAll(&rest);
                                    {
                                        let __t = __pat0;
                                        match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(____pat1_fields) => {
            let __pat1 = ____pat1_fields.0.clone();
            if __pat1 { return t.clone(); } else { { let more = crate::proof_kernel::aver_generated::kernel::term::Term::TBool(crate::proof_kernel::aver_generated::kernel::term::Term__TBool(__pat1)); return crate::proof_kernel::aver_generated::kernel::term::Term::TBi({ let __field0 = ::aver_rt::str_lit!("Bool.and"); let __field1 = aver_rt::AverList::from_array([t.clone(), more]); crate::proof_kernel::aver_generated::kernel::term::Term__TBi(__field1, __field0) }); } }
        },
        _ => {
            let __pat2 = __t;
            return crate::proof_kernel::aver_generated::kernel::term::Term::TBi({ let __field0 = ::aver_rt::str_lit!("Bool.and"); let __field1 = aver_rt::AverList::from_array([t.clone(), __pat2]); crate::proof_kernel::aver_generated::kernel::term::Term__TBi(__field1, __field0) });
        }
    }
                                    }
                                }
                            }
                        }
                        _ => {
                            let __pat0 =
                                crate::proof_kernel::aver_generated::kernel::terminate::andAll(
                                    &rest,
                                );
                            {
                                let __t = __pat0;
                                match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(____pat1_fields) => {
            let __pat1 = ____pat1_fields.0.clone();
            if __pat1 { return t.clone(); } else { { let more = crate::proof_kernel::aver_generated::kernel::term::Term::TBool(crate::proof_kernel::aver_generated::kernel::term::Term__TBool(__pat1)); return crate::proof_kernel::aver_generated::kernel::term::Term::TBi({ let __field0 = ::aver_rt::str_lit!("Bool.and"); let __field1 = aver_rt::AverList::from_array([t.clone(), more]); crate::proof_kernel::aver_generated::kernel::term::Term__TBi(__field1, __field0) }); } }
        },
        _ => {
            let __pat2 = __t;
            return crate::proof_kernel::aver_generated::kernel::term::Term::TBi({ let __field0 = ::aver_rt::str_lit!("Bool.and"); let __field1 = aver_rt::AverList::from_array([t.clone(), __pat2]); crate::proof_kernel::aver_generated::kernel::term::Term__TBi(__field1, __field0) });
        }
    }
                            }
                        }
                    }
                }
                None => {
                    return crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
                    );
                }
            }
        }
    }
}

/// A complete closed group opens only where this member's guard holds.
pub fn gate(
    f @ _: AverStr,
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    laws @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    hyps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Hyp>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let d @ _ = crate::proof_kernel::aver_generated::kernel::proof::findDef(&f, ds);
    let l @ _ = crate::proof_kernel::aver_generated::kernel::terminate::findEnding(&f, laws);
    match (d, l) {
        (Some(defn), Some(law)) => {
            let __subject = (
                {
                    let __arg12 @ _ = {
                        let __arg10 @ _ =
                            crate::proof_kernel::aver_generated::kernel::terminate::endingDefs(
                                ds, laws,
                            );
                        {
                            let __arg11 @ _ =
                                crate::proof_kernel::aver_generated::kernel::terminate::endingDefs(
                                    ds, laws,
                                );
                            crate::proof_kernel::aver_generated::kernel::induct::component(
                                &f, &__arg10, &__arg11,
                            )
                        }
                    };
                    crate::proof_kernel::aver_generated::kernel::terminate::allClosed(__arg12, laws)
                },
                (((xs).len() as i64) == ((law.givens).len() as i64)),
            );
            match __subject {
                (Err(why), _) => Err(why),
                (_, false) => Err({
                    let __s = f;
                    let mut __b = aver_rt::Buffer::with_capacity(61usize);
                    __b.push_str(&::aver_rt::str_lit!(
                        " is called with the wrong number of arguments"
                    ));
                    __s.append_buffer(__b)
                }),
                (_, true) => {
                    let __arg15 @ _ = {
                        let __arg14 @ _ = {
                            let __arg13 @ _ =
                                crate::proof_kernel::aver_generated::kernel::proof::givenNames(
                                    &law.givens,
                                );
                            crate::proof_kernel::aver_generated::kernel::terminate::zip(__arg13, xs)
                        };
                        crate::proof_kernel::aver_generated::kernel::terminate::substAll(
                            &law.premise,
                            &__arg14,
                        )
                    }?;
                    crate::proof_kernel::aver_generated::kernel::terminate::guardHolds(
                        &__arg15, hyps,
                    )
                }
            }
        }
        _ => Err({
            let __s = f;
            let mut __b = aver_rt::Buffer::with_capacity(48usize);
            __b.push_str(&::aver_rt::str_lit!(" has no checked shrinks contract"));
            __s.append_buffer(__b)
        }),
    }
}

#[inline(always)]
pub fn allClosed(
    mut ds @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    laws @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> Result<(), AverStr> {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        aver_list_match!(ds, [] => { return Err(::aver_rt::str_lit!("an empty recursive group cannot open")); }, [d, rest] => { match crate::proof_kernel::aver_generated::kernel::terminate::findEnding(&d.name, laws) { None => { return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(67usize); __b.push_str(&::aver_rt::str_lit!("recursive function ")); __b }; __b.push_display(&(d.name)); __b }; __b.push_str(&::aver_rt::str_lit!(" has no cited closed shrinks law")); __b })); }, Some(_) => { { let __list_subject = rest.clone(); if __list_subject.is_empty() { return Ok(()); } else { {
            let __tco0 = rest;
            ds = __tco0;
            continue;
        } } } } } })
    }
}

#[inline(always)]
pub fn guardHolds(
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    hyps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Hyp>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = gs;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, __pat0)) => {
                let __list_subject = __pat0;
                if __list_subject.is_empty() {
                    if (crate::proof_kernel::aver_generated::kernel::terminate::obvious(g)
                        || crate::proof_kernel::aver_generated::kernel::terminate::hypTrue(g, hyps))
                    {
                        Ok(())
                    } else {
                        Err(::aver_rt::str_lit!(
                            "the shrinks guard does not hold at this call"
                        ))
                    }
                } else {
                    Err(::aver_rt::str_lit!(
                        "a shrinks contract has more than one guard"
                    ))
                }
            }
            None => Ok(()),
        }
    }
}

pub fn obvious(t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(
                ____pat0_fields,
            ) => {
                let __pat0 = ____pat0_fields.0.clone();
                if __pat0 { true } else { false }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(____pat1_fields) => {
                let __pat1 = &____pat1_fields.0;
                let a = &____pat1_fields.1;
                let b = &____pat1_fields.2;
                {
                    let __dispatch_subject = &**__pat1;
                    if &*__dispatch_subject == "<=" {
                        (a == b)
                    } else {
                        if &*__dispatch_subject == ">=" {
                            (a == b)
                        } else {
                            if &*__dispatch_subject == "==" {
                                (a == b)
                            } else {
                                false
                            }
                        }
                    }
                }
            }
            _ => false,
        }
    }
}

#[inline(always)]
pub fn hypTrue(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Hyp>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = hs;
        match aver_rt::list_uncons(__list_subject) {
            Some((h, rest)) => {
                ((h.eqn
                    == crate::proof_kernel::aver_generated::kernel::term::Eqn {
                        lhs: t.clone(),
                        rhs: crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
                        ),
                    })
                    || crate::proof_kernel::aver_generated::kernel::terminate::hypTrue(t, &rest))
            }
            None => false,
        }
    }
}
