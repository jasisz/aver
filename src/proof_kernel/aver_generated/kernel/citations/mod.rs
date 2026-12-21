#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[allow(non_camel_case_types)]
enum __MutualTco1 {
    Walk(
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
        aver_rt::AverList<AverStr>,
    ),
    CheckedThen(
        crate::proof_kernel::aver_generated::kernel::proof::Law,
        crate::proof_kernel::aver_generated::kernel::proof::Script,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
        aver_rt::AverList<AverStr>,
    ),
}

fn __mutual_tco_trampoline_1(
    mut __state: __MutualTco1,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    path @ _: &aver_rt::AverList<AverStr>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    loop {
        __state = match __state {
            __MutualTco1::Walk(mut ls @ _, mut checked @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                aver_list_match!(ls, [] => { return Ok(checked) }, [l, rest] => { { let __subject = (crate::proof_kernel::aver_generated::kernel::terminate::sameOwner(&l, &*es, &*group), path.contains(&l.key), crate::proof_kernel::aver_generated::kernel::citations::find(&l.key, &*ss)); match __subject {
        (true, _, _) => {
            return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(91usize); __b.push_str(&::aver_rt::str_lit!("termination citation ")); __b }; __b.push_display(&(l.key)); __b }; __b.push_str(&::aver_rt::str_lit!(" belongs to or depends on the same recursive component")); __b }))
        },
        (_, true, _) => {
            return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(51usize); __b.push_str(&::aver_rt::str_lit!("termination citation cycle through ")); __b }; __b.push_display(&(l.key)); __b }))
        },
        (_, _, None) => {
            return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(57usize); __b.push_str(&::aver_rt::str_lit!("termination citation ")); __b }; __b.push_display(&(l.key)); __b }; __b.push_str(&::aver_rt::str_lit!(" has no closed proof")); __b }))
        },
        (_, _, Some(s)) => {
            if ((s.obligation == l) && (s.ends == crate::proof_kernel::aver_generated::kernel::citations::endsOf(&l, &*es))) { if checked.contains(&l.key) { __MutualTco1::Walk(rest, checked) } else { __MutualTco1::CheckedThen(l, s, rest, checked) } } else { return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(71usize); __b.push_str(&::aver_rt::str_lit!("termination citation ")); __b }; __b.push_display(&(l.key)); __b }; __b.push_str(&::aver_rt::str_lit!(" differs from its proved statement")); __b })) }
        }
    } } })
            }
            __MutualTco1::CheckedThen(mut l @ _, mut s @ _, mut rest @ _, mut checked @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                let more @ _ = {
                    let __arg10 @ _ = aver_rt::AverList::prepend(l.key.clone(), &*path);
                    crate::proof_kernel::aver_generated::kernel::citations::walk(
                        s.laws.clone(),
                        &s.endings,
                        &*ss,
                        &*group,
                        &__arg10,
                        checked,
                    )
                }?;
                crate::proof_kernel::aver_generated::kernel::citations::checkProof(s)?;
                let __arg11 @ _ = aver_rt::AverList::prepend_owned(l.key, more);
                __MutualTco1::Walk(rest, __arg11)
            }
        };
    }
}

pub fn walk(
    ls @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    path @ _: &aver_rt::AverList<AverStr>,
    checked @ _: aver_rt::AverList<AverStr>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    __mutual_tco_trampoline_1(__MutualTco1::Walk(ls, checked), &es, &ss, &group, &path)
}

pub fn checkedThen(
    l @ _: crate::proof_kernel::aver_generated::kernel::proof::Law,
    s @ _: crate::proof_kernel::aver_generated::kernel::proof::Script,
    rest @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
    group @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    path @ _: &aver_rt::AverList<AverStr>,
    checked @ _: aver_rt::AverList<AverStr>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    __mutual_tco_trampoline_1(
        __MutualTco1::CheckedThen(l, s, rest, checked),
        &es,
        &ss,
        &group,
        &path,
    )
}

#[inline(always)]
pub fn read(
    text @ _: AverStr,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Script, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let __arg1 @ _ = crate::proof_kernel::aver_generated::kernel::sexp::readAll(text)?;
    crate::proof_kernel::aver_generated::kernel::decode::script(&__arg1)
}

#[inline(always)]
pub fn readAll(
    mut texts @ _: aver_rt::AverList<AverStr>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>, AverStr>
{
    crate::proof_kernel::cancel_checkpoint();
    aver_list_match!(texts, [] => Ok(aver_rt::AverList::empty()), [text, rest] => Ok(aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::citations::read(text)?, crate::proof_kernel::aver_generated::kernel::citations::readAll(rest)?)))
}

/// The root and every citation have checked proofs, with no forbidden dependency.
pub fn check(
    text @ _: AverStr,
    mut evidence @ _: aver_rt::AverList<AverStr>,
) -> Result<AverStr, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let root @ _ = crate::proof_kernel::aver_generated::kernel::citations::read(text)?;
    let scripts @ _ = crate::proof_kernel::aver_generated::kernel::citations::readAll(evidence)?;
    let ds @ _ = {
        let __arg6 @ _ = aver_rt::AverList::prepend(root.clone(), &scripts);
        {
            let __arg7 @ _ = <aver_rt::AverList<
                crate::proof_kernel::aver_generated::kernel::proof::Def,
            >>::empty();
            crate::proof_kernel::aver_generated::kernel::citations::definitions(&__arg6, __arg7)
        }
    }?;
    let group @ _ =
        crate::proof_kernel::aver_generated::kernel::induct::component(&root.ends, &ds, &ds);
    if (&*root.ends == "") {
        Err(::aver_rt::str_lit!(
            "citation closure requires a termination obligation"
        ))
    } else {
        {
            let _ = {
                let __arg8 @ _ = aver_rt::AverList::prepend_owned(
                    root.obligation.key.clone(),
                    aver_rt::AverList::empty(),
                );
                {
                    let __arg9 @ _ = <aver_rt::AverList<AverStr>>::empty();
                    crate::proof_kernel::aver_generated::kernel::citations::walk(
                        root.laws.clone(),
                        &root.endings,
                        &scripts,
                        &group,
                        &__arg8,
                        __arg9,
                    )
                }
            }?;
            crate::proof_kernel::aver_generated::kernel::citations::checkProof(root)
        }
    }
}

#[inline(always)]
pub fn definitions(
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
    mut ds @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>, AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>>::empty();
    let mut ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        ss;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ss;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    let __tco0 = rest;
                    let __tco1 = crate::proof_kernel::aver_generated::kernel::citations::mergeDefs(
                        &s.defs, ds,
                    )?;
                    match __tco0 {
                        aver_rt::ListRest::Lent(__rest) => {
                            ss = __rest;
                        }
                        aver_rt::ListRest::Owned(__rest) => {
                            __hold0 = __rest;
                            ss = &__hold0;
                        }
                        aver_rt::ListRest::Next => {
                            if ::core::ptr::eq(ss, &__hold0) {
                                aver_rt::list_step_rest(&mut __hold0);
                            } else {
                                __hold0 = aver_rt::list_rest(ss);
                            }
                            ss = &__hold0;
                        }
                    }
                    ds = __tco1;
                    continue;
                }
                None => {
                    return Ok(ds);
                }
            }
        }
    }
}

#[inline(always)]
pub fn mergeDefs(
    more @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut ds @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>, AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>>::empty();
    let mut more @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        more;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = more;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((d, rest)) => {
                    match crate::proof_kernel::aver_generated::kernel::proof::findDef(&d.name, &ds)
                    {
                        None => {
                            let __tco0 = rest;
                            let __tco1 = aver_rt::AverList::prepend_owned(d.clone(), ds);
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    more = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    more = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(more, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(more);
                                    }
                                    more = &__hold0;
                                }
                            }
                            ds = __tco1;
                            continue;
                        }
                        Some(known @ _) => {
                            if (&(known) == d) {
                                {
                                    let __tco0 = rest;
                                    match __tco0 {
                                        aver_rt::ListRest::Lent(__rest) => {
                                            more = __rest;
                                        }
                                        aver_rt::ListRest::Owned(__rest) => {
                                            __hold0 = __rest;
                                            more = &__hold0;
                                        }
                                        aver_rt::ListRest::Next => {
                                            if ::core::ptr::eq(more, &__hold0) {
                                                aver_rt::list_step_rest(&mut __hold0);
                                            } else {
                                                __hold0 = aver_rt::list_rest(more);
                                            }
                                            more = &__hold0;
                                        }
                                    }
                                    continue;
                                }
                            } else {
                                return Err(aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(55usize);
                                        __b.push_str(&::aver_rt::str_lit!(
                                            "citation proofs disagree on definition "
                                        ));
                                        __b
                                    };
                                    __b.push_display(&(d.name));
                                    __b
                                }));
                            }
                        }
                    }
                }
                None => {
                    return Ok(ds);
                }
            }
        }
    }
}

#[inline(always)]
pub fn find(
    key @ _: &AverStr,
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
) -> Option<crate::proof_kernel::aver_generated::kernel::proof::Script> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>>::empty();
    let mut ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        ss;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ss;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    if (&(s.obligation.key) == key) {
                        return Some(s.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ss = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ss = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ss, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ss);
                                    }
                                    ss = &__hold1;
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

/// The function a cited law says ends, or empty for a plain one.
#[inline(always)]
pub fn endsOf(
    law @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Ending>,
) -> AverStr {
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
                    if (e.law.key == law.key) {
                        return e.f.clone();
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
                    return ::aver_rt::str_lit!("");
                }
            }
        }
    }
}

/// Joint publication has the same independent closure check, with its complete group forbidden.
pub fn checkProof(
    mut s @ _: crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<AverStr, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = &s.proof;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PJoint(
                __root_fields,
            ) => {
                let root = __root_fields.0.clone();
                let results = __root_fields.1.clone();
                let proofs = __root_fields.2.clone();
                let evidence = __root_fields.3.clone();
                crate::proof_kernel::aver_generated::kernel::citations::joint(s, &root, &evidence)
            }
            _ => crate::proof_kernel::aver_generated::kernel::check::checkScript(s),
        }
    }
}

pub fn joint(
    mut s @ _: crate::proof_kernel::aver_generated::kernel::proof::Script,
    root @ _: &AverStr,
    offered @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
) -> Result<AverStr, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let evidence @ _ =
        crate::proof_kernel::aver_generated::kernel::citations::jointEvidence(offered);
    crate::proof_kernel::aver_generated::kernel::joint::agree(&s, &evidence)?;
    let ds @ _ = {
        let __arg8 @ _ = aver_rt::AverList::prepend(s.clone(), &evidence);
        {
            let __arg9 @ _ = <aver_rt::AverList<
                crate::proof_kernel::aver_generated::kernel::proof::Def,
            >>::empty();
            crate::proof_kernel::aver_generated::kernel::citations::definitions(&__arg8, __arg9)
        }
    }?;
    let group @ _ = crate::proof_kernel::aver_generated::kernel::induct::component(root, &ds, &ds);
    {
        let __arg10 @ _ =
            aver_rt::AverList::prepend_owned(s.obligation.key.clone(), aver_rt::AverList::empty());
        {
            let __arg11 @ _ = <aver_rt::AverList<AverStr>>::empty();
            crate::proof_kernel::aver_generated::kernel::citations::walk(
                s.laws.clone(),
                &s.endings,
                &evidence,
                &group,
                &__arg10,
                __arg11,
            )
        }
    }?;
    crate::proof_kernel::aver_generated::kernel::check::checkScript(s)
}

#[inline(always)]
pub fn jointEvidence(
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => {
                let __t = &s.proof;
                match __t.view() {
                    crate::proof_kernel::aver_generated::kernel::proof::Proof__view::PJoint(
                        __root_fields,
                    ) => {
                        let root = __root_fields.0.clone();
                        let results = __root_fields.1.clone();
                        let proofs = __root_fields.2.clone();
                        let more = __root_fields.3.clone();
                        aver_rt::AverList::prepend_owned(s.clone(), {
                            let __arg7 @ _ = aver_rt::AverList::concat(&more, &rest);
                            crate::proof_kernel::aver_generated::kernel::citations::jointEvidence(
                                &__arg7,
                            )
                        })
                    }
                    _ => aver_rt::AverList::prepend_owned(
                        s.clone(),
                        crate::proof_kernel::aver_generated::kernel::citations::jointEvidence(
                            &rest,
                        ),
                    ),
                }
            }
            None => aver_rt::AverList::empty(),
        }
    }
}
