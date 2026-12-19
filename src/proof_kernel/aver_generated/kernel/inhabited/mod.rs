#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

/// A finite value built from literals, empty containers and already inhabited names.
pub fn has(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Ty,
    known @ _: &aver_rt::AverList<AverStr>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyInt => true,
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyBool => true,
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyStr => true,
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyFloat => true,
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyUnit => true,
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyList(__a_fields) => {
                let a = __a_fields.0.clone();
                true
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyOption(__a_fields) => {
                let a = __a_fields.0.clone();
                true
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyMap(__k_fields) => {
                let k = __k_fields.0.clone();
                let v = __k_fields.1.clone();
                true
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyVector(__a_fields) => {
                let a = __a_fields.0.clone();
                true
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyResult(__a_fields) => {
                let a = &__a_fields.0;
                let b = &__a_fields.1;
                (crate::proof_kernel::aver_generated::kernel::inhabited::has(a, known)
                    || crate::proof_kernel::aver_generated::kernel::inhabited::has(b, known))
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyTuple(__ts_fields) => {
                let ts = &__ts_fields.0;
                crate::proof_kernel::aver_generated::kernel::inhabited::all(ts, known)
            }
            crate::proof_kernel::aver_generated::kernel::term::Ty__view::TyNamed(__n_fields) => {
                let n = __n_fields.0.clone();
                known.contains(&n)
            }
            _ => false,
        }
    }
}

#[inline(always)]
pub fn all(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Ty>,
    known @ _: &aver_rt::AverList<AverStr>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => {
                (crate::proof_kernel::aver_generated::kernel::inhabited::has(t, known)
                    && crate::proof_kernel::aver_generated::kernel::inhabited::all(&rest, known))
            }
            None => true,
        }
    }
}

#[inline(always)]
pub fn variant(
    vs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Variant>,
    known @ _: &aver_rt::AverList<AverStr>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = vs;
        match aver_rt::list_uncons(__list_subject) {
            Some((v, rest)) => {
                (crate::proof_kernel::aver_generated::kernel::inhabited::all(&v.fields, known)
                    || crate::proof_kernel::aver_generated::kernel::inhabited::variant(
                        &rest, known,
                    ))
            }
            None => false,
        }
    }
}

#[inline(always)]
pub fn sums(
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>,
    mut known @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>>::empty();
    let mut ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        ss;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ss;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    if ((!known.contains(&s.name))
                        && crate::proof_kernel::aver_generated::kernel::inhabited::variant(
                            &s.variants,
                            &known,
                        ))
                    {
                        {
                            let __tco0 = rest;
                            let __tco1 = aver_rt::AverList::prepend_owned(s.name.clone(), known);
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
                            known = __tco1;
                            continue;
                        }
                    } else {
                        {
                            let __tco0 = rest;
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
                            continue;
                        }
                    }
                }
                None => {
                    return known;
                }
            }
        }
    }
}

#[inline(always)]
pub fn records(
    rs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>,
    mut known @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>>::empty();
    let mut rs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        rs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = rs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((r, rest)) => {
                    if ((!known.contains(&r.name)) && {
                        let __arg4 @ _ =
                            crate::proof_kernel::aver_generated::kernel::types::typesOfVars(
                                &r.fields,
                            );
                        crate::proof_kernel::aver_generated::kernel::inhabited::all(&__arg4, &known)
                    }) {
                        {
                            let __tco0 = rest;
                            let __tco1 = aver_rt::AverList::prepend_owned(r.name.clone(), known);
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    rs = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    rs = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(rs, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(rs);
                                    }
                                    rs = &__hold0;
                                }
                            }
                            known = __tco1;
                            continue;
                        }
                    } else {
                        {
                            let __tco0 = rest;
                            match __tco0 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    rs = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold0 = __rest;
                                    rs = &__hold0;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(rs, &__hold0) {
                                        aver_rt::list_step_rest(&mut __hold0);
                                    } else {
                                        __hold0 = aver_rt::list_rest(rs);
                                    }
                                    rs = &__hold0;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return known;
                }
            }
        }
    }
}

/// Each changing pass adds a declared name, so there are at most as many as declarations.
#[inline(always)]
pub fn fixed(
    e @ _: &crate::proof_kernel::aver_generated::kernel::types::TyEnv,
    mut known @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<AverStr> {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        let more @ _ = {
            let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::inhabited::sums(
                &e.sums,
                known.clone(),
            );
            crate::proof_kernel::aver_generated::kernel::inhabited::records(&e.recs, __arg3)
        };
        if (((more).len() as i64) == ((known).len() as i64)) {
            return known;
        } else {
            {
                let __tco1 = more;
                known = __tco1;
                continue;
            }
        }
    }
}

#[inline(always)]
pub fn need(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Ty,
    name @ _: AverStr,
    kind @ _: AverStr,
    known @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if crate::proof_kernel::aver_generated::kernel::inhabited::has(t, known) {
        Ok(())
    } else {
        Err({
            let __s = kind;
            let mut __b = aver_rt::Buffer::with_capacity(100usize);
            __b.push_str(&::aver_rt::str_lit!(" "));
            __b.push_display(&(name));
            __b.push_str(&::aver_rt::str_lit!(" has result type "));
            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::types::show(t)));
            __b.push_str(&::aver_rt::str_lit!(", which is not evidently inhabited"));
            __s.append_buffer(__b)
        })
    }
}

#[inline(always)]
pub fn defs(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    known @ _: &aver_rt::AverList<AverStr>,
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
                    let _ = crate::proof_kernel::aver_generated::kernel::inhabited::need(
                        &d.ret,
                        d.name.clone(),
                        ::aver_rt::str_lit!("function"),
                        known,
                    )?;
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
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

#[inline(always)]
pub fn sigs(
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>,
    known @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>>::empty();
    let mut ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        ss;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ss;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::inhabited::need(
                        &s.ret,
                        s.name.clone(),
                        ::aver_rt::str_lit!("function"),
                        known,
                    )?;
                    {
                        let __tco0 = rest;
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
                        continue;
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
pub fn consts(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
    known @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>>::empty();
    let mut cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        cs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = cs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((c, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::inhabited::need(
                        &c.ty,
                        c.name.clone(),
                        ::aver_rt::str_lit!("module-level binding"),
                        known,
                    )?;
                    {
                        let __tco0 = rest;
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                cs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                cs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(cs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(cs);
                                }
                                cs = &__hold0;
                            }
                        }
                        continue;
                    }
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

/// Definitions, opaque signatures and constants must all denote values of inhabited types.
pub fn check(
    e @ _: &crate::proof_kernel::aver_generated::kernel::types::TyEnv,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let known @ _ = {
        let __arg4 @ _ = <aver_rt::AverList<AverStr>>::empty();
        crate::proof_kernel::aver_generated::kernel::inhabited::fixed(e, __arg4)
    };
    crate::proof_kernel::aver_generated::kernel::inhabited::defs(&e.defs, &known)?;
    crate::proof_kernel::aver_generated::kernel::inhabited::sigs(&e.sigs, &known)?;
    crate::proof_kernel::aver_generated::kernel::inhabited::consts(&e.consts, &known)
}
