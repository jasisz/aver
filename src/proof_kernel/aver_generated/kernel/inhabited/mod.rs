#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

/// Every function the script defines or only names has a result type with a value.
pub fn check(
    e @ _: &crate::proof_kernel::aver_generated::kernel::types::TyEnv,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let known @ _ = {
        let __arg3 @ _ = <aver_rt::AverList<AverStr>>::empty();
        crate::proof_kernel::aver_generated::kernel::types::inhabitedNames(e, __arg3)
    };
    crate::proof_kernel::aver_generated::kernel::inhabited::defs(&e.defs, &known)?;
    crate::proof_kernel::aver_generated::kernel::inhabited::sigs(&e.sigs, &known)
}

/// One declared result type, or the refusal that names it.
#[inline(always)]
pub fn need(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Ty,
    what @ _: AverStr,
    known @ _: &aver_rt::AverList<AverStr>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if crate::proof_kernel::aver_generated::kernel::types::inhabitedBy(t, known) {
        Ok(())
    } else {
        Err({
            let __s = what;
            let mut __b = aver_rt::Buffer::with_capacity(83usize);
            __b.push_str(&::aver_rt::str_lit!(" has result type "));
            __b.push_display(&(crate::proof_kernel::aver_generated::kernel::types::show(t)));
            __b.push_str(&::aver_rt::str_lit!(", which is not evidently inhabited"));
            __s.append_buffer(__b)
        })
    }
}

/// Every definition's result type.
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
                    let _ = {
                        let __arg4 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(25usize);
                                __b.push_str(&::aver_rt::str_lit!("function "));
                                __b
                            };
                            __b.push_display(&(d.name));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::inhabited::need(
                            &d.ret, __arg4, known,
                        )
                    }?;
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

/// Every result type of a function the script only names.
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
                    let _ = {
                        let __arg4 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(25usize);
                                __b.push_str(&::aver_rt::str_lit!("function "));
                                __b
                            };
                            __b.push_display(&(s.name));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::inhabited::need(
                            &s.ret, __arg4, known,
                        )
                    }?;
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
