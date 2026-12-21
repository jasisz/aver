#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[inline(always)]
pub fn fields(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => aver_rt::AverList::prepend_owned(
                f.value.clone(),
                crate::proof_kernel::aver_generated::kernel::joint_terms::fields(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

pub fn children(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__x_fields) => {
                let x = &__x_fields.0;
                let f = __x_fields.1.clone();
                aver_rt::AverList::prepend_owned(x.clone(), aver_rt::AverList::empty())
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__x_fields) => {
                let x = &__x_fields.0;
                aver_rt::AverList::prepend_owned(x.clone(), aver_rt::AverList::empty())
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                let o = __o_fields.0.clone();
                let a = &__o_fields.1;
                let b = &__o_fields.2;
                aver_rt::AverList::from_array([a.clone(), b.clone()])
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = &__f_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(__xs_fields) => {
                let xs = &__xs_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(__xs_fields) => {
                let xs = &__xs_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(__xs_fields) => {
                let xs = &__xs_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__n_fields) => {
                let n = __n_fields.0.clone();
                let fs = &__n_fields.1;
                crate::proof_kernel::aver_generated::kernel::joint_terms::fields(fs)
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                let n = __n_fields.0.clone();
                let b = &__n_fields.1;
                let fs = &__n_fields.2;
                aver_rt::AverList::prepend_owned(
                    b.clone(),
                    crate::proof_kernel::aver_generated::kernel::joint_terms::fields(fs),
                )
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(__s_fields) => {
                let s = &__s_fields.0;
                let arms = &__s_fields.1;
                aver_rt::AverList::prepend_owned(
                    s.clone(),
                    crate::proof_kernel::aver_generated::kernel::joint_terms::armBodies(arms),
                )
            }
            _ => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn armBodies(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => aver_rt::AverList::prepend_owned(
                a.body.clone(),
                crate::proof_kernel::aver_generated::kernel::joint_terms::armBodies(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

pub fn newFields(
    mut fs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __int_match_subject = (fs, xs);
        let (__lit0, __lit1) = &__int_match_subject;
        if !(*__lit0).is_empty() && !(*__lit1).is_empty() {
            let Some((f, rest)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            let Some((x, more)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Field {
                    name: f.name,
                    value: x,
                },
                crate::proof_kernel::aver_generated::kernel::joint_terms::newFields(rest, more),
            )
        } else {
            aver_rt::AverList::empty()
        }
    }
}

pub fn rebuild(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> crate::proof_kernel::aver_generated::kernel::term::Term {
    crate::proof_kernel::cancel_checkpoint();
    {
        let (__pat0, __pat1) = (t.clone(), xs.clone());
        {
            let __t = __pat0;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__x_fields) => {
                    let x = __x_fields.0.clone();
                    let f = __x_fields.1.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((a, __pat2)) => {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    crate::proof_kernel::aver_generated::kernel::term::Term::TGet(crate::proof_kernel::aver_generated::kernel::term::Term__TGet(a.clone(), f))
                                } else {
                                    t
                                }
                            }
                            None => t,
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TNeg(__x_fields) => {
                    let x = __x_fields.0.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((a, __pat3)) => {
                                let __list_subject = __pat3;
                                if __list_subject.is_empty() {
                                    crate::proof_kernel::aver_generated::kernel::term::Term::TNeg(crate::proof_kernel::aver_generated::kernel::term::Term__TNeg(a.clone()))
                                } else {
                                    t
                                }
                            }
                            None => t,
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__o_fields) => {
                    let o = __o_fields.0.clone();
                    let a = __o_fields.1.clone();
                    let b = __o_fields.2.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((x, __pat4)) => {
                                let __list_subject = __pat4;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((y, __pat5)) => {
                                        let __list_subject = __pat5;
                                        if __list_subject.is_empty() {
                                            crate::proof_kernel::aver_generated::kernel::term::Term::TOp(crate::proof_kernel::aver_generated::kernel::term::Term__TOp(o, x.clone(), y.clone()))
                                        } else {
                                            t
                                        }
                                    }
                                    None => t,
                                }
                            }
                            None => t,
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let old = __f_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TCall({
                        let __field0 = f;
                        let __field1 = xs;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TCall(
                            __field1, __field0,
                        )
                    })
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__f_fields) => {
                    let f = __f_fields.1.clone();
                    let old = __f_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TBi({
                        let __field0 = f;
                        let __field1 = xs;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TBi(
                            __field1, __field0,
                        )
                    })
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(
                    __f_fields,
                ) => {
                    let f = __f_fields.1.clone();
                    let old = __f_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TCtor({
                        let __field0 = f;
                        let __field1 = xs;
                        crate::proof_kernel::aver_generated::kernel::term::Term__TCtor(
                            __field1, __field0,
                        )
                    })
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __old_fields,
                ) => {
                    let old = __old_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TParts(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TParts(xs),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __old_fields,
                ) => {
                    let old = __old_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TList(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TList(xs),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __old_fields,
                ) => {
                    let old = __old_fields.0.clone();
                    crate::proof_kernel::aver_generated::kernel::term::Term::TTuple(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TTuple(xs),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(_) => {
                    let (n, fs, __tok0,) = match __t.try_take_reusing::<crate::proof_kernel::aver_generated::kernel::term::Term__TRec>() { Ok((__f, __tok0)) => (__f.0, __f.1, __tok0,), Err(__t) => match __t.view() { crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__f) => (__f.0.clone(), __f.1.clone(), aver_rt::thin::Reuse::empty(),), _ => unreachable!() } };
                    crate::proof_kernel::aver_generated::kernel::term::Term::new_in(
                        [&__tok0],
                        crate::proof_kernel::aver_generated::kernel::term::Term__TRec(
                            n,
                            crate::proof_kernel::aver_generated::kernel::joint_terms::newFields(
                                fs, xs,
                            ),
                        ),
                    )
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__n_fields) => {
                    let n = __n_fields.0.clone();
                    let b = __n_fields.1.clone();
                    let fs = &__n_fields.2;
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) { Some((x, rest)) => { crate::proof_kernel::aver_generated::kernel::term::Term::TUpd(crate::proof_kernel::aver_generated::kernel::term::Term__TUpd(n, x.clone(), crate::proof_kernel::aver_generated::kernel::joint_terms::newFields(fs.clone(), rest))) }, None => { t } }
                    }
                }
                _ => t,
            }
        }
    }
}

pub fn names(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
                let n = __n_fields.0.clone();
                aver_rt::AverList::prepend_owned(n, aver_rt::AverList::empty())
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(__s_fields) => {
                let s = &__s_fields.0;
                let arms = &__s_fields.1;
                aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::joint_terms::names(s),
                    &crate::proof_kernel::aver_generated::kernel::joint_terms::armNames(arms),
                )
            }
            _ => {
                let __arg4 @ _ =
                    crate::proof_kernel::aver_generated::kernel::joint_terms::children(t);
                crate::proof_kernel::aver_generated::kernel::joint_terms::namesAll(&__arg4)
            }
        }
    }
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
                &crate::proof_kernel::aver_generated::kernel::joint_terms::names(t),
                &crate::proof_kernel::aver_generated::kernel::joint_terms::namesAll(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn armNames(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = xs;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::subst::patNames(&a.pattern),
                &aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::joint_terms::names(&a.body),
                    &crate::proof_kernel::aver_generated::kernel::joint_terms::armNames(&rest),
                ),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn clashes(p @ _: AverStr, ns @ _: &aver_rt::AverList<AverStr>) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ns;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((n, rest)) => {
                (n.starts_with(&*p)
                    || crate::proof_kernel::aver_generated::kernel::joint_terms::clashes(p, &rest))
            }
            None => false,
        }
    }
}

#[inline(always)]
pub fn prefix(mut p @ _: AverStr, ns @ _: &aver_rt::AverList<AverStr>) -> AverStr {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        if crate::proof_kernel::aver_generated::kernel::joint_terms::clashes(p.clone(), ns) {
            {
                let __tco0 = (p + &::aver_rt::str_lit!("_"));
                p = __tco0;
                continue;
            }
        } else {
            return p;
        }
    }
}

#[inline(always)]
pub fn variables(
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
    count @ _: aver_rt::AverInt,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    if (count > aver_rt::AverInt::from_i64(0)) {
        aver_rt::AverList::prepend_owned(
            crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
                crate::proof_kernel::aver_generated::kernel::term::Term__TVar(
                    aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(32usize);
                            __b.push_display(&(p));
                            __b
                        };
                        __b.push_display(&(i));
                        __b
                    }),
                ),
            ),
            crate::proof_kernel::aver_generated::kernel::joint_terms::variables(
                p,
                i.add_owned(&aver_rt::AverInt::from_i64(1)),
                count.sub_owned(&aver_rt::AverInt::from_i64(1)),
            ),
        )
    } else {
        aver_rt::AverList::empty()
    }
}

pub fn renamed(
    n @ _: AverStr,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> AverStr {
    crate::proof_kernel::cancel_checkpoint();
    match crate::proof_kernel::aver_generated::kernel::subst::lookup(&n, bs) {
        Some(__pat0) => {
            let __t = __pat0;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(_) => {
                    let (v,) = match __t
                        .try_take::<crate::proof_kernel::aver_generated::kernel::term::Term__TVar>(
                    ) {
                        Ok(__f) => (__f.0,),
                        Err(__t) => match __t.view() {
                            crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(
                                __f,
                            ) => (__f.0.clone(),),
                            _ => unreachable!(),
                        },
                    };
                    v
                }
                _ => n,
            }
        }
        _ => n,
    }
}

pub fn pattern(
    mut p @ _: crate::proof_kernel::aver_generated::kernel::term::Pat,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> crate::proof_kernel::aver_generated::kernel::term::Pat {
    crate::proof_kernel::cancel_checkpoint();
    match &p {
        crate::proof_kernel::aver_generated::kernel::term::Pat::PVar(n) => {
            let n = n.clone();
            crate::proof_kernel::aver_generated::kernel::term::Pat::PVar(
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamed(n, bs),
            )
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCons(h, t) => {
            let h = h.clone();
            let t = t.clone();
            crate::proof_kernel::aver_generated::kernel::term::Pat::PCons(
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamed(h, bs),
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamed(t, bs),
            )
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(c, ns) => {
            let c = c.clone();
            crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(
                c,
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamedAll(ns, bs),
            )
        }
        crate::proof_kernel::aver_generated::kernel::term::Pat::PTuple(ps) => {
            crate::proof_kernel::aver_generated::kernel::term::Pat::PTuple(
                crate::proof_kernel::aver_generated::kernel::joint_terms::patterns(ps, bs),
            )
        }
        _ => p,
    }
}

#[inline(always)]
pub fn renamedAll(
    ns @ _: &aver_rt::AverList<AverStr>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ns;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((n, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamed(n, bs),
                crate::proof_kernel::aver_generated::kernel::joint_terms::renamedAll(&rest, bs),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn patterns(
    ps @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Pat>,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Pat> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ps;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::joint_terms::pattern(p.clone(), bs),
                crate::proof_kernel::aver_generated::kernel::joint_terms::patterns(&rest, bs),
            ),
            None => aver_rt::AverList::empty(),
        }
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
                crate::proof_kernel::aver_generated::kernel::joint_terms::zip(rest, more),
            )
        } else {
            aver_rt::AverList::empty()
        }
    }
}

/// Rename all arm binders before moving a continuation under any of them.
#[inline(always)]
pub fn alpha(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
) -> Result<
    (
        crate::proof_kernel::aver_generated::kernel::term::Term,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    __lent_alpha(&t, p, i)
}

/// Rename all arm binders before moving a continuation under any of them.
pub fn __lent_alpha(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
) -> Result<
    (
        crate::proof_kernel::aver_generated::kernel::term::Term,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(__s_fields) => {
                let s = &__s_fields.0;
                let arms = &__s_fields.1;
                {
                    let (subject, j) =
                        crate::proof_kernel::aver_generated::kernel::joint_terms::__lent_alpha(
                            s,
                            p.clone(),
                            i,
                        )?;
                    {
                        let (more, k) =
                            crate::proof_kernel::aver_generated::kernel::joint_terms::alphaArms(
                                arms, p, j,
                            )?;
                        Ok((
                            crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(
                                    subject, more,
                                ),
                            ),
                            k,
                        ))
                    }
                }
            }
            _ => {
                let (xs, j) = {
                    let __arg11 @ _ =
                        crate::proof_kernel::aver_generated::kernel::joint_terms::children(t);
                    crate::proof_kernel::aver_generated::kernel::joint_terms::alphaAll(
                        &__arg11, p, i,
                    )
                }?;
                Ok((
                    crate::proof_kernel::aver_generated::kernel::joint_terms::rebuild(
                        t.clone(),
                        xs,
                    ),
                    j,
                ))
            }
        }
    }
}

#[inline(always)]
pub fn alphaAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
) -> Result<
    (
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => {
                let (x, j) = crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(
                    t.clone(),
                    p.clone(),
                    i,
                )?;
                {
                    let (xs, k) =
                        crate::proof_kernel::aver_generated::kernel::joint_terms::alphaAll(
                            &rest, p, j,
                        )?;
                    Ok((aver_rt::AverList::prepend_owned(x, xs), k))
                }
            }
            None => Ok((aver_rt::AverList::empty(), i)),
        }
    }
}

#[inline(always)]
pub fn alphaArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
) -> Result<
    (
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => {
                let __arg5 @ _ =
                    crate::proof_kernel::aver_generated::kernel::subst::patNames(&a.pattern);
                crate::proof_kernel::aver_generated::kernel::joint_terms::alphaArm(
                    a.clone(),
                    &rest,
                    p,
                    i,
                    &__arg5,
                )
            }
            None => Ok((aver_rt::AverList::empty(), i)),
        }
    }
}

pub fn alphaArm(
    mut a @ _: crate::proof_kernel::aver_generated::kernel::term::Arm,
    rest @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    p @ _: AverStr,
    i @ _: aver_rt::AverInt,
    ns @ _: &aver_rt::AverList<AverStr>,
) -> Result<
    (
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    let bs @ _ = {
        let __arg12 @ _ = {
            let __arg11 @ _ = aver_rt::AverInt::from_i64(((ns).len() as i64));
            crate::proof_kernel::aver_generated::kernel::joint_terms::variables(
                p.clone(),
                i.clone(),
                __arg11,
            )
        };
        crate::proof_kernel::aver_generated::kernel::joint_terms::zip(ns.clone(), __arg12)
    };
    let body @ _ = crate::proof_kernel::aver_generated::kernel::subst::subst(a.body, &bs)?;
    {
        let (x, j) = {
            let __arg13 @ _ = i.add_owned(&aver_rt::AverInt::from_i64(((ns).len() as i64)));
            crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(
                body,
                p.clone(),
                __arg13,
            )
        }?;
        {
            let (xs, k) =
                crate::proof_kernel::aver_generated::kernel::joint_terms::alphaArms(rest, p, j)?;
            Ok((
                aver_rt::AverList::prepend_owned(
                    crate::proof_kernel::aver_generated::kernel::term::Arm {
                        pattern: crate::proof_kernel::aver_generated::kernel::joint_terms::pattern(
                            a.pattern, &bs,
                        ),
                        body: x,
                    },
                    xs,
                ),
                k,
            ))
        }
    }
}
