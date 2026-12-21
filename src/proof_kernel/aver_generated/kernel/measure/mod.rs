#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Smaller {
    pub law: crate::proof_kernel::aver_generated::kernel::proof::Law,
    pub entries: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
}

impl PartialOrd for Smaller {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Smaller {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.entries.cmp(&other.entries))
            .then_with(|| self.law.cmp(&other.law))
    }
}

impl aver_rt::AverDisplay for Smaller {
    fn aver_display(&self) -> String {
        format!(
            "Smaller({})",
            vec![
                format!("law: {}", self.law.aver_display_inner()),
                format!("entries: {}", self.entries.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

/// One ordinary script per claim, its hypotheses among its laws. The published statement is one of the claims, and no claim may say that a function ends.
pub fn goals(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>, AverStr>
{
    crate::proof_kernel::cancel_checkpoint();
    {
        let __arg5 @ _ = (&*s.ends == "");
        {
            let __arg6 @ _ = aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(59usize);
                        __b.push_str(&::aver_rt::str_lit!(
                            "a measure induction cannot prove that "
                        ));
                        __b
                    };
                    __b.push_display(&(s.ends));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(" ends"));
                __b
            });
            crate::proof_kernel::aver_generated::kernel::measure::same(__arg5, __arg6)
        }
    }?;
    {
        let __arg7 @ _ = crate::proof_kernel::aver_generated::kernel::measure::sizes(
            claims,
            crate::proof_kernel::aver_generated::kernel::measure::width(claims),
        );
        crate::proof_kernel::aver_generated::kernel::measure::same(
            __arg7,
            ::aver_rt::str_lit!("the measures of the claims differ in length or are empty"),
        )
    }?;
    {
        let __arg8 @ _ =
            crate::proof_kernel::aver_generated::kernel::measure::states(claims, &s.obligation);
        crate::proof_kernel::aver_generated::kernel::measure::same(
            __arg8,
            ::aver_rt::str_lit!("none of the measure induction's claims is the statement to prove"),
        )
    }?;
    let __arg12 @ _ = {
        let __arg10 @ _ = {
            let __arg9 @ _ =
                crate::proof_kernel::aver_generated::kernel::measure::claimNames(claims);
            crate::proof_kernel::aver_generated::kernel::joint_terms::prefix(
                ::aver_rt::str_lit!("__smaller_"),
                &__arg9,
            )
        };
        crate::proof_kernel::aver_generated::kernel::measure::smaller(claims, __arg10)
    };
    let __arg13 @ _ = {
        let __arg11 @ _ = crate::proof_kernel::aver_generated::kernel::measure::claimNames(claims);
        crate::proof_kernel::aver_generated::kernel::joint_terms::prefix(
            ::aver_rt::str_lit!("__measure_"),
            &__arg11,
        )
    };
    crate::proof_kernel::aver_generated::kernel::measure::each(claims, &__arg12, __arg13, s)
}

/// For each claim, the statement its proof must prove, then the claims at smaller measures that proof may cite.
pub fn hypotheses(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
) -> Result<
    aver_rt::AverList<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>>,
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    Ok({
        let __arg2 @ _ = crate::proof_kernel::aver_generated::kernel::measure::goals(s, claims)?;
        {
            let __arg3 @ _ = ((claims).len() as i64);
            crate::proof_kernel::aver_generated::kernel::measure::added(&__arg2, __arg3)
        }
    })
}

/// The statement of each script and its first n laws.
#[inline(always)]
pub fn added(
    ss @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
    n @ _: i64,
) -> aver_rt::AverList<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => aver_rt::AverList::prepend_owned(
                aver_rt::AverList::prepend_owned(s.obligation.clone(), {
                    let __xs = &(s.laws);
                    let __n = aver_rt::clamp_list_count_i64(n);
                    aver_rt::AverList::from_items_len(__xs.len().min(__n), __xs.iter().cloned())
                }),
                crate::proof_kernel::aver_generated::kernel::measure::added(&rest, n),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// A script with nothing in it.
pub fn nothing() -> crate::proof_kernel::aver_generated::kernel::proof::Script {
    crate::proof_kernel::cancel_checkpoint();
    Box::new(
        crate::proof_kernel::aver_generated::kernel::proof::Script__Fields {
            obligation: crate::proof_kernel::aver_generated::kernel::measure::plainLaw(
                ::aver_rt::str_lit!("k"),
            ),
            ends: ::aver_rt::str_lit!(""),
            endings: aver_rt::AverList::empty(),
            shrinks: aver_rt::AverList::empty(),
            defs: aver_rt::AverList::empty(),
            consts: aver_rt::AverList::empty(),
            sums: aver_rt::AverList::empty(),
            recs: aver_rt::AverList::empty(),
            sigs: aver_rt::AverList::empty(),
            laws: aver_rt::AverList::empty(),
            facts: aver_rt::AverList::empty(),
            proof: crate::proof_kernel::aver_generated::kernel::proof::Proof::PRefl(
                crate::proof_kernel::aver_generated::kernel::proof::Proof__PRefl(
                    crate::proof_kernel::aver_generated::kernel::term::Term::TUnit,
                ),
            ),
        },
    )
}

/// A law that says nothing.
pub fn plainLaw(key @ _: AverStr) -> crate::proof_kernel::aver_generated::kernel::proof::Law {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::proof::Law {
        key: key,
        givens: aver_rt::AverList::empty(),
        premise: aver_rt::AverList::empty(),
        lhs: crate::proof_kernel::aver_generated::kernel::term::Term::TUnit,
        rhs: crate::proof_kernel::aver_generated::kernel::term::Term::TUnit,
    }
}

/// A condition, or the refusal it gives.
#[inline(always)]
pub fn same(ok @ _: bool, why @ _: AverStr) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if ok { Ok(()) } else { Err(why) }
}

/// How many entries the first measure has.
#[inline(always)]
pub fn width(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
) -> i64 {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => ((c.entries).len() as i64),
            None => 0i64,
        }
    }
}

/// Whether every measure has n entries, at least one.
#[inline(always)]
pub fn sizes(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
    n @ _: i64,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => {
                ((((c.entries).len() as i64) == n)
                    && crate::proof_kernel::aver_generated::kernel::measure::sizes(&rest, n))
            }
            None => (n > 0i64),
        }
    }
}

/// Whether some claim is the obligation in everything but its name.
#[inline(always)]
pub fn states(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
    ob @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => {
                ((&(crate::proof_kernel::aver_generated::kernel::proof::Law {
                    key: ob.key.clone(),
                    ..c.law.clone()
                }) == ob)
                    || crate::proof_kernel::aver_generated::kernel::measure::states(&rest, ob))
            }
            None => false,
        }
    }
}

/// Every name the claims and their measures read or bind.
#[inline(always)]
pub fn claimNames(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => aver_rt::AverList::concat(
                &aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::proof::givenNames(&c.law.givens),
                    &{
                        let __arg3 @ _ = aver_rt::AverList::concat(
                            &aver_rt::AverList::from_array([c.law.lhs.clone(), c.law.rhs.clone()]),
                            &aver_rt::AverList::concat(&c.law.premise.clone(), &c.entries.clone()),
                        );
                        crate::proof_kernel::aver_generated::kernel::joint_terms::namesAll(&__arg3)
                    },
                ),
                &crate::proof_kernel::aver_generated::kernel::measure::claimNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// Each claim and its measure, its givens under names no claim reads.
#[inline(always)]
pub fn smaller(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
    prefix @ _: AverStr,
) -> Result<aver_rt::AverList<Smaller>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::measure::apart(c, prefix.clone())?,
                crate::proof_kernel::aver_generated::kernel::measure::smaller(&rest, prefix)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// One claim under the prefixed names of its givens.
pub fn apart(
    c @ _: &crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    prefix @ _: AverStr,
) -> Result<Smaller, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let bs @ _ = crate::proof_kernel::aver_generated::kernel::measure::renaming(
        &c.law.givens,
        prefix.clone(),
    );
    let l @ _ = c.law.clone();
    Ok(
        crate::proof_kernel::aver_generated::kernel::measure::Smaller {
            law: crate::proof_kernel::aver_generated::kernel::proof::Law {
                key: l.key,
                givens: crate::proof_kernel::aver_generated::kernel::measure::prefixed(
                    &l.givens, prefix,
                ),
                premise: crate::proof_kernel::aver_generated::kernel::terminate::substAll(
                    &l.premise, &bs,
                )?,
                lhs: crate::proof_kernel::aver_generated::kernel::subst::subst(l.lhs, &bs)?,
                rhs: crate::proof_kernel::aver_generated::kernel::subst::subst(l.rhs, &bs)?,
            },
            entries: crate::proof_kernel::aver_generated::kernel::terminate::substAll(
                &c.entries, &bs,
            )?,
        },
    )
}

/// Each given read under its prefixed name.
#[inline(always)]
pub fn renaming(
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    prefix @ _: AverStr,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = gs;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, rest)) => aver_rt::AverList::prepend_owned(
                {
                    let __arg4 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TVar(
                            (prefix.clone() + &g.name),
                        ),
                    );
                    crate::proof_kernel::aver_generated::kernel::term::bind(g.name.clone(), __arg4)
                },
                crate::proof_kernel::aver_generated::kernel::measure::renaming(&rest, prefix),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// The givens under their prefixed names.
#[inline(always)]
pub fn prefixed(
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    prefix @ _: AverStr,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = gs;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, rest)) => aver_rt::AverList::prepend_owned(
                {
                    let __arg4 @ _ = (prefix.clone() + &g.name);
                    crate::proof_kernel::aver_generated::kernel::term::typed(__arg4, g.ty.clone())
                },
                crate::proof_kernel::aver_generated::kernel::measure::prefixed(&rest, prefix),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// The script of each claim, in order. The entries of its own measure are also Ints of their own, equal to them in its when, so a proof that splits a given keeps the measure the hypotheses are below.
#[inline]
pub fn each(
    claims @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    >,
    others @ _: &Result<aver_rt::AverList<Smaller>, AverStr>,
    bound @ _: AverStr,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>, AverStr>
{
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = claims;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => {
                Ok(aver_rt::AverList::prepend_owned(
                    {
                        let mut __record0 = s.clone();
                        let __field0 = {
                            let __arg7 @ _ = {
                                let __arg6 @ _ =
                                    aver_rt::AverInt::from_i64(((c.entries).len() as i64));
                                crate::proof_kernel::aver_generated::kernel::measure::bounds(
                                    bound.clone(),
                                    __arg6,
                                )
                            };
                            crate::proof_kernel::aver_generated::kernel::measure::bounded(c, __arg7)
                        };
                        let __field1 = aver_rt::AverList::concat(
                            &{
                                let __arg10 @ _ = others.clone()?;
                                {
                                    let __arg11 @ _ = {
                                        let __arg9 @ _ = {
                                            let __arg8 @ _ = aver_rt::AverInt::from_i64(
                                                ((c.entries).len() as i64),
                                            );
                                            crate::proof_kernel::aver_generated::kernel::measure::bounds(bound.clone(), __arg8)
                                        };
                                        crate::proof_kernel::aver_generated::kernel::measure::variables(&__arg9)
                                    };
                                    crate::proof_kernel::aver_generated::kernel::measure::below(
                                        &__arg10, &__arg11,
                                    )
                                }
                            },
                            &s.laws.clone(),
                        );
                        let __field2 = c.proof.clone();
                        __record0.obligation = __field0;
                        __record0.laws = __field1;
                        __record0.proof = __field2;
                        __record0
                    },
                    crate::proof_kernel::aver_generated::kernel::measure::each(
                        &rest, others, bound, s,
                    )?,
                ))
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// The names of n entries.
#[inline(always)]
pub fn bounds(prefix @ _: AverStr, n @ _: aver_rt::AverInt) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if (n > aver_rt::AverInt::from_i64(0)) {
        aver_rt::AverList::concat(
            &crate::proof_kernel::aver_generated::kernel::measure::bounds(
                prefix.clone(),
                n.sub(&aver_rt::AverInt::from_i64(1)),
            ),
            &aver_rt::AverList::prepend_owned(
                (prefix + &aver_rt::display_str(&(n))),
                aver_rt::AverList::empty(),
            ),
        )
    } else {
        aver_rt::AverList::empty()
    }
}

/// The names as terms.
#[inline(always)]
pub fn variables(
    ns @ _: &aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ns;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((n, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
                    crate::proof_kernel::aver_generated::kernel::term::Term__TVar(n),
                ),
                crate::proof_kernel::aver_generated::kernel::measure::variables(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// The names as Int givens.
#[inline(always)]
pub fn ints(
    ns @ _: &aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ns;
        match aver_rt::list_uncons_cloned(__list_subject) {
            Some((n, rest)) => aver_rt::AverList::prepend_owned(
                {
                    let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::term::Ty::TyInt;
                    crate::proof_kernel::aver_generated::kernel::term::typed(n, __arg3)
                },
                crate::proof_kernel::aver_generated::kernel::measure::ints(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// The claim with its measure named: for every value of the names that the entries equal.
pub fn bounded(
    c @ _: &crate::proof_kernel::aver_generated::kernel::proof::MeasureClaim,
    mut ns @ _: aver_rt::AverList<AverStr>,
) -> crate::proof_kernel::aver_generated::kernel::proof::Law {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::proof::Law {
        givens: aver_rt::AverList::concat(
            &c.law.givens.clone(),
            &crate::proof_kernel::aver_generated::kernel::measure::ints(&ns),
        ),
        premise: aver_rt::AverList::prepend_owned(
            {
                let __arg2 @ _ = aver_rt::AverList::concat(
                    &c.law.premise.clone(),
                    &crate::proof_kernel::aver_generated::kernel::measure::equals(
                        c.entries.clone(),
                        ns,
                    ),
                );
                crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg2)
            },
            aver_rt::AverList::empty(),
        ),
        ..c.law.clone()
    }
}

/// Each entry equals its name.
pub fn equals(
    mut es @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut ns @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __int_match_subject = (es, ns);
        let (__lit0, __lit1) = &__int_match_subject;
        if !(*__lit0).is_empty() && !(*__lit1).is_empty() {
            let Some((e, rest)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            let Some((n, more)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                unreachable!("Aver Rust codegen: tuple element list mismatch")
            };
            aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::Term::TOp(
                    crate::proof_kernel::aver_generated::kernel::term::Term__TOp(
                        ::aver_rt::str_lit!("=="),
                        e,
                        crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
                            crate::proof_kernel::aver_generated::kernel::term::Term__TVar(n),
                        ),
                    ),
                ),
                crate::proof_kernel::aver_generated::kernel::measure::equals(rest, more),
            )
        } else {
            aver_rt::AverList::empty()
        }
    }
}

/// Every claim as a hypothesis: where its when holds, no entry of its measure is negative and the measure is smaller than now.
#[inline(always)]
pub fn below(
    others @ _: &aver_rt::AverList<Smaller>,
    now @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = others;
        match aver_rt::list_uncons(__list_subject) {
            Some((o, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::proof::Law {
                    premise: aver_rt::AverList::prepend_owned(
                        {
                            let __arg4 @ _ = aver_rt::AverList::concat(&o.law.premise.clone(), &aver_rt::AverList::concat(&crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(&o.entries), &aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::terminate::lexLess(o.entries.clone(), now.clone()), aver_rt::AverList::empty())));
                            crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg4)
                        },
                        aver_rt::AverList::empty(),
                    ),
                    ..o.law.clone()
                },
                crate::proof_kernel::aver_generated::kernel::measure::below(&rest, now),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}
