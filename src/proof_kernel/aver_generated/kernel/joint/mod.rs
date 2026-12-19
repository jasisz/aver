#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[derive(Clone, Debug, Eq, Hash)]
pub struct Walk {
    pub goal: crate::proof_kernel::aver_generated::kernel::term::Term,
    pub givens: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    pub next: aver_rt::AverInt,
}

impl PartialEq for Walk {
    fn eq(&self, other: &Self) -> bool {
        self.next == other.next && self.goal == other.goal && self.givens == other.givens
    }
}

impl PartialOrd for Walk {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Walk {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.givens.cmp(&other.givens))
            .then_with(|| self.goal.cmp(&other.goal))
            .then_with(|| self.next.cmp(&other.next))
    }
}

impl aver_rt::AverDisplay for Walk {
    fn aver_display(&self) -> String {
        format!(
            "Walk({})",
            vec![
                format!("goal: {}", self.goal.aver_display_inner()),
                format!("givens: {}", self.givens.aver_display_inner()),
                format!("next: {}", self.next.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

pub type Context = Box<Context__Fields>;

#[derive(Clone, Debug, Eq, Hash)]
pub struct Context__Fields {
    pub current: crate::proof_kernel::aver_generated::kernel::proof::Shrink,
    pub shrinks: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
    pub members: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    pub results: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    pub prefix: AverStr,
}

impl PartialEq for Context__Fields {
    fn eq(&self, other: &Self) -> bool {
        self.prefix == other.prefix
            && self.current == other.current
            && self.shrinks == other.shrinks
            && self.members == other.members
            && self.results == other.results
    }
}

impl PartialOrd for Context__Fields {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Context__Fields {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.current.cmp(&other.current))
            .then_with(|| self.members.cmp(&other.members))
            .then_with(|| self.prefix.cmp(&other.prefix))
            .then_with(|| self.results.cmp(&other.results))
            .then_with(|| self.shrinks.cmp(&other.shrinks))
    }
}

impl aver_rt::AverDisplay for Context__Fields {
    fn aver_display(&self) -> String {
        format!(
            "Context({})",
            vec![
                format!("current: {}", self.current.aver_display_inner()),
                format!("shrinks: {}", self.shrinks.aver_display_inner()),
                format!("members: {}", self.members.aver_display_inner()),
                format!("results: {}", self.results.aver_display_inner()),
                format!("prefix: {}", self.prefix.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[allow(non_camel_case_types)]
enum __MutualTco1 {
    Helpers(
        aver_rt::AverList<AverStr>,
        aver_rt::AverList<AverStr>,
        AverStr,
    ),
    Helper(
        AverStr,
        aver_rt::AverList<AverStr>,
        aver_rt::AverList<AverStr>,
        AverStr,
    ),
}

fn __mutual_tco_trampoline_1(
    mut __state: __MutualTco1,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    loop {
        __state = match __state {
            __MutualTco1::Helpers(mut ns @ _, mut seen @ _, mut what @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                aver_list_match!(ns, [] => { return Ok(()) }, [n, rest] => { { let __subject = (crate::proof_kernel::aver_generated::kernel::terminate::defNames(&*members).contains(&n), seen.contains(&n)); match __subject {
        (true, _) => {
            return Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(73usize); __b.push_str(&::aver_rt::str_lit!("joint ")); __b }; __b.push_display(&(what)); __b }; __b.push_str(&::aver_rt::str_lit!(" depends on recursive group member ")); __b }; __b.push_display(&(n)); __b }))
        },
        (_, true) => {
            __MutualTco1::Helpers(rest, seen, what)
        },
        _ => {
            __MutualTco1::Helper(n, rest, seen, what)
        }
    } } })
            }
            __MutualTco1::Helper(mut n @ _, mut rest @ _, mut seen @ _, mut what @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                let d @ _ = crate::proof_kernel::aver_generated::kernel::joint::definition(
                    n.clone(),
                    &s.defs,
                )?;
                crate::proof_kernel::aver_generated::kernel::joint::admitted(
                    &d,
                    &*s,
                    what.clone(),
                )?;
                let more @ _ = {
                    let __arg9 @ _ = aver_rt::AverList::prepend_owned(
                        d.body,
                        crate::proof_kernel::aver_generated::kernel::joint::bindingValues(&d.lets),
                    );
                    crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&__arg9)
                };
                let __arg10 @ _ = aver_rt::AverList::concat(&more, &rest);
                let __arg11 @ _ = aver_rt::AverList::prepend_owned(n, seen);
                __MutualTco1::Helpers(__arg10, __arg11, what)
            }
        };
    }
}

pub fn helpers(
    ns @ _: aver_rt::AverList<AverStr>,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    seen @ _: aver_rt::AverList<AverStr>,
    what @ _: AverStr,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_1(__MutualTco1::Helpers(ns, seen, what), &s, &members)
}

pub fn helper(
    n @ _: AverStr,
    rest @ _: aver_rt::AverList<AverStr>,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    seen @ _: aver_rt::AverList<AverStr>,
    what @ _: AverStr,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_1(__MutualTco1::Helper(n, rest, seen, what), &s, &members)
}

#[allow(non_camel_case_types)]
enum __MutualTco2 {
    ValidateMembers(
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
        aver_rt::AverInt,
    ),
    Member(
        crate::proof_kernel::aver_generated::kernel::proof::Def,
        aver_rt::AverInt,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    ),
}

fn __mutual_tco_trampoline_2(
    mut __state: __MutualTco2,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    loop {
        __state = match __state {
            __MutualTco2::ValidateMembers(mut ds @ _, mut arity @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                aver_list_match!(ds, [] => { return Ok(()) }, [d, rest] => __MutualTco2::Member(d, arity, rest))
            }
            __MutualTco2::Member(mut d @ _, mut arity @ _, mut rest @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                let h @ _ = crate::proof_kernel::aver_generated::kernel::joint::contract(
                    d.name.clone(),
                    &s.shrinks,
                )?;
                {
                    let __arg10 @ _ = ((arity > aver_rt::AverInt::from_i64(0))
                        & (aver_rt::AverInt::from_i64(((h.entries).len() as i64)) == arity));
                    crate::proof_kernel::aver_generated::kernel::joint::require(
                        __arg10,
                        ::aver_rt::str_lit!("joint shrinks entry count mismatch or empty measure"),
                    )
                }?;
                {
                    let __arg11 @ _ = (h.params
                        == crate::proof_kernel::aver_generated::kernel::proof::givenNames(
                            &d.params,
                        ));
                    {
                        let __arg12 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(53usize);
                                __b.push_str(&::aver_rt::str_lit!(
                                    "joint shrinks parameters differ from "
                                ));
                                __b
                            };
                            __b.push_display(&(d.name));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::joint::require(
                            __arg11, __arg12,
                        )
                    }
                }?;
                {
                    let __arg13 @ _ =
                        crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&h.guard);
                    {
                        let __arg14 @ _ = <aver_rt::AverList<AverStr>>::empty();
                        crate::proof_kernel::aver_generated::kernel::joint::helpers(
                            __arg13,
                            &*s,
                            &*members,
                            __arg14,
                            ::aver_rt::str_lit!("guard"),
                        )
                    }
                }?;
                {
                    let __arg15 @ _ =
                        crate::proof_kernel::aver_generated::kernel::terminate::namesAll(
                            &h.entries,
                        );
                    {
                        let __arg16 @ _ = <aver_rt::AverList<AverStr>>::empty();
                        crate::proof_kernel::aver_generated::kernel::joint::helpers(
                            __arg15,
                            &*s,
                            &*members,
                            __arg16,
                            ::aver_rt::str_lit!("measure"),
                        )
                    }
                }?;
                __MutualTco2::ValidateMembers(rest, arity)
            }
        };
    }
}

pub fn validateMembers(
    ds @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    arity @ _: aver_rt::AverInt,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_2(__MutualTco2::ValidateMembers(ds, arity), &s, &members)
}

pub fn member(
    d @ _: crate::proof_kernel::aver_generated::kernel::proof::Def,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    arity @ _: aver_rt::AverInt,
    rest @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_2(__MutualTco2::Member(d, arity, rest), &s, &members)
}

#[allow(non_camel_case_types)]
enum __MutualTco3 {
    ValidateResults(aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>),
    ValidateResult(
        crate::proof_kernel::aver_generated::kernel::proof::Law,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    ),
}

fn __mutual_tco_trampoline_3(
    mut __state: __MutualTco3,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    loop {
        __state = match __state {
            __MutualTco3::ValidateResults(mut ls @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                aver_list_match!(ls, [] => { return Ok(()) }, [l, rest] => __MutualTco3::ValidateResult(l, rest))
            }
            __MutualTco3::ValidateResult(mut l @ _, mut rest @ _) => {
                crate::proof_kernel::cancel_checkpoint();
                let d @ _ =
                    crate::proof_kernel::aver_generated::kernel::joint::owner(&l, &*members)?;
                {
                    let __arg10 @ _ = ((&*l.ends == "")
                        && (l.rhs
                            == crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TBool(
                                    true,
                                ),
                            )));
                    {
                        let __arg11 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(73usize);
                                __b.push_str(&::aver_rt::str_lit!(
                                    "joint version 1 requires a result law ending in 'holds': "
                                ));
                                __b
                            };
                            __b.push_display(&(l.key));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::joint::require(
                            __arg10, __arg11,
                        )
                    }
                }?;
                {
                    let __arg12 @ _ = (l.givens == d.params);
                    {
                        let __arg13 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(84usize);
                                __b.push_str(&::aver_rt::str_lit!("joint version 1 requires exactly the function parameters as givens: "));
                                __b
                            };
                            __b.push_display(&(l.key));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::joint::require(
                            __arg12, __arg13,
                        )
                    }
                }?;
                let replaced @ _ = {
                    let __arg14 @ _ =
                        crate::proof_kernel::aver_generated::kernel::term::Term::TCall({
                            let __field0 = d.name.clone();
                            let __field1 =
                                crate::proof_kernel::aver_generated::kernel::joint::params(&d);
                            crate::proof_kernel::aver_generated::kernel::term::Term__TCall(
                                __field1, __field0,
                            )
                        });
                    {
                        let __arg15 @ _ =
                            crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TBool(
                                    true,
                                ),
                            );
                        crate::proof_kernel::aver_generated::kernel::subst::replace(
                            l.lhs.clone(),
                            &__arg14,
                            __arg15,
                        )
                    }
                }?;
                {
                    let __arg16 @ _ = (!(replaced == l.lhs));
                    {
                        let __arg17 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(77usize);
                                    __b.push_str(&::aver_rt::str_lit!("joint result law "));
                                    __b
                                };
                                __b.push_display(&(l.key));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(
                                " must mention its own call on its parameters"
                            ));
                            __b
                        });
                        crate::proof_kernel::aver_generated::kernel::joint::require(
                            __arg16, __arg17,
                        )
                    }
                }?;
                {
                    let __arg19 @ _ = {
                        let __arg18 @ _ = aver_rt::AverList::prepend_owned(replaced, l.premise);
                        crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&__arg18)
                    };
                    {
                        let __arg20 @ _ = <aver_rt::AverList<AverStr>>::empty();
                        crate::proof_kernel::aver_generated::kernel::joint::helpers(
                            __arg19,
                            &*s,
                            &*members,
                            __arg20,
                            ::aver_rt::str_lit!("result law"),
                        )
                    }
                }?;
                __MutualTco3::ValidateResults(rest)
            }
        };
    }
}

pub fn validateResults(
    ls @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_3(__MutualTco3::ValidateResults(ls), &s, &members)
}

pub fn validateResult(
    l @ _: crate::proof_kernel::aver_generated::kernel::proof::Law,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    rest @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> Result<(), AverStr> {
    __mutual_tco_trampoline_3(__MutualTco3::ValidateResult(l, rest), &s, &members)
}

#[inline(always)]
pub fn group(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    root @ _: &AverStr,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::induct::component(root, &s.defs, &s.defs)
}

#[inline(always)]
pub fn contract(
    f @ _: AverStr,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Shrink, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    match crate::proof_kernel::aver_generated::kernel::terminate::findShrink(&f, hs) {
        None => Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(65usize);
                    __b.push_str(&::aver_rt::str_lit!("joint recursive function "));
                    __b
                };
                __b.push_display(&(f));
                __b
            };
            __b.push_str(&::aver_rt::str_lit!(" has no shrinks contract"));
            __b
        })),
        Some(h @ _) => Ok(h),
    }
}

#[inline(always)]
pub fn definition(
    f @ _: AverStr,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Def, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    match crate::proof_kernel::aver_generated::kernel::proof::findDef(&f, ds) {
        None => Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(49usize);
                    __b.push_str(&::aver_rt::str_lit!("joint function "));
                    __b
                };
                __b.push_display(&(f));
                __b
            };
            __b.push_str(&::aver_rt::str_lit!(" has no definition"));
            __b
        })),
        Some(d @ _) => Ok(d),
    }
}

#[inline(always)]
pub fn owner(
    l @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Def, AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>>::empty();
    let mut ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def> =
        ds;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ds;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((d, rest)) => {
                    if crate::proof_kernel::aver_generated::kernel::joint::owns(d, l) {
                        return Ok(d.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ds = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ds = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ds, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ds);
                                    }
                                    ds = &__hold1;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return Err(aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(47usize);
                                __b.push_str(&::aver_rt::str_lit!("joint result law "));
                                __b
                            };
                            __b.push_display(&(l.key));
                            __b
                        };
                        __b.push_str(&::aver_rt::str_lit!(" has no member"));
                        __b
                    }));
                }
            }
        }
    }
}

/// Whether the law is stated about this very function: its key is the function's whole name and one more segment, so a function named like a module owns none of the module's laws.
#[inline(always)]
pub fn owns(
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    l @ _: &crate::proof_kernel::aver_generated::kernel::proof::Law,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    (l.key.starts_with(&*aver_rt::AverStr::from({
        let mut __b = {
            let mut __b = aver_rt::Buffer::with_capacity(17usize);
            __b.push_display(&(d.name));
            __b
        };
        __b.push_str(&::aver_rt::str_lit!("."));
        __b
    })) && (((aver_rt::string_split_byte(&l.key, 46u8)).len() as i64)
        == (((aver_rt::string_split_byte(&d.name, 46u8)).len() as i64) + 1i64)))
}

#[inline(always)]
pub fn params(
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    let __arg1 @ _ = crate::proof_kernel::aver_generated::kernel::proof::givenNames(&d.params);
    crate::proof_kernel::aver_generated::kernel::joint::variables(__arg1)
}

#[inline(always)]
pub fn variables(
    mut ns @ _: aver_rt::AverList<AverStr>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    aver_list_match!(ns, [] => aver_rt::AverList::empty(), [n, rest] => aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::term::Term::TVar(crate::proof_kernel::aver_generated::kernel::term::Term__TVar(n)), crate::proof_kernel::aver_generated::kernel::joint::variables(rest)))
}

pub fn implies(
    p @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut q @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> crate::proof_kernel::aver_generated::kernel::term::Term {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = p;
        if __list_subject.is_empty() {
            q
        } else {
            crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(
                crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(
                    crate::proof_kernel::aver_generated::kernel::terminate::andAll(p),
                    aver_rt::AverList::from_array([
                        crate::proof_kernel::aver_generated::kernel::term::Arm {
                            pattern: crate::proof_kernel::aver_generated::kernel::term::Pat::PLit(
                                crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                                    crate::proof_kernel::aver_generated::kernel::term::Term__TBool(
                                        true,
                                    ),
                                ),
                            ),
                            body: q,
                        },
                        crate::proof_kernel::aver_generated::kernel::term::Arm {
                            pattern: crate::proof_kernel::aver_generated::kernel::term::Pat::PWild,
                            body: crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TBool(
                                    true,
                                ),
                            ),
                        },
                    ]),
                ),
            )
        }
    }
}

pub fn result(
    mut l @ _: crate::proof_kernel::aver_generated::kernel::proof::Law,
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut value @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<crate::proof_kernel::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let predicate @ _ = {
        let __arg5 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TCall({
            let __field0 = d.name.clone();
            let __field1 = crate::proof_kernel::aver_generated::kernel::joint::params(d);
            crate::proof_kernel::aver_generated::kernel::term::Term__TCall(__field1, __field0)
        });
        crate::proof_kernel::aver_generated::kernel::subst::replace(l.lhs, &__arg5, value)
    }?;
    let __arg7 @ _ =
        crate::proof_kernel::aver_generated::kernel::joint::implies(&l.premise, predicate);
    let __arg8 @ _ = {
        let __arg6 @ _ = crate::proof_kernel::aver_generated::kernel::proof::givenNames(&d.params);
        crate::proof_kernel::aver_generated::kernel::terminate::zip(__arg6, xs)
    };
    crate::proof_kernel::aver_generated::kernel::subst::subst(__arg7, &__arg8)
}

#[inline(always)]
pub fn facts(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    value @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>, AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>;
    let mut ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law> =
        ls;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ls;
            match aver_rt::list_uncons(__list_subject) {
                Some((l, rest)) => {
                    if crate::proof_kernel::aver_generated::kernel::joint::owns(d, l) {
                        return Ok(aver_rt::AverList::prepend_owned(
                            crate::proof_kernel::aver_generated::kernel::joint::result(
                                l.clone(),
                                d,
                                xs.clone(),
                                value.clone(),
                            )?,
                            crate::proof_kernel::aver_generated::kernel::joint::facts(
                                &rest, d, xs, value,
                            )?,
                        ));
                    } else {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ls = &__hold0;
                            continue;
                        }
                    }
                }
                None => {
                    return Ok(aver_rt::AverList::empty());
                }
            }
        }
    }
}

#[inline(always)]
pub fn require(ok @ _: bool, why @ _: AverStr) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if ok { Ok(()) } else { Err(why) }
}

#[inline(always)]
pub fn admitted(
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    what @ _: AverStr,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    match crate::proof_kernel::aver_generated::kernel::induct::openGate(d, &s.defs) {
        Ok(_) => Ok(()),
        Err(_) => {
            let __subject = {
                let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::joint::params(d);
                {
                    let __arg4 @ _ = <aver_rt::AverList<
                        crate::proof_kernel::aver_generated::kernel::proof::Hyp,
                    >>::empty();
                    crate::proof_kernel::aver_generated::kernel::terminate::gate(
                        d.name.clone(),
                        __arg3,
                        &s.laws,
                        &s.defs,
                        &__arg4,
                    )
                }
            };
            match __subject {
                Ok(_) => Ok(()),
                Err(_) => Err(aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(76usize);
                                    __b.push_str(&::aver_rt::str_lit!("joint "));
                                    __b
                                };
                                __b.push_display(&(what));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" helper "));
                            __b
                        };
                        __b.push_display(&(d.name));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(" is not independently admitted"));
                    __b
                })),
            }
        }
    }
}

#[inline(always)]
pub fn bindingValues(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = bs;
        match aver_rt::list_uncons(__list_subject) {
            Some((b, rest)) => aver_rt::AverList::prepend_owned(
                b.value.clone(),
                crate::proof_kernel::aver_generated::kernel::joint::bindingValues(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn definitionNames(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ds;
        match aver_rt::list_uncons(__list_subject) {
            Some((d, rest)) => {
                aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::proof::givenNames(&d.params),
                    &aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::joint::bindingNames(&d.lets),
                        &aver_rt::AverList::concat(
                            &{
                                let __arg3 @ _ = aver_rt::AverList::prepend_owned(d.body.clone(), crate::proof_kernel::aver_generated::kernel::joint::bindingValues(&d.lets));
                                crate::proof_kernel::aver_generated::kernel::joint_terms::namesAll(
                                    &__arg3,
                                )
                            },
                            &crate::proof_kernel::aver_generated::kernel::joint::definitionNames(
                                &rest,
                            ),
                        ),
                    ),
                )
            }
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn bindingNames(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = bs;
        match aver_rt::list_uncons(__list_subject) {
            Some((b, rest)) => aver_rt::AverList::prepend_owned(
                b.name.clone(),
                crate::proof_kernel::aver_generated::kernel::joint::bindingNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn lawNames(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::proof::givenNames(&l.givens),
                &aver_rt::AverList::concat(
                    &{
                        let __arg3 @ _ = aver_rt::AverList::concat(
                            &aver_rt::AverList::from_array([l.lhs.clone(), l.rhs.clone()]),
                            &l.premise.clone(),
                        );
                        crate::proof_kernel::aver_generated::kernel::joint_terms::namesAll(&__arg3)
                    },
                    &crate::proof_kernel::aver_generated::kernel::joint::lawNames(&rest),
                ),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn constNames(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => aver_rt::AverList::prepend_owned(
                c.name.clone(),
                aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::joint_terms::names(&c.value),
                    &crate::proof_kernel::aver_generated::kernel::joint::constNames(&rest),
                ),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

pub fn goal(
    key @ _: AverStr,
    mut gs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    mut premise @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut lhs @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> crate::proof_kernel::aver_generated::kernel::proof::Law {
    crate::proof_kernel::cancel_checkpoint();
    crate::proof_kernel::aver_generated::kernel::proof::Law {
        key: key,
        ends: ::aver_rt::str_lit!(""),
        givens: gs,
        premise: premise,
        lhs: lhs,
        rhs: crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
            crate::proof_kernel::aver_generated::kernel::term::Term__TBool(true),
        ),
    }
}

#[inline]
pub fn guardGoals(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    hs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Shrink>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, rest)) => {
                let h = {
                    let __arg6 @ _ =
                        crate::proof_kernel::aver_generated::kernel::joint::owner(l, members)?.name;
                    crate::proof_kernel::aver_generated::kernel::joint::contract(__arg6, hs)
                }?;
                Ok(aver_rt::AverList::prepend_owned(
                    {
                        let __arg7 @ _ = aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(27usize);
                                __b.push_display(&(l.key));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(".jointGuard"));
                            __b
                        });
                        {
                            let __arg8 @ _ =
                                crate::proof_kernel::aver_generated::kernel::terminate::andAll(
                                    &h.guard,
                                );
                            crate::proof_kernel::aver_generated::kernel::joint::goal(
                                __arg7,
                                l.givens.clone(),
                                l.premise.clone(),
                                __arg8,
                            )
                        }
                    },
                    crate::proof_kernel::aver_generated::kernel::joint::guardGoals(
                        &rest, members, hs,
                    )?,
                ))
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// The complete, ordered list to check, reconstructed independently of any offered proofs.
pub fn goals(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    root @ _: AverStr,
    results @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let members @ _ = crate::proof_kernel::aver_generated::kernel::joint::group(s, &root);
    let first @ _ = crate::proof_kernel::aver_generated::kernel::joint::contract(root, &s.shrinks)?;
    {
        let __arg11 @ _ = aver_rt::AverInt::from_i64(((first.entries).len() as i64));
        crate::proof_kernel::aver_generated::kernel::joint::validateMembers(
            members.clone(),
            s,
            &members,
            __arg11,
        )
    }?;
    {
        let __arg12 @ _ = (((results).len() as i64) > 0i64);
        crate::proof_kernel::aver_generated::kernel::joint::require(
            __arg12,
            ::aver_rt::str_lit!("joint checking requires a selected result law"),
        )
    }?;
    crate::proof_kernel::aver_generated::kernel::joint::validateResults(
        results.clone(),
        s,
        &members,
    )?;
    {
        let __arg14 @ _ = {
            let __arg13 @ _ =
                crate::proof_kernel::aver_generated::kernel::joint::constValues(&s.consts);
            crate::proof_kernel::aver_generated::kernel::terminate::namesAll(&__arg13)
        };
        {
            let __arg15 @ _ = <aver_rt::AverList<AverStr>>::empty();
            crate::proof_kernel::aver_generated::kernel::joint::helpers(
                __arg14,
                s,
                &members,
                __arg15,
                ::aver_rt::str_lit!("constant"),
            )
        }
    }?;
    crate::proof_kernel::aver_generated::kernel::joint::published(s, &members, results)?;
    let prefix @ _ = {
        let __arg17 @ _ = aver_rt::AverList::concat(
            &crate::proof_kernel::aver_generated::kernel::joint::definitionNames(&s.defs),
            &aver_rt::AverList::concat(
                &{
                    let __arg16 @ _ = aver_rt::AverList::concat(&results.clone(), &s.laws.clone());
                    crate::proof_kernel::aver_generated::kernel::joint::lawNames(&__arg16)
                },
                &crate::proof_kernel::aver_generated::kernel::joint::constNames(&s.consts),
            ),
        );
        crate::proof_kernel::aver_generated::kernel::joint_terms::prefix(
            ::aver_rt::str_lit!("__joint_"),
            &__arg17,
        )
    };
    Ok(aver_rt::AverList::concat(
        &crate::proof_kernel::aver_generated::kernel::joint::guardGoals(
            results, &members, &s.shrinks,
        )?,
        &crate::proof_kernel::aver_generated::kernel::joint::memberGoals(
            &members, s, &members, results, prefix,
        )?,
    ))
}

/// Only an original selected result statement or an original derived shrinks statement can leave.
#[inline(always)]
pub fn published(
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    results @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    if (&*s.obligation.ends == "") {
        if results.contains(&s.obligation) {
            Ok(())
        } else {
            Err(::aver_rt::str_lit!(
                "joint publication differs from its selected result statement"
            ))
        }
    } else {
        if crate::proof_kernel::aver_generated::kernel::terminate::defNames(members)
            .contains(&s.obligation.ends)
        {
            {
                let __arg3 @ _ = <aver_rt::AverList<
                    crate::proof_kernel::aver_generated::kernel::proof::Law,
                >>::empty();
                crate::proof_kernel::aver_generated::kernel::terminate::check(
                    &s.obligation,
                    &__arg3,
                    &s.shrinks,
                    &s.defs,
                )
            }
        } else {
            Err(::aver_rt::str_lit!(
                "joint publication is not a member's shrinks statement"
            ))
        }
    }
}

#[inline(always)]
pub fn memberGoals(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    members @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    results @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    prefix @ _: AverStr,
) -> Result<aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ds;
        match aver_rt::list_uncons(__list_subject) {
            Some((d, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::joint::memberGoal(
                    d,
                    s,
                    members.clone(),
                    results.clone(),
                    prefix.clone(),
                )?,
                crate::proof_kernel::aver_generated::kernel::joint::memberGoals(
                    &rest, s, members, results, prefix,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn prepare(
    mut d @ _: crate::proof_kernel::aver_generated::kernel::proof::Def,
    mut bs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut env @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut done @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut prefix @ _: AverStr,
    mut i @ _: aver_rt::AverInt,
) -> Result<
    (
        crate::proof_kernel::aver_generated::kernel::proof::Def,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        aver_list_match!(bs, [] => { { let (body, j) = crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(d.body, prefix, i)?; return Ok((crate::proof_kernel::aver_generated::kernel::proof::Def { lets: (done).reverse_owned(), body: crate::proof_kernel::aver_generated::kernel::subst::subst(body, &env)?, ..d }, j)); } }, [b, rest] => { { let (value, j) = crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(b.value, prefix.clone(), i.add(&aver_rt::AverInt::from_i64(1)))?; {
            let __tco1 = rest;
            let __tco2 = aver_rt::AverList::prepend({ let __arg12 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TVar(crate::proof_kernel::aver_generated::kernel::term::Term__TVar(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(32usize); __b.push_display(&(prefix)); __b }; __b.push_display(&(i)); __b }))); crate::proof_kernel::aver_generated::kernel::term::bind(b.name, __arg12) }, &env);
            let __tco3 = aver_rt::AverList::prepend_owned({ let __arg13 @ _ = aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(32usize); __b.push_display(&(prefix)); __b }; __b.push_display(&(i)); __b }); { let __arg14 @ _ = crate::proof_kernel::aver_generated::kernel::subst::subst(value, &env)?; crate::proof_kernel::aver_generated::kernel::term::bind(__arg13, __arg14) } }, done);
            let __tco5 = j;
            bs = __tco1;
            env = __tco2;
            done = __tco3;
            i = __tco5;
            continue;
        } } })
    }
}

pub fn memberGoal(
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    mut members @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut results @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Law>,
    prefix @ _: AverStr,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Law, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let h @ _ =
        crate::proof_kernel::aver_generated::kernel::joint::contract(d.name.clone(), &s.shrinks)?;
    let c @ _ = Box::new(
        crate::proof_kernel::aver_generated::kernel::joint::Context__Fields {
            current: h,
            shrinks: s.shrinks.clone(),
            members: members,
            results: results,
            prefix: prefix.clone(),
        },
    );
    {
        let (renamed, i) = {
            let __arg9 @ _ = <aver_rt::AverList<
                crate::proof_kernel::aver_generated::kernel::term::Binding,
            >>::empty();
            {
                let __arg10 @ _ = aver_rt::list_builder_new(0usize);
                crate::proof_kernel::aver_generated::kernel::joint::prepare__collected(
                    d.clone(),
                    &d.lets,
                    __arg9,
                    __arg10,
                    prefix,
                    aver_rt::AverInt::from_i64(1),
                )
            }
        }?;
        crate::proof_kernel::aver_generated::kernel::joint::memberBody(d, renamed, &c, i)
    }
}

pub fn memberBody(
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    mut renamed @ _: crate::proof_kernel::aver_generated::kernel::proof::Def,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<crate::proof_kernel::aver_generated::kernel::proof::Law, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let h @ _ = c.current.clone();
    let prefix @ _ = c.prefix.clone();
    let exit @ _ = {
        let __arg11 @ _ = {
            let __arg9 @ _ = crate::proof_kernel::aver_generated::kernel::joint::params(d);
            {
                let __arg10 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
                    crate::proof_kernel::aver_generated::kernel::term::Term__TVar(
                        aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = aver_rt::Buffer::with_capacity(17usize);
                                __b.push_display(&(prefix));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!("0"));
                            __b
                        }),
                    ),
                );
                crate::proof_kernel::aver_generated::kernel::joint::facts(
                    &c.results, d, &__arg9, &__arg10,
                )
            }
        }?;
        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg11)
    };
    let body @ _ = {
        let __arg12 @ _ = {
            let __s = prefix;
            let mut __b = aver_rt::Buffer::with_capacity(17usize);
            __b.push_str(&::aver_rt::str_lit!("0"));
            __s.append_buffer(__b)
        };
        crate::proof_kernel::aver_generated::kernel::joint::walk(renamed.body, __arg12, exit, c, i)
    }?;
    let all @ _ = {
        let __arg13 @ _ = (renamed.lets).reverse_owned();
        crate::proof_kernel::aver_generated::kernel::joint::lets(&__arg13, body, c)
    }?;
    Ok({
        let __arg15 @ _ = aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(26usize);
                __b.push_display(&(d.name));
                __b
            };
            __b.push_str(&::aver_rt::str_lit!(".jointBody"));
            __b
        });
        {
            let __arg16 @ _ = aver_rt::AverList::concat(&d.params.clone(), &all.givens);
            {
                let __arg17 @ _ = {
                    let __arg14 @ _ = aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(
                            &h.entries,
                        ),
                        &aver_rt::AverList::prepend_owned(all.goal, aver_rt::AverList::empty()),
                    );
                    crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg14)
                };
                crate::proof_kernel::aver_generated::kernel::joint::goal(
                    __arg15, __arg16, h.guard, __arg17,
                )
            }
        }
    })
}

#[inline(always)]
pub fn lets(
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut done @ _: Walk,
    c @ _: &Context,
) -> Result<Walk, AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>>::empty();
    let mut bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> =
        bs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = bs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((b, rest)) => {
                    let w = crate::proof_kernel::aver_generated::kernel::joint::walk(
                        b.value.clone(),
                        b.name.clone(),
                        done.goal,
                        c,
                        done.next,
                    )?;
                    {
                        let __tco0 = rest;
                        let __tco1 = crate::proof_kernel::aver_generated::kernel::joint::Walk {
                            givens: aver_rt::AverList::concat(&done.givens, &w.givens),
                            ..w
                        };
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                bs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                bs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(bs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(bs);
                                }
                                bs = &__hold0;
                            }
                        }
                        done = __tco1;
                        continue;
                    }
                }
                None => {
                    return Ok(done);
                }
            }
        }
    }
}

#[inline(always)]
pub fn walk(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<Walk, AverStr> {
    __lent_walk(&t, name, rest, c, i)
}

pub fn __lent_walk(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<Walk, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                __subject_fields,
            ) => {
                let subject = &__subject_fields.0;
                let arms = &__subject_fields.1;
                {
                    let (checked, gs, j) =
                        crate::proof_kernel::aver_generated::kernel::joint::branches(
                            arms,
                            name,
                            &rest,
                            c,
                            i.add(&aver_rt::AverInt::from_i64(1)),
                        )?;
                    {
                        let w = {
                            let __arg11 @ _ = aver_rt::AverStr::from({
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(32usize);
                                    __b.push_display(&(c.prefix));
                                    __b
                                };
                                __b.push_display(&(i));
                                __b
                            });
                            {
                                let __arg12 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TMatch(crate::proof_kernel::aver_generated::kernel::term::Term__TMatch(crate::proof_kernel::aver_generated::kernel::term::Term::TVar(crate::proof_kernel::aver_generated::kernel::term::Term__TVar(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(32usize); __b.push_display(&(c.prefix)); __b }; __b.push_display(&(i)); __b }))), checked));
                                crate::proof_kernel::aver_generated::kernel::joint::__lent_walk(
                                    subject, __arg11, __arg12, c, j,
                                )
                            }
                        }?;
                        Ok(crate::proof_kernel::aver_generated::kernel::joint::Walk {
                            givens: aver_rt::AverList::concat(&gs, &w.givens),
                            ..w
                        })
                    }
                }
            }
            _ => {
                let __arg13 @ _ =
                    crate::proof_kernel::aver_generated::kernel::joint_terms::children(t);
                crate::proof_kernel::aver_generated::kernel::joint::compose(
                    t.clone(),
                    name,
                    rest,
                    c,
                    i,
                    &__arg13,
                )
            }
        }
    }
}

pub fn compose(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> Result<Walk, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let vars @ _ = {
        let __arg8 @ _ = aver_rt::AverInt::from_i64(((xs).len() as i64));
        crate::proof_kernel::aver_generated::kernel::joint_terms::variables(
            c.prefix.clone(),
            i.clone(),
            __arg8,
        )
    };
    let after @ _ = {
        let __arg9 @ _ =
            crate::proof_kernel::aver_generated::kernel::joint_terms::rebuild(t, vars.clone());
        {
            let __arg10 @ _ = i.add_owned(&aver_rt::AverInt::from_i64(((xs).len() as i64)));
            crate::proof_kernel::aver_generated::kernel::joint::afterValue(
                __arg9, name, rest, c, __arg10,
            )
        }
    }?;
    let __arg11 @ _ = xs.reverse();
    let __arg12 @ _ = (vars).reverse_owned();
    crate::proof_kernel::aver_generated::kernel::joint::arguments(__arg11, __arg12, after, c)
}

pub fn arguments(
    mut xs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut vs @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut done @ _: Walk,
    c @ _: &Context,
) -> Result<Walk, AverStr> {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let (__pat0, __pat1) = (xs, vs);
            {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((x, rest)) => {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((__pat2, more)) => {
                                let __t = __pat2;
                                match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
            let n = __n_fields.0.clone();
            { let w = crate::proof_kernel::aver_generated::kernel::joint::walk(x.clone(), n, done.goal, c, done.next)?; {
            let __tco0 = rest;
            let __tco1 = more;
            let __tco2 = crate::proof_kernel::aver_generated::kernel::joint::Walk { givens: aver_rt::AverList::concat(&done.givens, &w.givens), ..w };
            xs = __tco0;
            vs = __tco1;
            done = __tco2;
            continue;
        } }
        },
        _ => {
            return Ok(done);
        }
    }
                            }
                            None => {
                                return Ok(done);
                            }
                        }
                    }
                    None => {
                        return Ok(done);
                    }
                }
            }
        }
    }
}

pub fn afterValue(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<Walk, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = &t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCall(__f_fields) => {
                let f = __f_fields.1.clone();
                let xs = __f_fields.0.clone();
                if crate::proof_kernel::aver_generated::kernel::terminate::defNames(&c.members)
                    .contains(&f)
                {
                    crate::proof_kernel::aver_generated::kernel::joint::access(
                        f, &xs, name, rest, c, i,
                    )
                } else {
                    crate::proof_kernel::aver_generated::kernel::joint::plain(t, name, rest, i)
                }
            }
            _ => crate::proof_kernel::aver_generated::kernel::joint::plain(t, name, rest, i),
        }
    }
}

pub fn plain(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    i @ _: aver_rt::AverInt,
) -> Result<Walk, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    Ok(crate::proof_kernel::aver_generated::kernel::joint::Walk {
        goal: {
            let __arg4 @ _ = aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::term::bind(name, t),
                aver_rt::AverList::empty(),
            );
            crate::proof_kernel::aver_generated::kernel::subst::subst(rest, &__arg4)
        }?,
        givens: aver_rt::AverList::empty(),
        next: i,
    })
}

pub fn access(
    f @ _: AverStr,
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    name @ _: AverStr,
    mut rest @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<Walk, AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    let d @ _ =
        crate::proof_kernel::aver_generated::kernel::joint::definition(f.clone(), &c.members)?;
    let h @ _ =
        crate::proof_kernel::aver_generated::kernel::joint::contract(f.clone(), &c.shrinks)?;
    {
        let __arg16 @ _ = (((xs).len() as i64) == ((d.params).len() as i64));
        {
            let __arg17 @ _ = aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(61usize);
                        __b.push_str(&::aver_rt::str_lit!("joint call "));
                        __b
                    };
                    __b.push_display(&(f));
                    __b
                };
                __b.push_str(&::aver_rt::str_lit!(" has the wrong number of arguments"));
                __b
            });
            crate::proof_kernel::aver_generated::kernel::joint::require(__arg16, __arg17)
        }
    }?;
    let bs @ _ = crate::proof_kernel::aver_generated::kernel::terminate::zip(h.params, xs.clone());
    let es @ _ = crate::proof_kernel::aver_generated::kernel::terminate::substAll(&h.entries, &bs)?;
    let guard @ _ =
        crate::proof_kernel::aver_generated::kernel::terminate::substAll(&h.guard, &bs)?;
    let allowed @ _ = {
        let __arg18 @ _ = aver_rt::AverList::concat(
            &guard,
            &aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::terminate::nonnegative(&es),
                &aver_rt::AverList::prepend_owned(
                    crate::proof_kernel::aver_generated::kernel::terminate::lexLess(
                        es,
                        c.current.entries.clone(),
                    ),
                    aver_rt::AverList::empty(),
                ),
            ),
        );
        crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg18)
    };
    let r @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TVar(
        crate::proof_kernel::aver_generated::kernel::term::Term__TVar(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(32usize);
                __b.push_display(&(c.prefix));
                __b
            };
            __b.push_display(&(i));
            __b
        })),
    );
    let after @ _ = {
        let __arg19 @ _ = aver_rt::AverList::prepend_owned(
            crate::proof_kernel::aver_generated::kernel::term::bind(name, r.clone()),
            aver_rt::AverList::empty(),
        );
        crate::proof_kernel::aver_generated::kernel::subst::subst(rest, &__arg19)
    }?;
    let fact @ _ =
        crate::proof_kernel::aver_generated::kernel::joint::facts(&c.results, &d, xs, &r)?;
    Ok(crate::proof_kernel::aver_generated::kernel::joint::Walk {
        goal: {
            let __arg20 @ _ = aver_rt::AverList::from_array([
                allowed,
                crate::proof_kernel::aver_generated::kernel::joint::implies(&fact, after),
            ]);
            crate::proof_kernel::aver_generated::kernel::terminate::andAll(&__arg20)
        },
        givens: aver_rt::AverList::prepend_owned(
            {
                let __arg21 @ _ = aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(32usize);
                        __b.push_display(&(c.prefix));
                        __b
                    };
                    __b.push_display(&(i));
                    __b
                });
                crate::proof_kernel::aver_generated::kernel::term::typed(__arg21, d.ret)
            },
            aver_rt::AverList::empty(),
        ),
        next: i.add_owned(&aver_rt::AverInt::from_i64(1)),
    })
}

#[inline(always)]
pub fn branches(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    name @ _: AverStr,
    rest @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    c @ _: &Context,
    i @ _: aver_rt::AverInt,
) -> Result<
    (
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
        aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
        aver_rt::AverInt,
    ),
    AverStr,
> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, more)) => {
                let w = crate::proof_kernel::aver_generated::kernel::joint::walk(
                    a.body.clone(),
                    name.clone(),
                    rest.clone(),
                    c,
                    i,
                )?;
                {
                    let (checked, gs, j) =
                        crate::proof_kernel::aver_generated::kernel::joint::branches(
                            &more, name, rest, c, w.next,
                        )?;
                    Ok((
                        aver_rt::AverList::prepend_owned(
                            crate::proof_kernel::aver_generated::kernel::term::Arm {
                                pattern: a.pattern.clone(),
                                body: w.goal,
                            },
                            checked,
                        ),
                        aver_rt::AverList::concat(&w.givens, &gs),
                        j,
                    ))
                }
            }
            None => Ok((aver_rt::AverList::empty(), aver_rt::AverList::empty(), i)),
        }
    }
}

#[inline(always)]
pub fn constValues(
    cs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => aver_rt::AverList::prepend_owned(
                c.value.clone(),
                crate::proof_kernel::aver_generated::kernel::joint::constValues(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn signatures(
    ds @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ds;
        match aver_rt::list_uncons(__list_subject) {
            Some((d, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::proof::FnSig {
                    name: d.name.clone(),
                    params: crate::proof_kernel::aver_generated::kernel::types::typesOfVars(
                        &d.params,
                    ),
                    ret: d.ret.clone(),
                    r#loop: aver_rt::AverList::empty(),
                },
                crate::proof_kernel::aver_generated::kernel::joint::signatures(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn sameSigs(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>>::empty();
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((x, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::joint::sameSig(x, ys)?;
                    {
                        let __tco0 = rest;
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                xs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                xs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(xs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(xs);
                                }
                                xs = &__hold0;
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
pub fn sameSig(
    x @ _: &crate::proof_kernel::aver_generated::kernel::proof::FnSig,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>,
) -> Result<(), AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig>>::empty();
    let mut ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::FnSig> =
        ys;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ys;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((y, rest)) => {
                    if (x.name == y.name) {
                        {
                            let __arg4 @ _ = ((x.params == y.params) && (x.ret == y.ret));
                            {
                                let __arg5 @ _ = aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(53usize);
                                        __b.push_str(&::aver_rt::str_lit!(
                                            "joint citation signature differs for "
                                        ));
                                        __b
                                    };
                                    __b.push_display(&(x.name));
                                    __b
                                });
                                return crate::proof_kernel::aver_generated::kernel::joint::require(
                                    __arg4, __arg5,
                                );
                            }
                        }
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ys = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ys = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ys, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ys);
                                    }
                                    ys = &__hold1;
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

/// The same symbol must keep its type across the independent citation proofs.
pub fn agree(
    base @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    evidence @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
) -> Result<(), AverStr> {
    let mut __hold0: crate::proof_kernel::aver_generated::kernel::proof::Script;
    let mut base @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script = base;
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>>::empty();
    let mut evidence @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::Script,
    > = evidence;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        crate::proof_kernel::aver_generated::kernel::joint::agreeOne(base, evidence)?;
        {
            let __list_subject = evidence;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    let __tco0 = s.clone();
                    let __tco1 = rest;
                    __hold0 = __tco0;
                    base = &__hold0;
                    match __tco1 {
                        aver_rt::ListRest::Lent(__rest) => {
                            evidence = __rest;
                        }
                        aver_rt::ListRest::Owned(__rest) => {
                            __hold1 = __rest;
                            evidence = &__hold1;
                        }
                        aver_rt::ListRest::Next => {
                            if ::core::ptr::eq(evidence, &__hold1) {
                                aver_rt::list_step_rest(&mut __hold1);
                            } else {
                                __hold1 = aver_rt::list_rest(evidence);
                            }
                            evidence = &__hold1;
                        }
                    }
                    continue;
                }
                None => {
                    return Ok(());
                }
            }
        }
    }
}

#[inline(always)]
pub fn agreeOne(
    base @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    evidence @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>,
) -> Result<(), AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Script>>::empty();
    let mut evidence @ _: &aver_rt::AverList<
        crate::proof_kernel::aver_generated::kernel::proof::Script,
    > = evidence;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = evidence;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((s, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::joint::agreement(base, s)?;
                    {
                        let __tco1 = rest;
                        match __tco1 {
                            aver_rt::ListRest::Lent(__rest) => {
                                evidence = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold1 = __rest;
                                evidence = &__hold1;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(evidence, &__hold1) {
                                    aver_rt::list_step_rest(&mut __hold1);
                                } else {
                                    __hold1 = aver_rt::list_rest(evidence);
                                }
                                evidence = &__hold1;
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

pub fn agreement(
    base @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
    s @ _: &crate::proof_kernel::aver_generated::kernel::proof::Script,
) -> Result<(), AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __arg5 @ _ = aver_rt::AverList::concat(
            &crate::proof_kernel::aver_generated::kernel::joint::signatures(&base.defs),
            &base.sigs.clone(),
        );
        {
            let __arg6 @ _ = aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::joint::signatures(&s.defs),
                &s.sigs.clone(),
            );
            crate::proof_kernel::aver_generated::kernel::joint::sameSigs(&__arg5, &__arg6)
        }
    }?;
    crate::proof_kernel::aver_generated::kernel::joint::sameSums(&base.sums, &s.sums)?;
    crate::proof_kernel::aver_generated::kernel::joint::sameRecs(&base.recs, &s.recs)?;
    crate::proof_kernel::aver_generated::kernel::joint::sameConsts(&base.consts, &s.consts)
}

#[inline(always)]
pub fn sameSums(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>>::empty();
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((x, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::joint::sumOne(x, ys)?;
                    {
                        let __tco0 = rest;
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                xs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                xs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(xs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(xs);
                                }
                                xs = &__hold0;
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
pub fn sumOne(
    x @ _: &crate::proof_kernel::aver_generated::kernel::proof::Sum,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>,
) -> Result<(), AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum>>::empty();
    let mut ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Sum> =
        ys;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ys;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((y, rest)) => {
                    if (x.name == y.name) {
                        {
                            let __arg4 @ _ = (x == y);
                            {
                                let __arg5 @ _ = aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(47usize);
                                        __b.push_str(&::aver_rt::str_lit!(
                                            "joint citation sum differs for "
                                        ));
                                        __b
                                    };
                                    __b.push_display(&(x.name));
                                    __b
                                });
                                return crate::proof_kernel::aver_generated::kernel::joint::require(
                                    __arg4, __arg5,
                                );
                            }
                        }
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ys = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ys = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ys, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ys);
                                    }
                                    ys = &__hold1;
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

#[inline(always)]
pub fn sameRecs(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>>::empty();
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((x, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::joint::recOne(x, ys)?;
                    {
                        let __tco0 = rest;
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                xs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                xs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(xs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(xs);
                                }
                                xs = &__hold0;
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
pub fn recOne(
    x @ _: &crate::proof_kernel::aver_generated::kernel::proof::Rec,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>,
) -> Result<(), AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec>>::empty();
    let mut ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Rec> =
        ys;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ys;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((y, rest)) => {
                    if (x.name == y.name) {
                        {
                            let __arg4 @ _ = (x == y);
                            {
                                let __arg5 @ _ = aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(50usize);
                                        __b.push_str(&::aver_rt::str_lit!(
                                            "joint citation record differs for "
                                        ));
                                        __b
                                    };
                                    __b.push_display(&(x.name));
                                    __b
                                });
                                return crate::proof_kernel::aver_generated::kernel::joint::require(
                                    __arg4, __arg5,
                                );
                            }
                        }
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ys = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ys = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ys, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ys);
                                    }
                                    ys = &__hold1;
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

#[inline(always)]
pub fn sameConsts(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
) -> Result<(), AverStr> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>>::empty();
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((x, rest)) => {
                    let _ = crate::proof_kernel::aver_generated::kernel::joint::constOne(x, ys)?;
                    {
                        let __tco0 = rest;
                        match __tco0 {
                            aver_rt::ListRest::Lent(__rest) => {
                                xs = __rest;
                            }
                            aver_rt::ListRest::Owned(__rest) => {
                                __hold0 = __rest;
                                xs = &__hold0;
                            }
                            aver_rt::ListRest::Next => {
                                if ::core::ptr::eq(xs, &__hold0) {
                                    aver_rt::list_step_rest(&mut __hold0);
                                } else {
                                    __hold0 = aver_rt::list_rest(xs);
                                }
                                xs = &__hold0;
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
pub fn constOne(
    x @ _: &crate::proof_kernel::aver_generated::kernel::proof::Const,
    ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>,
) -> Result<(), AverStr> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const>>::empty();
    let mut ys @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Const> =
        ys;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ys;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((y, rest)) => {
                    if (x.name == y.name) {
                        {
                            let __arg4 @ _ = (x == y);
                            {
                                let __arg5 @ _ = aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(52usize);
                                        __b.push_str(&::aver_rt::str_lit!(
                                            "joint citation constant differs for "
                                        ));
                                        __b
                                    };
                                    __b.push_display(&(x.name));
                                    __b
                                });
                                return crate::proof_kernel::aver_generated::kernel::joint::require(
                                    __arg4, __arg5,
                                );
                            }
                        }
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ys = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ys = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ys, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ys);
                                    }
                                    ys = &__hold1;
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

/// Synthesized collecting variant of `prepare`. Appends to a builder where `prepare` prepends to `done` and reverses on the way out, which reaches the same list without the cons chain or the reversal. Call sites that start the accumulator at `[]` are moved here.
#[inline(always)]
pub fn prepare__collected(
    mut d @ _: crate::proof_kernel::aver_generated::kernel::proof::Def,
    bs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut env @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut done @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut prefix @ _: AverStr,
    mut i @ _: aver_rt::AverInt,
) -> Result<
    (
        crate::proof_kernel::aver_generated::kernel::proof::Def,
        aver_rt::AverInt,
    ),
    AverStr,
> {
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
                    let (value, j) =
                        crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(
                            b.value.clone(),
                            prefix.clone(),
                            i.add(&aver_rt::AverInt::from_i64(1)),
                        )?;
                    {
                        let __tco1 = rest;
                        let __tco2 = aver_rt::AverList::prepend(
                            {
                                let __arg12 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TVar(crate::proof_kernel::aver_generated::kernel::term::Term__TVar(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(32usize); __b.push_display(&(prefix)); __b }; __b.push_display(&(i)); __b })));
                                crate::proof_kernel::aver_generated::kernel::term::bind(
                                    b.name.clone(),
                                    __arg12,
                                )
                            },
                            &env,
                        );
                        let __tco3 = aver_rt::list_builder_push(done, {
                            let __arg13 @ _ = aver_rt::AverStr::from({
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(32usize);
                                    __b.push_display(&(prefix));
                                    __b
                                };
                                __b.push_display(&(i));
                                __b
                            });
                            {
                                let __arg14 @ _ =
                                    crate::proof_kernel::aver_generated::kernel::subst::subst(
                                        value, &env,
                                    )?;
                                crate::proof_kernel::aver_generated::kernel::term::bind(
                                    __arg13, __arg14,
                                )
                            }
                        });
                        let __tco5 = j;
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
                        env = __tco2;
                        done = __tco3;
                        i = __tco5;
                        continue;
                    }
                }
                None => {
                    let (body, j) =
                        crate::proof_kernel::aver_generated::kernel::joint_terms::alpha(
                            d.body, prefix, i,
                        )?;
                    return Ok((
                        crate::proof_kernel::aver_generated::kernel::proof::Def {
                            lets: aver_rt::list_builder_finalize(done),
                            body: crate::proof_kernel::aver_generated::kernel::subst::subst(
                                body, &env,
                            )?,
                            ..d
                        },
                        j,
                    ));
                }
            }
        }
    }
}
