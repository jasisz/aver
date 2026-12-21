#[allow(unused_imports)]
use crate::proof_std::*;
use ::aver_rt::aver_list_match;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Cited {
    pub endings: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Ending>,
    pub laws: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Law>,
    pub facts: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Fact>,
}

impl PartialOrd for Cited {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Cited {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.endings.cmp(&other.endings))
            .then_with(|| self.facts.cmp(&other.facts))
            .then_with(|| self.laws.cmp(&other.laws))
    }
}

impl aver_rt::AverDisplay for Cited {
    fn aver_display(&self) -> String {
        format!(
            "Cited({})",
            vec![
                format!("endings: {}", self.endings.aver_display_inner()),
                format!("laws: {}", self.laws.aver_display_inner()),
                format!("facts: {}", self.facts.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

/// An atom's text.
pub fn atom(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<AverStr, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(a) => {
            let a = a.clone();
            Ok(a)
        }
        _ => Err(::aver_rt::str_lit!("expected an atom")),
    }
}

/// Atoms of a list.
#[inline(always)]
pub fn atoms(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::atom(s)?,
                crate::proof_std::aver_generated::kernel::decode::atoms(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// The items of a list.
pub fn items(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(xs) => Ok(xs.clone()),
        _ => Err(::aver_rt::str_lit!("expected a list")),
    }
}

/// A list headed by an atom: the tag and the arguments.
pub fn tagged(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<
    (
        AverStr,
        aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    ),
    AverStr,
> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, args)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(tag) => {
                        let tag = tag.clone();
                        Ok((tag, args))
                    }
                    _ => Err(::aver_rt::str_lit!("expected a tagged list")),
                },
                None => Err(::aver_rt::str_lit!("expected a tagged list")),
            }
        }
        _ => Err(::aver_rt::str_lit!("expected a tagged list")),
    }
}

/// One term.
pub fn term(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let (tag, args) = crate::proof_std::aver_generated::kernel::decode::tagged(s)?;
        crate::proof_std::aver_generated::kernel::decode::termOf(tag, &args)
    }
}

/// A term by its tag.
#[inline(always)]
pub fn termOf(
    tag @ _: AverStr,
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __dispatch_subject = &*tag;
        if &*__dispatch_subject == "i" {
            crate::proof_std::aver_generated::kernel::decode::intTerm(args)
        } else {
            if &*__dispatch_subject == "b" {
                crate::proof_std::aver_generated::kernel::decode::boolTerm(args)
            } else {
                if &*__dispatch_subject == "s" {
                    crate::proof_std::aver_generated::kernel::decode::textTerm(args)
                } else {
                    if &*__dispatch_subject == "unit" {
                        Ok(crate::proof_std::aver_generated::kernel::term::Term::TUnit)
                    } else {
                        if &*__dispatch_subject == "v" {
                            crate::proof_std::aver_generated::kernel::decode::nameTerm(args)
                        } else {
                            if &*__dispatch_subject == "hole" {
                                Ok(crate::proof_std::aver_generated::kernel::term::Term::THole)
                            } else {
                                if &*__dispatch_subject == "get" {
                                    crate::proof_std::aver_generated::kernel::decode::getTerm(args)
                                } else {
                                    if &*__dispatch_subject == "call" {
                                        crate::proof_std::aver_generated::kernel::decode::headed(
                                            args,
                                            ::aver_rt::str_lit!("call"),
                                        )
                                    } else {
                                        if &*__dispatch_subject == "bi" {
                                            crate::proof_std::aver_generated::kernel::decode::headed(
                                                args,
                                                ::aver_rt::str_lit!("bi"),
                                            )
                                        } else {
                                            if &*__dispatch_subject == "ctor" {
                                                crate::proof_std::aver_generated::kernel::decode::headed(args, ::aver_rt::str_lit!("ctor"))
                                            } else {
                                                if &*__dispatch_subject == "op" {
                                                    crate::proof_std::aver_generated::kernel::decode::opTerm(args)
                                                } else {
                                                    if &*__dispatch_subject == "neg" {
                                                        crate::proof_std::aver_generated::kernel::decode::negTerm(args)
                                                    } else {
                                                        if &*__dispatch_subject == "match" {
                                                            crate::proof_std::aver_generated::kernel::decode::matchTerm(args)
                                                        } else {
                                                            if &*__dispatch_subject == "str" {
                                                                Ok(crate::proof_std::aver_generated::kernel::term::Term::TParts(crate::proof_std::aver_generated::kernel::term::Term__TParts(crate::proof_std::aver_generated::kernel::decode::terms(args)?)))
                                                            } else {
                                                                if &*__dispatch_subject == "list" {
                                                                    Ok(crate::proof_std::aver_generated::kernel::term::Term::TList(crate::proof_std::aver_generated::kernel::term::Term__TList(crate::proof_std::aver_generated::kernel::decode::terms(args)?)))
                                                                } else {
                                                                    if &*__dispatch_subject
                                                                        == "tuple"
                                                                    {
                                                                        Ok(crate::proof_std::aver_generated::kernel::term::Term::TTuple(crate::proof_std::aver_generated::kernel::term::Term__TTuple(crate::proof_std::aver_generated::kernel::decode::terms(args)?)))
                                                                    } else {
                                                                        if &*__dispatch_subject
                                                                            == "rec"
                                                                        {
                                                                            crate::proof_std::aver_generated::kernel::decode::recTerm(args)
                                                                        } else {
                                                                            if &*__dispatch_subject
                                                                                == "upd"
                                                                            {
                                                                                crate::proof_std::aver_generated::kernel::decode::updTerm(args)
                                                                            } else {
                                                                                Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(29usize); __b.push_str(&::aver_rt::str_lit!("unknown term ")); __b }; __b.push_display(&(tag)); __b }))
                                                                            }
                                                                        }
                                                                    }
                                                                }
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

/// (i DIGITS)
pub fn intTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(d) => {
                    let d = d.clone();
                    {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(crate::proof_std::aver_generated::kernel::term::Term::TInt(
                                crate::proof_std::aver_generated::kernel::term::Term__TInt(
                                    ({
                                        let __s = &(d);
                                        __s.parse::<aver_rt::AverInt>()
                                            .map_err(|_| format!("Cannot parse '{}' as Int", __s))
                                    })
                                    .into_aver()?,
                                ),
                            ))
                        } else {
                            Err(::aver_rt::str_lit!("malformed integer"))
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed integer")),
            },
            None => Err(::aver_rt::str_lit!("malformed integer")),
        }
    }
}

/// (b true) or (b false)
pub fn boolTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => {
                match __pat0 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat2) => {
                        let __dispatch_subject = &**__pat2;
                        if &*__dispatch_subject == "true" {
                            {
                                let __list_subject = __pat1;
                                if __list_subject.is_empty() {
                                    Ok(crate::proof_std::aver_generated::kernel::term::Term::TBool(
                                        crate::proof_std::aver_generated::kernel::term::Term__TBool(
                                            true,
                                        ),
                                    ))
                                } else {
                                    Err(::aver_rt::str_lit!("malformed Bool"))
                                }
                            }
                        } else {
                            if &*__dispatch_subject == "false" {
                                {
                                    let __list_subject = __pat1;
                                    if __list_subject.is_empty() {
                                        Ok(crate::proof_std::aver_generated::kernel::term::Term::TBool(crate::proof_std::aver_generated::kernel::term::Term__TBool(false)))
                                    } else {
                                        Err(::aver_rt::str_lit!("malformed Bool"))
                                    }
                                }
                            } else {
                                Err(::aver_rt::str_lit!("malformed Bool"))
                            }
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed Bool")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed Bool")),
        }
    }
}

/// (s "text")
pub fn textTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Text(t) => {
                    let t = t.clone();
                    {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(crate::proof_std::aver_generated::kernel::term::Term::TStr(
                                crate::proof_std::aver_generated::kernel::term::Term__TStr(t),
                            ))
                        } else {
                            Err(::aver_rt::str_lit!("malformed text"))
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed text")),
            },
            None => Err(::aver_rt::str_lit!("malformed text")),
        }
    }
}

/// (v NAME)
pub fn nameTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                    let n = n.clone();
                    {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(crate::proof_std::aver_generated::kernel::term::Term::TVar(
                                crate::proof_std::aver_generated::kernel::term::Term__TVar(n),
                            ))
                        } else {
                            Err(::aver_rt::str_lit!("malformed variable"))
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed variable")),
            },
            None => Err(::aver_rt::str_lit!("malformed variable")),
        }
    }
}

/// (get TERM FIELD)
pub fn getTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((o, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((__pat1, __pat2)) => {
                        match __pat1 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(f) => {
                                let f = f.clone();
                                {
                                    let __list_subject = __pat2;
                                    if __list_subject.is_empty() {
                                        Ok(crate::proof_std::aver_generated::kernel::term::Term::TGet(crate::proof_std::aver_generated::kernel::term::Term__TGet(crate::proof_std::aver_generated::kernel::decode::term(o)?, f)))
                                    } else {
                                        Err(::aver_rt::str_lit!("malformed field access"))
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed field access")),
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed field access")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed field access")),
        }
    }
}

/// (call NAME TERM…), (bi NAME TERM…), (ctor NAME TERM…)
pub fn headed(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    kind @ _: AverStr,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(name) => {
                    let name = name.clone();
                    {
                        let __arg5 @ _ =
                            crate::proof_std::aver_generated::kernel::decode::terms(&rest)?;
                        crate::proof_std::aver_generated::kernel::decode::headedOf(
                            &kind, name, __arg5,
                        )
                    }
                }
                _ => Err(aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(26usize);
                        __b.push_str(&::aver_rt::str_lit!("malformed "));
                        __b
                    };
                    __b.push_display(&(kind));
                    __b
                })),
            },
            None => Err(aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(26usize);
                    __b.push_str(&::aver_rt::str_lit!("malformed "));
                    __b
                };
                __b.push_display(&(kind));
                __b
            })),
        }
    }
}

/// The term for a headed form.
#[inline(always)]
pub fn headedOf(
    kind @ _: &AverStr,
    name @ _: AverStr,
    mut xs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __dispatch_subject = &**kind;
        if &*__dispatch_subject == "call" {
            Ok(crate::proof_std::aver_generated::kernel::term::Term::TCall(
                {
                    let __field0 = name;
                    let __field1 = xs;
                    crate::proof_std::aver_generated::kernel::term::Term__TCall(__field1, __field0)
                },
            ))
        } else {
            if &*__dispatch_subject == "bi" {
                Ok(crate::proof_std::aver_generated::kernel::term::Term::TBi({
                    let __field0 = name;
                    let __field1 = xs;
                    crate::proof_std::aver_generated::kernel::term::Term__TBi(__field1, __field0)
                }))
            } else {
                Ok(crate::proof_std::aver_generated::kernel::term::Term::TCtor(
                    {
                        let __field0 = name;
                        let __field1 = xs;
                        crate::proof_std::aver_generated::kernel::term::Term__TCtor(
                            __field1, __field0,
                        )
                    },
                ))
            }
        }
    }
}

/// (op OP TERM TERM)
pub fn opTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(o) => {
                    let o = o.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((a, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((b, __pat3)) => {
                                        let __list_subject = __pat3;
                                        if __list_subject.is_empty() {
                                            Ok(crate::proof_std::aver_generated::kernel::term::Term::TOp(crate::proof_std::aver_generated::kernel::term::Term__TOp(o, crate::proof_std::aver_generated::kernel::decode::term(a)?, crate::proof_std::aver_generated::kernel::decode::term(b)?)))
                                        } else {
                                            Err(::aver_rt::str_lit!("malformed operator"))
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed operator")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed operator")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed operator")),
            },
            None => Err(::aver_rt::str_lit!("malformed operator")),
        }
    }
}

/// (neg TERM)
pub fn negTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, __pat0)) => {
                let __list_subject = __pat0;
                if __list_subject.is_empty() {
                    Ok(crate::proof_std::aver_generated::kernel::term::Term::TNeg(
                        crate::proof_std::aver_generated::kernel::term::Term__TNeg(
                            crate::proof_std::aver_generated::kernel::decode::term(a)?,
                        ),
                    ))
                } else {
                    Err(::aver_rt::str_lit!("malformed negation"))
                }
            }
            None => Err(::aver_rt::str_lit!("malformed negation")),
        }
    }
}

/// (match TERM (arm PAT TERM)…)
pub fn matchTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(
                crate::proof_std::aver_generated::kernel::term::Term::TMatch(
                    crate::proof_std::aver_generated::kernel::term::Term__TMatch(
                        crate::proof_std::aver_generated::kernel::decode::term(s)?,
                        crate::proof_std::aver_generated::kernel::decode::arms(&rest)?,
                    ),
                ),
            ),
            None => Err(::aver_rt::str_lit!("malformed match")),
        }
    }
}

/// Match arms.
#[inline(always)]
pub fn arms(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Arm>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::arm(s)?,
                crate::proof_std::aver_generated::kernel::decode::arms(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (arm PAT TERM)
pub fn arm(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::term::Arm, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "arm" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((p, __pat4)) => {
                                        let __list_subject = __pat4;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((b, __pat5)) => {
                                                let __list_subject = __pat5;
                                                if __list_subject.is_empty() {
                                                    Ok(crate::proof_std::aver_generated::kernel::term::Arm { pattern: crate::proof_std::aver_generated::kernel::decode::pat(p)?, body: crate::proof_std::aver_generated::kernel::decode::term(b)? })
                                                } else {
                                                    Err(::aver_rt::str_lit!("malformed arm"))
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed arm")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed arm")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed arm")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed arm")),
                },
                None => Err(::aver_rt::str_lit!("malformed arm")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed arm")),
    }
}

/// A pattern.
pub fn pat(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::term::Pat, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let (tag, args) = crate::proof_std::aver_generated::kernel::decode::tagged(s)?;
        crate::proof_std::aver_generated::kernel::decode::patOf(tag, &args)
    }
}

/// A pattern by its tag.
#[inline(always)]
pub fn patOf(
    tag @ _: AverStr,
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Pat, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __dispatch_subject = &*tag;
        if &*__dispatch_subject == "pw" {
            Ok(crate::proof_std::aver_generated::kernel::term::Pat::PWild)
        } else {
            if &*__dispatch_subject == "pv" {
                Ok(crate::proof_std::aver_generated::kernel::term::Pat::PVar(
                    crate::proof_std::aver_generated::kernel::decode::onlyAtom(args)?,
                ))
            } else {
                if &*__dispatch_subject == "pl" {
                    crate::proof_std::aver_generated::kernel::decode::patLit(args)
                } else {
                    if &*__dispatch_subject == "pnil" {
                        Ok(crate::proof_std::aver_generated::kernel::term::Pat::PNil)
                    } else {
                        if &*__dispatch_subject == "pcons" {
                            crate::proof_std::aver_generated::kernel::decode::patCons(args)
                        } else {
                            if &*__dispatch_subject == "pt" {
                                Ok(crate::proof_std::aver_generated::kernel::term::Pat::PTuple(
                                    crate::proof_std::aver_generated::kernel::decode::pats(args)?,
                                ))
                            } else {
                                if &*__dispatch_subject == "pc" {
                                    crate::proof_std::aver_generated::kernel::decode::patCtor(args)
                                } else {
                                    Err(aver_rt::AverStr::from({
                                        let mut __b = {
                                            let mut __b = aver_rt::Buffer::with_capacity(32usize);
                                            __b.push_str(&::aver_rt::str_lit!("unknown pattern "));
                                            __b
                                        };
                                        __b.push_display(&(tag));
                                        __b
                                    }))
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

/// The single atom of a form.
pub fn onlyAtom(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<AverStr, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(a) => {
                    let a = a.clone();
                    {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(a)
                        } else {
                            Err(::aver_rt::str_lit!("expected one atom"))
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("expected one atom")),
            },
            None => Err(::aver_rt::str_lit!("expected one atom")),
        }
    }
}

/// (pl TERM)
pub fn patLit(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Pat, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, __pat0)) => {
                let __list_subject = __pat0;
                if __list_subject.is_empty() {
                    Ok(crate::proof_std::aver_generated::kernel::term::Pat::PLit(
                        crate::proof_std::aver_generated::kernel::decode::term(t)?,
                    ))
                } else {
                    Err(::aver_rt::str_lit!("malformed literal pattern"))
                }
            }
            None => Err(::aver_rt::str_lit!("malformed literal pattern")),
        }
    }
}

/// (pcons HEAD TAIL)
pub fn patCons(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Pat, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                    let h = h.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((__pat2, __pat3)) => match __pat2 {
                                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(t) => {
                                    let t = t.clone();
                                    {
                                        let __list_subject = __pat3;
                                        if __list_subject.is_empty() {
                                            Ok(crate::proof_std::aver_generated::kernel::term::Pat::PCons(h, t))
                                        } else {
                                            Err(::aver_rt::str_lit!("malformed cons pattern"))
                                        }
                                    }
                                }
                                _ => Err(::aver_rt::str_lit!("malformed cons pattern")),
                            },
                            None => Err(::aver_rt::str_lit!("malformed cons pattern")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed cons pattern")),
            },
            None => Err(::aver_rt::str_lit!("malformed cons pattern")),
        }
    }
}

/// (pc CTOR NAME…)
pub fn patCtor(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Pat, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, names)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(c) => {
                    let c = c.clone();
                    Ok(crate::proof_std::aver_generated::kernel::term::Pat::PCtor(
                        c,
                        crate::proof_std::aver_generated::kernel::decode::atoms(&names)?,
                    ))
                }
                _ => Err(::aver_rt::str_lit!("malformed constructor pattern")),
            },
            None => Err(::aver_rt::str_lit!("malformed constructor pattern")),
        }
    }
}

/// Several patterns.
#[inline(always)]
pub fn pats(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Pat>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::pat(s)?,
                crate::proof_std::aver_generated::kernel::decode::pats(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (rec TYPE (FIELD TERM)…)
pub fn recTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, fs)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(ty) => {
                    let ty = ty.clone();
                    Ok(crate::proof_std::aver_generated::kernel::term::Term::TRec(
                        crate::proof_std::aver_generated::kernel::term::Term__TRec(
                            ty,
                            crate::proof_std::aver_generated::kernel::decode::fields(&fs)?,
                        ),
                    ))
                }
                _ => Err(::aver_rt::str_lit!("malformed record")),
            },
            None => Err(::aver_rt::str_lit!("malformed record")),
        }
    }
}

/// (upd TYPE TERM (FIELD TERM)…)
pub fn updTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => {
                match __pat0 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(ty) => {
                        let ty = ty.clone();
                        {
                            let __list_subject = __pat1;
                            match aver_rt::list_uncons(&__list_subject) { Some((b, fs)) => { Ok(crate::proof_std::aver_generated::kernel::term::Term::TUpd(crate::proof_std::aver_generated::kernel::term::Term__TUpd(ty, crate::proof_std::aver_generated::kernel::decode::term(b)?, crate::proof_std::aver_generated::kernel::decode::fields(&fs)?))) }, None => { Err(::aver_rt::str_lit!("malformed record update")) } }
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed record update")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed record update")),
        }
    }
}

/// (FIELD TERM)…
#[inline(always)]
pub fn fields(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Field>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                                let n = n.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((v, __pat4)) => {
                                            let __list_subject = __pat4;
                                            if __list_subject.is_empty() {
                                                Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::term::Field { name: n, value: crate::proof_std::aver_generated::kernel::decode::term(v)? }, crate::proof_std::aver_generated::kernel::decode::fields(&rest)?))
                                            } else {
                                                Err(::aver_rt::str_lit!("malformed field"))
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed field")),
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed field")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed field")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed field")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Several terms.
#[inline(always)]
pub fn terms(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::term(s)?,
                crate::proof_std::aver_generated::kernel::decode::terms(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// A parenthesised list of terms.
#[inline(always)]
pub fn termList(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    let __arg1 @ _ = crate::proof_std::aver_generated::kernel::decode::items(s)?;
    crate::proof_std::aver_generated::kernel::decode::terms(&__arg1)
}

/// ((NAME TERM)…)
#[inline(always)]
pub fn bindings(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Binding>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    let __arg1 @ _ = crate::proof_std::aver_generated::kernel::decode::items(s)?;
    crate::proof_std::aver_generated::kernel::decode::bindingsOf(&__arg1)
}

/// Each (NAME TERM).
#[inline(always)]
pub fn bindingsOf(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Binding>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                                let n = n.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((v, __pat4)) => {
                                            let __list_subject = __pat4;
                                            if __list_subject.is_empty() {
                                                Ok(aver_rt::AverList::prepend_owned({ let __arg9 @ _ = crate::proof_std::aver_generated::kernel::decode::term(v)?; crate::proof_std::aver_generated::kernel::term::bind(n, __arg9) }, crate::proof_std::aver_generated::kernel::decode::bindingsOf(&rest)?))
                                            } else {
                                                Err(::aver_rt::str_lit!("malformed binding"))
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed binding")),
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed binding")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed binding")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed binding")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// One proof step.
pub fn proof(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let (tag, args) = crate::proof_std::aver_generated::kernel::decode::tagged(s)?;
        crate::proof_std::aver_generated::kernel::decode::proofOf(tag, &args)
    }
}

/// A proof step by its rule.
#[inline(always)]
pub fn proofOf(
    tag @ _: AverStr,
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __dispatch_subject = &*tag;
        if &*__dispatch_subject == "joint" {
            crate::proof_std::aver_generated::kernel::decode::jointProof(args)
        } else {
            if &*__dispatch_subject == "measure" {
                Ok(
                    crate::proof_std::aver_generated::kernel::proof::Proof::PMeasure(
                        crate::proof_std::aver_generated::kernel::proof::Proof__PMeasure(
                            crate::proof_std::aver_generated::kernel::decode::measureClaims(args)?,
                        ),
                    ),
                )
            } else {
                if &*__dispatch_subject == "refl" {
                    Ok(
                        crate::proof_std::aver_generated::kernel::proof::Proof::PRefl(
                            crate::proof_std::aver_generated::kernel::proof::Proof__PRefl(
                                crate::proof_std::aver_generated::kernel::decode::oneTerm(args)?,
                            ),
                        ),
                    )
                } else {
                    if &*__dispatch_subject == "symm" {
                        Ok(
                            crate::proof_std::aver_generated::kernel::proof::Proof::PSymm(
                                crate::proof_std::aver_generated::kernel::proof::Proof__PSymm(
                                    crate::proof_std::aver_generated::kernel::decode::oneProof(
                                        args,
                                    )?,
                                ),
                            ),
                        )
                    } else {
                        if &*__dispatch_subject == "trans" {
                            crate::proof_std::aver_generated::kernel::decode::transProof(args)
                        } else {
                            if &*__dispatch_subject == "congr" {
                                crate::proof_std::aver_generated::kernel::decode::congrProof(args)
                            } else {
                                if &*__dispatch_subject == "unfold" {
                                    crate::proof_std::aver_generated::kernel::decode::unfoldProof(
                                        args,
                                    )
                                } else {
                                    if &*__dispatch_subject == "const" {
                                        Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PConst(crate::proof_std::aver_generated::kernel::proof::Proof__PConst(crate::proof_std::aver_generated::kernel::decode::onlyAtom(args)?)))
                                    } else {
                                        if &*__dispatch_subject == "arm" {
                                            crate::proof_std::aver_generated::kernel::decode::armProof(args)
                                        } else {
                                            if &*__dispatch_subject == "proj" {
                                                Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PProj(crate::proof_std::aver_generated::kernel::proof::Proof__PProj(crate::proof_std::aver_generated::kernel::decode::oneTerm(args)?)))
                                            } else {
                                                if &*__dispatch_subject == "cell" {
                                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PCell(crate::proof_std::aver_generated::kernel::proof::Proof__PCell(crate::proof_std::aver_generated::kernel::decode::oneTerm(args)?)))
                                                } else {
                                                    if &*__dispatch_subject == "hyp" {
                                                        Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PHyp(crate::proof_std::aver_generated::kernel::proof::Proof__PHyp(crate::proof_std::aver_generated::kernel::decode::onlyAtom(args)?)))
                                                    } else {
                                                        if &*__dispatch_subject == "rule" {
                                                            crate::proof_std::aver_generated::kernel::decode::instanceProof(args, ::aver_rt::str_lit!("rule"))
                                                        } else {
                                                            if &*__dispatch_subject == "law" {
                                                                crate::proof_std::aver_generated::kernel::decode::instanceProof(args, ::aver_rt::str_lit!("law"))
                                                            } else {
                                                                if &*__dispatch_subject == "compute"
                                                                {
                                                                    crate::proof_std::aver_generated::kernel::decode::computeProof(args)
                                                                } else {
                                                                    if &*__dispatch_subject
                                                                        == "cases"
                                                                    {
                                                                        crate::proof_std::aver_generated::kernel::decode::casesProof(args)
                                                                    } else {
                                                                        if &*__dispatch_subject
                                                                            == "split"
                                                                        {
                                                                            crate::proof_std::aver_generated::kernel::decode::splitProof(args)
                                                                        } else {
                                                                            if &*__dispatch_subject
                                                                                == "have"
                                                                            {
                                                                                crate::proof_std::aver_generated::kernel::decode::haveProof(args)
                                                                            } else {
                                                                                if &*__dispatch_subject == "enum" { crate::proof_std::aver_generated::kernel::decode::enumProof(args) } else { if &*__dispatch_subject == "absurd" { crate::proof_std::aver_generated::kernel::decode::absurdProof(args) } else { if &*__dispatch_subject == "induct" { crate::proof_std::aver_generated::kernel::decode::inductProof(args) } else { if &*__dispatch_subject == "listinduct" { crate::proof_std::aver_generated::kernel::decode::listInductProof(args) } else { if &*__dispatch_subject == "listcases" { crate::proof_std::aver_generated::kernel::decode::listCasesProof(args) } else { if &*__dispatch_subject == "leninduct" { crate::proof_std::aver_generated::kernel::decode::lenInductProof(args) } else { if &*__dispatch_subject == "sizeinduct" { crate::proof_std::aver_generated::kernel::decode::sizeInductProof(args) } else { if &*__dispatch_subject == "subterm" { crate::proof_std::aver_generated::kernel::decode::subtermProof(args) } else { if &*__dispatch_subject == "ring" { crate::proof_std::aver_generated::kernel::decode::ringProof(args) } else { if &*__dispatch_subject == "linear" { crate::proof_std::aver_generated::kernel::decode::linearProof(args) } else { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(29usize); __b.push_str(&::aver_rt::str_lit!("unknown rule ")); __b }; __b.push_display(&(tag)); __b })) } } } } } } } } } }
                                                                            }
                                                                        }
                                                                    }
                                                                }
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

/// The single term of a step.
pub fn oneTerm(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::term::Term, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, __pat0)) => {
                let __list_subject = __pat0;
                if __list_subject.is_empty() {
                    crate::proof_std::aver_generated::kernel::decode::term(t)
                } else {
                    Err(::aver_rt::str_lit!("expected one term"))
                }
            }
            None => Err(::aver_rt::str_lit!("expected one term")),
        }
    }
}

/// The single sub-proof of a step.
pub fn oneProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, __pat0)) => {
                let __list_subject = __pat0;
                if __list_subject.is_empty() {
                    crate::proof_std::aver_generated::kernel::decode::proof(p)
                } else {
                    Err(::aver_rt::str_lit!("expected one proof"))
                }
            }
            None => Err(::aver_rt::str_lit!("expected one proof")),
        }
    }
}

/// Several proofs.
#[inline(always)]
pub fn proofs(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Proof>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::proof(s)?,
                crate::proof_std::aver_generated::kernel::decode::proofs(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (trans (TERM…) PROOF…)
pub fn transProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((ts, steps)) => Ok(
                crate::proof_std::aver_generated::kernel::proof::Proof::PTrans(
                    crate::proof_std::aver_generated::kernel::proof::Proof__PTrans(
                        crate::proof_std::aver_generated::kernel::decode::termList(ts)?,
                        crate::proof_std::aver_generated::kernel::decode::proofs(&steps)?,
                    ),
                ),
            ),
            None => Err(::aver_rt::str_lit!("malformed trans")),
        }
    }
}

/// (congr CONTEXT PROOF)
pub fn congrProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((p, __pat1)) => {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(
                                crate::proof_std::aver_generated::kernel::proof::Proof::PCongr(
                                    crate::proof_std::aver_generated::kernel::proof::Proof__PCongr(
                                        crate::proof_std::aver_generated::kernel::decode::term(c)?,
                                        crate::proof_std::aver_generated::kernel::decode::proof(p)?,
                                    ),
                                ),
                            )
                        } else {
                            Err(::aver_rt::str_lit!("malformed congr"))
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed congr")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed congr")),
        }
    }
}

/// (unfold FN ARM (TERM…) (TERM…) [PROOF])
pub fn unfoldProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(f) => {
                    let f = f.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((__pat2, __pat3)) => match __pat2 {
                                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(k) => {
                                    let k = k.clone();
                                    {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((xs, __pat4)) => {
                                                let __list_subject = __pat4;
                                                match aver_rt::list_uncons(&__list_subject) { Some((ys, given)) => { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PUnfold({ let __field0 = f; let __field1 = ({ let __s = &(k); __s.parse::<aver_rt::AverInt>().map_err(|_| format!("Cannot parse '{}' as Int", __s)) }).into_aver()?; let __field2 = crate::proof_std::aver_generated::kernel::decode::termList(xs)?; let __field3 = crate::proof_std::aver_generated::kernel::decode::termList(ys)?; let __field4 = crate::proof_std::aver_generated::kernel::decode::proofs(&given)?; crate::proof_std::aver_generated::kernel::proof::Proof__PUnfold(__field1, __field0, __field2, __field3, __field4) })) }, None => { Err(::aver_rt::str_lit!("malformed unfold")) } }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed unfold")),
                                        }
                                    }
                                }
                                _ => Err(::aver_rt::str_lit!("malformed unfold")),
                            },
                            None => Err(::aver_rt::str_lit!("malformed unfold")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed unfold")),
            },
            None => Err(::aver_rt::str_lit!("malformed unfold")),
        }
    }
}

/// (arm ARM (TERM…) MATCH PROOF)
pub fn armProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(k) => {
                    let k = k.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((ys, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((t, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((p, __pat4)) => {
                                                let __list_subject = __pat4;
                                                if __list_subject.is_empty() {
                                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PArm(crate::proof_std::aver_generated::kernel::proof::Proof__PArm(({ let __s = &(k); __s.parse::<aver_rt::AverInt>().map_err(|_| format!("Cannot parse '{}' as Int", __s)) }).into_aver()?, crate::proof_std::aver_generated::kernel::decode::termList(ys)?, crate::proof_std::aver_generated::kernel::decode::term(t)?, crate::proof_std::aver_generated::kernel::decode::proof(p)?)))
                                                } else {
                                                    Err(::aver_rt::str_lit!("malformed arm step"))
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed arm step")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed arm step")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed arm step")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed arm step")),
            },
            None => Err(::aver_rt::str_lit!("malformed arm step")),
        }
    }
}

/// (rule ID ((NAME TERM)…) PROOF…) or (law KEY ((NAME TERM)…) [PROOF])
pub fn instanceProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    kind @ _: AverStr,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(id) => {
                    let id = id.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((bs, ps)) => {
                                let __arg7 @ _ =
                                    crate::proof_std::aver_generated::kernel::decode::bindings(bs)?;
                                {
                                    let __arg8 @ _ =
                                        crate::proof_std::aver_generated::kernel::decode::proofs(
                                            &ps,
                                        )?;
                                    crate::proof_std::aver_generated::kernel::decode::instanceOf(
                                        &kind, id, __arg7, __arg8,
                                    )
                                }
                            }
                            None => Err(aver_rt::AverStr::from({
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(26usize);
                                    __b.push_str(&::aver_rt::str_lit!("malformed "));
                                    __b
                                };
                                __b.push_display(&(kind));
                                __b
                            })),
                        }
                    }
                }
                _ => Err(aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(26usize);
                        __b.push_str(&::aver_rt::str_lit!("malformed "));
                        __b
                    };
                    __b.push_display(&(kind));
                    __b
                })),
            },
            None => Err(aver_rt::AverStr::from({
                let mut __b = {
                    let mut __b = aver_rt::Buffer::with_capacity(26usize);
                    __b.push_str(&::aver_rt::str_lit!("malformed "));
                    __b
                };
                __b.push_display(&(kind));
                __b
            })),
        }
    }
}

/// A rule or law instance.
pub fn instanceOf(
    kind @ _: &AverStr,
    id @ _: AverStr,
    mut bs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Binding>,
    mut ps @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Proof>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match &**kind {
        "rule" => Ok(
            crate::proof_std::aver_generated::kernel::proof::Proof::PRule(
                crate::proof_std::aver_generated::kernel::proof::Proof__PRule(id, bs, ps),
            ),
        ),
        _ => Ok(
            crate::proof_std::aver_generated::kernel::proof::Proof::PLaw(
                crate::proof_std::aver_generated::kernel::proof::Proof__PLaw(id, bs, ps),
            ),
        ),
    }
}

/// (compute TERM TERM)
pub fn computeProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((b, __pat1)) => {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PCompute(crate::proof_std::aver_generated::kernel::proof::Proof__PCompute(crate::proof_std::aver_generated::kernel::decode::term(a)?, crate::proof_std::aver_generated::kernel::decode::term(b)?)))
                        } else {
                            Err(::aver_rt::str_lit!("malformed compute"))
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed compute")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed compute")),
        }
    }
}

/// (cases TERM NAME PROOF PROOF)
pub fn casesProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((on, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((__pat1, __pat2)) => match __pat1 {
                        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                            let h = h.clone();
                            {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((t, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((f, __pat4)) => {
                                                let __list_subject = __pat4;
                                                if __list_subject.is_empty() {
                                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PCases(crate::proof_std::aver_generated::kernel::proof::Proof__PCases(crate::proof_std::aver_generated::kernel::decode::term(on)?, h, crate::proof_std::aver_generated::kernel::decode::proof(t)?, crate::proof_std::aver_generated::kernel::decode::proof(f)?)))
                                                } else {
                                                    Err(::aver_rt::str_lit!("malformed cases"))
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed cases")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed cases")),
                                }
                            }
                        }
                        _ => Err(::aver_rt::str_lit!("malformed cases")),
                    },
                    None => Err(::aver_rt::str_lit!("malformed cases")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed cases")),
        }
    }
}

/// (split TERM NAME (LITERAL…) (case CTOR (NAME…) PROOF)…)
pub fn splitProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((on, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((__pat1, __pat2)) => match __pat1 {
                        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                            let h = h.clone();
                            {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((ks, cs)) => { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PSplit(crate::proof_std::aver_generated::kernel::proof::Proof__PSplit(crate::proof_std::aver_generated::kernel::decode::term(on)?, h, crate::proof_std::aver_generated::kernel::decode::termList(ks)?, crate::proof_std::aver_generated::kernel::decode::splitCases(&cs)?))) }, None => { Err(::aver_rt::str_lit!("malformed split")) } }
                            }
                        }
                        _ => Err(::aver_rt::str_lit!("malformed split")),
                    },
                    None => Err(::aver_rt::str_lit!("malformed split")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed split")),
        }
    }
}

/// (case CTOR (NAME…) PROOF)…
#[inline(always)]
pub fn splitCases(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::SplitCase>, AverStr>
{
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat4) => {
                                match &**__pat4 {
                                    "case" => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(c) => {
            let c = c.clone();
            { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((bs, __pat7)) => { { let __list_subject = __pat7; match aver_rt::list_uncons(&__list_subject) { Some((p, __pat8)) => { { let __list_subject = __pat8; if __list_subject.is_empty() { Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::SplitCase { ctor: c, binders: { let __arg14 @ _ = crate::proof_std::aver_generated::kernel::decode::items(bs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg14) }?, proof: crate::proof_std::aver_generated::kernel::decode::proof(p)? }, crate::proof_std::aver_generated::kernel::decode::splitCases(&rest)?)) } else { Err(::aver_rt::str_lit!("malformed split case")) } } }, None => { Err(::aver_rt::str_lit!("malformed split case")) } } } }, None => { Err(::aver_rt::str_lit!("malformed split case")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed split case"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed split case")) } }
                                    }
                                    _ => Err(::aver_rt::str_lit!("malformed split case")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed split case")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed split case")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed split case")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (have NAME TERM PROOF PROOF)
pub fn haveProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                    let h = h.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((fact, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((p, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((body, __pat4)) => {
                                                let __list_subject = __pat4;
                                                if __list_subject.is_empty() {
                                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PHave(crate::proof_std::aver_generated::kernel::proof::Proof__PHave(h, crate::proof_std::aver_generated::kernel::decode::term(fact)?, crate::proof_std::aver_generated::kernel::decode::proof(p)?, crate::proof_std::aver_generated::kernel::decode::proof(body)?)))
                                                } else {
                                                    Err(::aver_rt::str_lit!("malformed have"))
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed have")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed have")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed have")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed have")),
            },
            None => Err(::aver_rt::str_lit!("malformed have")),
        }
    }
}

/// (enum NAME TERM TERM PROOF…)
pub fn enumProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
                    let v = v.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((l, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((r, cs)) => { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PEnum(crate::proof_std::aver_generated::kernel::proof::Proof__PEnum(v, crate::proof_std::aver_generated::kernel::decode::term(l)?, crate::proof_std::aver_generated::kernel::decode::term(r)?, crate::proof_std::aver_generated::kernel::decode::proofs(&cs)?))) }, None => { Err(::aver_rt::str_lit!("malformed enum")) } }
                            }
                            None => Err(::aver_rt::str_lit!("malformed enum")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed enum")),
            },
            None => Err(::aver_rt::str_lit!("malformed enum")),
        }
    }
}

/// (linear TERM BOOL (NAME…) (INT…) (cut INT (INT…))…); BOOL is true or false.
pub fn linearProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((__pat1, __pat2)) => match __pat1 {
                        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                            let __dispatch_subject = &**__pat3;
                            if &*__dispatch_subject == "true" {
                                {
                                    let __list_subject = __pat2;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((hs, __pat4)) => {
                                            let __list_subject = __pat4;
                                            match aver_rt::list_uncons(&__list_subject) { Some((ws, cs)) => { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PLinear({ let __field0 = crate::proof_std::aver_generated::kernel::decode::term(g)?; let __field1 = true; let __field2 = { let __arg14 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg14) }?; let __field3 = { let __arg15 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ws)?; crate::proof_std::aver_generated::kernel::decode::ints(&__arg15) }?; let __field4 = crate::proof_std::aver_generated::kernel::decode::cuts(&cs)?; crate::proof_std::aver_generated::kernel::proof::Proof__PLinear(__field1, __field0, __field2, __field3, __field4) })) }, None => { Err(::aver_rt::str_lit!("malformed linear")) } }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed linear")),
                                    }
                                }
                            } else {
                                if &*__dispatch_subject == "false" {
                                    {
                                        let __list_subject = __pat2;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((hs, __pat5)) => {
                                                let __list_subject = __pat5;
                                                match aver_rt::list_uncons(&__list_subject) { Some((ws, cs)) => { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PLinear({ let __field0 = crate::proof_std::aver_generated::kernel::decode::term(g)?; let __field1 = false; let __field2 = { let __arg16 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg16) }?; let __field3 = { let __arg17 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ws)?; crate::proof_std::aver_generated::kernel::decode::ints(&__arg17) }?; let __field4 = crate::proof_std::aver_generated::kernel::decode::cuts(&cs)?; crate::proof_std::aver_generated::kernel::proof::Proof__PLinear(__field1, __field0, __field2, __field3, __field4) })) }, None => { Err(::aver_rt::str_lit!("malformed linear")) } }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed linear")),
                                        }
                                    }
                                } else {
                                    Err(::aver_rt::str_lit!("malformed linear"))
                                }
                            }
                        }
                        _ => Err(::aver_rt::str_lit!("malformed linear")),
                    },
                    None => Err(::aver_rt::str_lit!("malformed linear")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed linear")),
        }
    }
}

/// Each (cut INT (INT…)): a divisor and weights.
#[inline(always)]
pub fn cuts(
    cs @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Cut>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat4) => {
                                match &**__pat4 {
                                    "cut" => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(d) => {
            let d = d.clone();
            { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((ws, __pat7)) => { { let __list_subject = __pat7; if __list_subject.is_empty() { Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Cut { divisor: ({ let __s = &(d); __s.parse::<aver_rt::AverInt>().map_err(|_| format!("Cannot parse '{}' as Int", __s)) }).into_aver()?, weights: { let __arg12 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ws)?; crate::proof_std::aver_generated::kernel::decode::ints(&__arg12) }? }, crate::proof_std::aver_generated::kernel::decode::cuts(&rest)?)) } else { Err(::aver_rt::str_lit!("malformed cut")) } } }, None => { Err(::aver_rt::str_lit!("malformed cut")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed cut"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed cut")) } }
                                    }
                                    _ => Err(::aver_rt::str_lit!("malformed cut")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed cut")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed cut")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed cut")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Integers written as atoms.
#[inline(always)]
pub fn ints(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverIntList, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(a) => {
                    let a = a.clone();
                    Ok(aver_rt::AverIntList::prepend_owned(
                        ({
                            let __s = &(a);
                            __s.parse::<aver_rt::AverInt>()
                                .map_err(|_| format!("Cannot parse '{}' as Int", __s))
                        })
                        .into_aver()?,
                        crate::proof_std::aver_generated::kernel::decode::ints(&rest)?,
                    ))
                }
                _ => Err(::aver_rt::str_lit!("expected an integer")),
            },
            None => Ok(aver_rt::AverIntList::empty()),
        }
    }
}

/// (ring TERM TERM)
pub fn ringProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((r, __pat1)) => {
                        let __list_subject = __pat1;
                        if __list_subject.is_empty() {
                            Ok(
                                crate::proof_std::aver_generated::kernel::proof::Proof::PRing(
                                    crate::proof_std::aver_generated::kernel::proof::Proof__PRing(
                                        crate::proof_std::aver_generated::kernel::decode::term(l)?,
                                        crate::proof_std::aver_generated::kernel::decode::term(r)?,
                                    ),
                                ),
                            )
                        } else {
                            Err(::aver_rt::str_lit!("malformed ring"))
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed ring")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed ring")),
        }
    }
}

/// (listinduct TERM NAME TERM TERM [(carry NAME…)] PROOF (HEAD TAIL) (GENERAL…) ((IH (TERM…) (PROOF…))…) PROOF)
pub fn listInductProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((on, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((__pat1, __pat2)) => match __pat1 {
                        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
                            let v = v.clone();
                            {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((l, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((r, rest)) => {
                                                let __arg10 @ _ = crate::proof_std::aver_generated::kernel::decode::term(on)?;
                                                {
                                                    let __arg11 @ _ = crate::proof_std::aver_generated::kernel::decode::term(l)?;
                                                    {
                                                        let __arg12 @ _ = crate::proof_std::aver_generated::kernel::decode::term(r)?;
                                                        {
                                                            let __arg13 @ _ = crate::proof_std::aver_generated::kernel::decode::carried(rest)?;
                                                            crate::proof_std::aver_generated::kernel::decode::listInductWith(__arg10, v, __arg11, __arg12, &__arg13)
                                                        }
                                                    }
                                                }
                                            }
                                            None => {
                                                Err(::aver_rt::str_lit!("malformed listinduct"))
                                            }
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed listinduct")),
                                }
                            }
                        }
                        _ => Err(::aver_rt::str_lit!("malformed listinduct")),
                    },
                    None => Err(::aver_rt::str_lit!("malformed listinduct")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed listinduct")),
        }
    }
}

/// The list induction, once the carried names are split off its cases.
pub fn listInductWith(
    mut on @ _: crate::proof_std::aver_generated::kernel::term::Term,
    v @ _: AverStr,
    mut l @ _: crate::proof_std::aver_generated::kernel::term::Term,
    mut r @ _: crate::proof_std::aver_generated::kernel::term::Term,
    rest @ _: &(
        aver_rt::AverList<AverStr>,
        aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    ),
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let (ns, __pat0) = rest;
        {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((n, __pat1)) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(&__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat4) => {
                                let __list_subject = __pat4;
                                match aver_rt::list_uncons(__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
            let h = h.clone();
            { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((__pat7, __pat8)) => { match __pat7 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(t) => {
            let t = t.clone();
            { let __list_subject = __pat8; if __list_subject.is_empty() { { let __list_subject = __pat3; match aver_rt::list_uncons(&__list_subject) { Some((gs, __pat9)) => { { let __list_subject = __pat9; match aver_rt::list_uncons(&__list_subject) { Some((hs, __pat10)) => { { let __list_subject = __pat10; match aver_rt::list_uncons(&__list_subject) { Some((c, __pat11)) => { { let __list_subject = __pat11; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PListInduct(crate::proof_std::aver_generated::kernel::proof::Proof__PListInduct(crate::proof_std::aver_generated::kernel::term::Term::TParts(crate::proof_std::aver_generated::kernel::term::Term__TParts(aver_rt::AverList::from_array([on, crate::proof_std::aver_generated::kernel::term::Term::TVar(crate::proof_std::aver_generated::kernel::term::Term__TVar(v))]))), l, r, ns.clone(), crate::proof_std::aver_generated::kernel::decode::proof(n)?, h, t, { let __arg24 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg24) }?, { let __arg25 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::ihAts(&__arg25) }?, crate::proof_std::aver_generated::kernel::decode::proof(c)?))) } else { Err(::aver_rt::str_lit!("malformed listinduct")) } } }, None => { Err(::aver_rt::str_lit!("malformed listinduct")) } } } }, None => { Err(::aver_rt::str_lit!("malformed listinduct")) } } } }, None => { Err(::aver_rt::str_lit!("malformed listinduct")) } } } } else { Err(::aver_rt::str_lit!("malformed listinduct")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed listinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed listinduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed listinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed listinduct")) } }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed listinduct")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed listinduct")),
                    }
                }
                None => Err(::aver_rt::str_lit!("malformed listinduct")),
            }
        }
    }
}

/// (leninduct NAME TERM TERM [(carry NAME…)] (GENERAL…) (BOUND HYP LAW) PROOF)
pub fn lenInductProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat12, __pat13)) => match __pat12 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
                    let v = v.clone();
                    {
                        let __list_subject = __pat13;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((l, __pat14)) => {
                                let __list_subject = __pat14;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((r, rest)) => {
                                        let (ns, __pat0) = crate::proof_std::aver_generated::kernel::decode::carried(rest)?;
                                        {
                                            let __list_subject = __pat0;
                                            match aver_rt::list_uncons(&__list_subject) {
                                                Some((gs, __pat1)) => {
                                                    let __list_subject = __pat1;
                                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat2, __pat3)) => { match __pat2 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat4) => {
            { let __list_subject = __pat4; match aver_rt::list_uncons(__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((__pat7, __pat8)) => { match __pat7 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(hn) => {
            let hn = hn.clone();
            { let __list_subject = __pat8; match aver_rt::list_uncons(&__list_subject) { Some((__pat9, __pat10)) => { match __pat9 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(ih) => {
            let ih = ih.clone();
            { let __list_subject = __pat10; if __list_subject.is_empty() { { let __list_subject = __pat3; match aver_rt::list_uncons(&__list_subject) { Some((c, __pat11)) => { { let __list_subject = __pat11; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PLenInduct(crate::proof_std::aver_generated::kernel::proof::Proof__PLenInduct(v, crate::proof_std::aver_generated::kernel::decode::term(l)?, crate::proof_std::aver_generated::kernel::decode::term(r)?, ns, { let __arg26 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg26) }?, n, hn, ih, crate::proof_std::aver_generated::kernel::decode::proof(c)?))) } else { Err(::aver_rt::str_lit!("malformed leninduct")) } } }, None => { Err(::aver_rt::str_lit!("malformed leninduct")) } } } } else { Err(::aver_rt::str_lit!("malformed leninduct")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed leninduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed leninduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed leninduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed leninduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed leninduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed leninduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed leninduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed leninduct")) } }
                                                }
                                                None => {
                                                    Err(::aver_rt::str_lit!("malformed leninduct"))
                                                }
                                            }
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed leninduct")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed leninduct")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed leninduct")),
            },
            None => Err(::aver_rt::str_lit!("malformed leninduct")),
        }
    }
}

/// (listcases NAME TERM TERM PROOF (HEAD TAIL) PROOF)
pub fn listCasesProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
                    let v = v.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((l, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((r, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((n, __pat4)) => {
                                                let __list_subject = __pat4;
                                                match aver_rt::list_uncons(&__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat7) => {
            { let __list_subject = __pat7; match aver_rt::list_uncons(__list_subject) { Some((__pat8, __pat9)) => { match __pat8 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
            let h = h.clone();
            { let __list_subject = __pat9; match aver_rt::list_uncons(&__list_subject) { Some((__pat10, __pat11)) => { match __pat10 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(t) => {
            let t = t.clone();
            { let __list_subject = __pat11; if __list_subject.is_empty() { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((c, __pat12)) => { { let __list_subject = __pat12; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PListCases(crate::proof_std::aver_generated::kernel::proof::Proof__PListCases(v, crate::proof_std::aver_generated::kernel::decode::term(l)?, crate::proof_std::aver_generated::kernel::decode::term(r)?, crate::proof_std::aver_generated::kernel::decode::proof(n)?, h, t, crate::proof_std::aver_generated::kernel::decode::proof(c)?))) } else { Err(::aver_rt::str_lit!("malformed listcases")) } } }, None => { Err(::aver_rt::str_lit!("malformed listcases")) } } } } else { Err(::aver_rt::str_lit!("malformed listcases")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed listcases"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed listcases")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed listcases"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed listcases")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed listcases"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed listcases")) } }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed listcases")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed listcases")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed listcases")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed listcases")),
            },
            None => Err(::aver_rt::str_lit!("malformed listcases")),
        }
    }
}

/// (IH (TERM…) (PROOF…))…: a hypothesis, the values of the generalised givens, the proofs of the carried hypotheses there.
#[inline(always)]
pub fn ihAts(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::IhAt>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                                let h = h.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((at, __pat4)) => {
                                            let __list_subject = __pat4;
                                            match aver_rt::list_uncons(&__list_subject) {
                                                Some((ps, __pat5)) => {
                                                    let __list_subject = __pat5;
                                                    if __list_subject.is_empty() {
                                                        Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::IhAt { name: h, at: crate::proof_std::aver_generated::kernel::decode::termList(at)?, carry: { let __arg11 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ps)?; crate::proof_std::aver_generated::kernel::decode::proofs(&__arg11) }? }, crate::proof_std::aver_generated::kernel::decode::ihAts(&rest)?))
                                                    } else {
                                                        Err(::aver_rt::str_lit!(
                                                            "malformed induction hypothesis"
                                                        ))
                                                    }
                                                }
                                                None => Err(::aver_rt::str_lit!(
                                                    "malformed induction hypothesis"
                                                )),
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!(
                                            "malformed induction hypothesis"
                                        )),
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed induction hypothesis")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed induction hypothesis")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed induction hypothesis")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (induct FN (TERM…) TERM TERM [(carry NAME…)] (case (NAME…) (IH…) PROOF)…)
pub fn inductProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(f) => {
                    let f = f.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((xs, __pat2)) => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((l, __pat3)) => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((r, rest)) => {
                                                let __arg10 @ _ = crate::proof_std::aver_generated::kernel::decode::termList(xs)?;
                                                {
                                                    let __arg11 @ _ = crate::proof_std::aver_generated::kernel::decode::term(l)?;
                                                    {
                                                        let __arg12 @ _ = crate::proof_std::aver_generated::kernel::decode::term(r)?;
                                                        {
                                                            let __arg13 @ _ = crate::proof_std::aver_generated::kernel::decode::carried(rest)?;
                                                            crate::proof_std::aver_generated::kernel::decode::inductWith(f, __arg10, __arg11, __arg12, &__arg13)
                                                        }
                                                    }
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed induct")),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed induct")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed induct")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed induct")),
            },
            None => Err(::aver_rt::str_lit!("malformed induct")),
        }
    }
}

/// The induction step, once the carried names are split off its cases.
pub fn inductWith(
    f @ _: AverStr,
    mut xs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>,
    mut l @ _: crate::proof_std::aver_generated::kernel::term::Term,
    mut r @ _: crate::proof_std::aver_generated::kernel::term::Term,
    rest @ _: &(
        aver_rt::AverList<AverStr>,
        aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    ),
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let (ns, cs) = rest;
        Ok(
            crate::proof_std::aver_generated::kernel::proof::Proof::PInduct(
                crate::proof_std::aver_generated::kernel::proof::Proof__PInduct(
                    f,
                    xs,
                    l,
                    r,
                    ns.clone(),
                    crate::proof_std::aver_generated::kernel::decode::cases(cs)?,
                ),
            ),
        )
    }
}

/// The names after carry, when the first form is (carry NAME…), and the forms after it.
#[inline(always)]
pub fn carried(
    mut ss @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<
    (
        aver_rt::AverList<AverStr>,
        aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    ),
    AverStr,
> {
    crate::proof_std::cancel_checkpoint();
    aver_list_match!(ss.clone(), [] => Ok((aver_rt::AverList::empty(), aver_rt::AverList::empty())), [s, rest] => { match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            { let __list_subject = __pat0; match aver_rt::list_uncons(&__list_subject) { Some((__pat1, ns)) => { match __pat1 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat2) => {
            match &**__pat2 {
        "carry" => {
            Ok((crate::proof_std::aver_generated::kernel::decode::atoms(&ns)?, rest))
        },
        _ => {
            Ok((aver_rt::AverList::empty(), ss))
        }
    }
        },
        _ => {
            Ok((aver_rt::AverList::empty(), ss))
        }
    } }, None => { Ok((aver_rt::AverList::empty(), ss)) } } }
        },
        _ => {
            Ok((aver_rt::AverList::empty(), ss))
        }
    } })
}

/// (case (NAME…) (IH…) ((K IH (TERM…) (PROOF…))…) PROOF)…, each IH a NAME or (NAME PROOF…) with the proofs of the carried hypotheses; each (K …) a hypothesis at the part recursive call K recurses on and other values of the varied givens.
#[inline]
pub fn cases(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Case>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat4) => {
                                match &**__pat4 {
                                    "case" => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((bs, __pat5)) => {
                                                let __list_subject = __pat5;
                                                match aver_rt::list_uncons(&__list_subject) {
                                                    Some((hs, __pat6)) => {
                                                        let __list_subject = __pat6;
                                                        match aver_rt::list_uncons(&__list_subject)
                                                        {
                                                            Some((ms, __pat7)) => {
                                                                let __list_subject = __pat7;
                                                                match aver_rt::list_uncons(
                                                                    &__list_subject,
                                                                ) {
                                                                    Some((p, __pat8)) => {
                                                                        let __list_subject = __pat8;
                                                                        if __list_subject.is_empty()
                                                                        {
                                                                            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Case { binders: { let __arg15 @ _ = crate::proof_std::aver_generated::kernel::decode::items(bs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg15) }?, ihs: { let __arg16 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::ihNames(&__arg16) }?, carry: { let __arg17 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::ihCarry(&__arg17) }?, more: { let __arg18 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ms)?; crate::proof_std::aver_generated::kernel::decode::mores(&__arg18) }?, proof: crate::proof_std::aver_generated::kernel::decode::proof(p)? }, crate::proof_std::aver_generated::kernel::decode::cases(&rest)?))
                                                                        } else {
                                                                            Err(
                                                                                ::aver_rt::str_lit!(
                                                                                    "malformed case"
                                                                                ),
                                                                            )
                                                                        }
                                                                    }
                                                                    None => {
                                                                        Err(::aver_rt::str_lit!(
                                                                            "malformed case"
                                                                        ))
                                                                    }
                                                                }
                                                            }
                                                            None => Err(::aver_rt::str_lit!(
                                                                "malformed case"
                                                            )),
                                                        }
                                                    }
                                                    None => {
                                                        Err(::aver_rt::str_lit!("malformed case"))
                                                    }
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed case")),
                                        }
                                    }
                                    _ => Err(::aver_rt::str_lit!("malformed case")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed case")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed case")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed case")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (K IH (TERM…) (PROOF…))…
#[inline(always)]
pub fn mores(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::More>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(k) => {
                                let k = k.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
            let h = h.clone();
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((at, __pat6)) => { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((ps, __pat7)) => { { let __list_subject = __pat7; if __list_subject.is_empty() { match ({ let __s = &(k); __s.parse::<aver_rt::AverInt>().map_err(|_| format!("Cannot parse '{}' as Int", __s)) }).into_aver() { Ok(n @ _) => { Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::More { call: n, ih: crate::proof_std::aver_generated::kernel::proof::IhAt { name: h, at: crate::proof_std::aver_generated::kernel::decode::termList(at)?, carry: { let __arg15 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ps)?; crate::proof_std::aver_generated::kernel::decode::proofs(&__arg15) }? } }, crate::proof_std::aver_generated::kernel::decode::mores(&rest)?)) }, Err(_) => { Err(::aver_rt::str_lit!("malformed hypothesis")) } } } else { Err(::aver_rt::str_lit!("malformed hypothesis")) } } }, None => { Err(::aver_rt::str_lit!("malformed hypothesis")) } } } }, None => { Err(::aver_rt::str_lit!("malformed hypothesis")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed hypothesis"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed hypothesis")) } }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed hypothesis")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// The name of each induction hypothesis.
#[inline(always)]
pub fn ihNames(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<AverStr>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::ihName(s)?,
                crate::proof_std::aver_generated::kernel::decode::ihNames(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// NAME or (NAME PROOF…).
pub fn ihName(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<AverStr, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            Ok(n)
        }
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, ps)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                        let n = n.clone();
                        Ok(n)
                    }
                    _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
                },
                None => Err(::aver_rt::str_lit!("malformed hypothesis")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
    }
}

/// The proofs of the carried hypotheses for each induction hypothesis.
#[inline(always)]
pub fn ihCarry(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<
    aver_rt::AverList<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Proof>>,
    AverStr,
> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::ihProofs(s)?,
                crate::proof_std::aver_generated::kernel::decode::ihCarry(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// None for a bare NAME; the proofs after the name otherwise.
pub fn ihProofs(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Proof>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            Ok(aver_rt::AverList::empty())
        }
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, ps)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                        let n = n.clone();
                        crate::proof_std::aver_generated::kernel::decode::proofs(&ps)
                    }
                    _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
                },
                None => Err(::aver_rt::str_lit!("malformed hypothesis")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed hypothesis")),
    }
}

/// (absurd PROOF TERM TERM)
pub fn absurdProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((p, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((l, __pat1)) => {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((r, __pat2)) => {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PAbsurd(crate::proof_std::aver_generated::kernel::proof::Proof__PAbsurd(crate::proof_std::aver_generated::kernel::decode::proof(p)?, crate::proof_std::aver_generated::kernel::decode::term(l)?, crate::proof_std::aver_generated::kernel::decode::term(r)?)))
                                } else {
                                    Err(::aver_rt::str_lit!("malformed absurd"))
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed absurd")),
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed absurd")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed absurd")),
        }
    }
}

/// A type: int, bool, str, float, unit, (list T), (option T), (result T E), (map K V), (vector T), (tuple T…), (named NAME), a type variable (var NAME) or (var NAME eq) whose == is equality (in the givens of a law only), or _: a type the data cannot state, read as one unknown type (shown as ?) that fits only itself.
pub fn typ(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
    vars @ _: bool,
) -> Result<crate::proof_std::aver_generated::kernel::term::Ty, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat0) => {
            let __dispatch_subject = &**__pat0;
            if &*__dispatch_subject == "int" {
                Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyInt)
            } else {
                if &*__dispatch_subject == "bool" {
                    Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyBool)
                } else {
                    if &*__dispatch_subject == "str" {
                        Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyStr)
                    } else {
                        if &*__dispatch_subject == "float" {
                            Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyFloat)
                        } else {
                            if &*__dispatch_subject == "unit" {
                                Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyUnit)
                            } else {
                                if &*__dispatch_subject == "_" {
                                    Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyRigid(
                                        crate::proof_std::aver_generated::kernel::term::Ty__TyRigid(
                                            ::aver_rt::str_lit!(""),
                                            false,
                                        ),
                                    ))
                                } else {
                                    Err(::aver_rt::str_lit!("malformed type"))
                                }
                            }
                        }
                    }
                }
            }
        }
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
            let __list_subject = __pat1;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat2, ts)) => match __pat2 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        let __dispatch_subject = &**__pat3;
                        if &*__dispatch_subject == "var" {
                            {
                                let __list_subject = ts;
                                match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            aver_list_match!(__pat5, [] => crate::proof_std::aver_generated::kernel::decode::typeVar(n, false, vars), [__pat6, __pat7] => { match __pat6 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat8) => {
            match &*__pat8 {
        "eq" => {
            { let __list_subject = __pat7; if __list_subject.is_empty() { crate::proof_std::aver_generated::kernel::decode::typeVar(n, true, vars) } else { Err(::aver_rt::str_lit!("malformed type")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed type"))
        }
    }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed type"))
        }
    } })
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed type"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed type")) } }
                            }
                        } else {
                            if &*__dispatch_subject == "list" {
                                {
                                    let __list_subject = ts;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((t, __pat9)) => {
                                            let __list_subject = __pat9;
                                            if __list_subject.is_empty() {
                                                Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyList(crate::proof_std::aver_generated::kernel::term::Ty__TyList(crate::proof_std::aver_generated::kernel::decode::typ(t, vars)?)))
                                            } else {
                                                Err(::aver_rt::str_lit!("malformed type"))
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed type")),
                                    }
                                }
                            } else {
                                if &*__dispatch_subject == "option" {
                                    {
                                        let __list_subject = ts;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((t, __pat10)) => {
                                                let __list_subject = __pat10;
                                                if __list_subject.is_empty() {
                                                    Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyOption(crate::proof_std::aver_generated::kernel::term::Ty__TyOption(crate::proof_std::aver_generated::kernel::decode::typ(t, vars)?)))
                                                } else {
                                                    Err(::aver_rt::str_lit!("malformed type"))
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!("malformed type")),
                                        }
                                    }
                                } else {
                                    if &*__dispatch_subject == "vector" {
                                        {
                                            let __list_subject = ts;
                                            match aver_rt::list_uncons(&__list_subject) {
                                                Some((t, __pat11)) => {
                                                    let __list_subject = __pat11;
                                                    if __list_subject.is_empty() {
                                                        Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyVector(crate::proof_std::aver_generated::kernel::term::Ty__TyVector(crate::proof_std::aver_generated::kernel::decode::typ(t, vars)?)))
                                                    } else {
                                                        Err(::aver_rt::str_lit!("malformed type"))
                                                    }
                                                }
                                                None => Err(::aver_rt::str_lit!("malformed type")),
                                            }
                                        }
                                    } else {
                                        if &*__dispatch_subject == "result" {
                                            {
                                                let __list_subject = ts;
                                                match aver_rt::list_uncons(&__list_subject) {
                                                    Some((t, __pat12)) => {
                                                        let __list_subject = __pat12;
                                                        match aver_rt::list_uncons(&__list_subject)
                                                        {
                                                            Some((e, __pat13)) => {
                                                                let __list_subject = __pat13;
                                                                if __list_subject.is_empty() {
                                                                    Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyResult(crate::proof_std::aver_generated::kernel::term::Ty__TyResult(crate::proof_std::aver_generated::kernel::decode::typ(t, vars)?, crate::proof_std::aver_generated::kernel::decode::typ(e, vars)?)))
                                                                } else {
                                                                    Err(::aver_rt::str_lit!(
                                                                        "malformed type"
                                                                    ))
                                                                }
                                                            }
                                                            None => Err(::aver_rt::str_lit!(
                                                                "malformed type"
                                                            )),
                                                        }
                                                    }
                                                    None => {
                                                        Err(::aver_rt::str_lit!("malformed type"))
                                                    }
                                                }
                                            }
                                        } else {
                                            if &*__dispatch_subject == "map" {
                                                {
                                                    let __list_subject = ts;
                                                    match aver_rt::list_uncons(&__list_subject) {
                                                        Some((k, __pat14)) => {
                                                            let __list_subject = __pat14;
                                                            match aver_rt::list_uncons(
                                                                &__list_subject,
                                                            ) {
                                                                Some((v, __pat15)) => {
                                                                    let __list_subject = __pat15;
                                                                    if __list_subject.is_empty() {
                                                                        Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyMap(crate::proof_std::aver_generated::kernel::term::Ty__TyMap(crate::proof_std::aver_generated::kernel::decode::typ(k, vars)?, crate::proof_std::aver_generated::kernel::decode::typ(v, vars)?)))
                                                                    } else {
                                                                        Err(::aver_rt::str_lit!(
                                                                            "malformed type"
                                                                        ))
                                                                    }
                                                                }
                                                                None => Err(::aver_rt::str_lit!(
                                                                    "malformed type"
                                                                )),
                                                            }
                                                        }
                                                        None => Err(::aver_rt::str_lit!(
                                                            "malformed type"
                                                        )),
                                                    }
                                                }
                                            } else {
                                                if &*__dispatch_subject == "tuple" {
                                                    Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyTuple(crate::proof_std::aver_generated::kernel::term::Ty__TyTuple(crate::proof_std::aver_generated::kernel::decode::tys(&ts, vars)?)))
                                                } else {
                                                    if &*__dispatch_subject == "named" {
                                                        {
                                                            let __list_subject = ts;
                                                            match aver_rt::list_uncons(&__list_subject) { Some((__pat16, __pat17)) => { match __pat16 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat17; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyNamed(crate::proof_std::aver_generated::kernel::term::Ty__TyNamed(n))) } else { Err(::aver_rt::str_lit!("malformed type")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed type"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed type")) } }
                                                        }
                                                    } else {
                                                        Err(::aver_rt::str_lit!("malformed type"))
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed type")),
                },
                None => Err(::aver_rt::str_lit!("malformed type")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed type")),
    }
}

/// A type variable, where one may stand: in the givens of a law, never in a definition, a signature or a declared type.
#[inline(always)]
pub fn typeVar(
    n @ _: AverStr,
    eq @ _: bool,
    vars @ _: bool,
) -> Result<crate::proof_std::aver_generated::kernel::term::Ty, AverStr> {
    crate::proof_std::cancel_checkpoint();
    if vars {
        Ok(crate::proof_std::aver_generated::kernel::term::Ty::TyVar(
            crate::proof_std::aver_generated::kernel::term::Ty__TyVar(n, eq),
        ))
    } else {
        Err(::aver_rt::str_lit!(
            "a type variable outside a law's givens"
        ))
    }
}

/// Several types.
#[inline(always)]
pub fn tys(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    vars @ _: bool,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Ty>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::typ(s, vars)?,
                crate::proof_std::aver_generated::kernel::decode::tys(&rest, vars)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (NAME TYPE)…: names with their types.
#[inline(always)]
pub fn typedVars(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
    vars @ _: bool,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::TypedVar>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                                let n = n.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((t, __pat4)) => {
                                            let __list_subject = __pat4;
                                            if __list_subject.is_empty() {
                                                Ok(aver_rt::AverList::prepend_owned({ let __arg10 @ _ = crate::proof_std::aver_generated::kernel::decode::typ(t, vars)?; crate::proof_std::aver_generated::kernel::term::typed(n, __arg10) }, crate::proof_std::aver_generated::kernel::decode::typedVars(&rest, vars)?))
                                            } else {
                                                Err(::aver_rt::str_lit!("malformed typed name"))
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed typed name")),
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed typed name")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed typed name")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed typed name")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (none) or a term.
pub fn premise(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "none" => {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    Ok(aver_rt::AverList::empty())
                                } else {
                                    Ok(aver_rt::AverList::prepend_owned(
                                        crate::proof_std::aver_generated::kernel::decode::term(s)?,
                                        aver_rt::AverList::empty(),
                                    ))
                                }
                            }
                            _ => Ok(aver_rt::AverList::prepend_owned(
                                crate::proof_std::aver_generated::kernel::decode::term(s)?,
                                aver_rt::AverList::empty(),
                            )),
                        }
                    }
                    _ => Ok(aver_rt::AverList::prepend_owned(
                        crate::proof_std::aver_generated::kernel::decode::term(s)?,
                        aver_rt::AverList::empty(),
                    )),
                },
                None => Ok(aver_rt::AverList::prepend_owned(
                    crate::proof_std::aver_generated::kernel::decode::term(s)?,
                    aver_rt::AverList::empty(),
                )),
            }
        }
        _ => Ok(aver_rt::AverList::prepend_owned(
            crate::proof_std::aver_generated::kernel::decode::term(s)?,
            aver_rt::AverList::empty(),
        )),
    }
}

/// (law KEY (plain|(ends FUNCTION)) ((NAME TYPE)…) PREMISE TERM TERM), or the same headed obligation or fact.
pub fn law(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
    head @ _: AverStr,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Law, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(h) => {
                        let __list_subject = __pat2;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((__pat3, __pat4)) => match __pat3 {
                                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(k) => {
                                    let k = k.clone();
                                    {
                                        let __list_subject = __pat4;
                                        match aver_rt::list_uncons_cloned(&__list_subject) {
                                            Some((e, __pat5)) => {
                                                let __list_subject = __pat5;
                                                match aver_rt::list_uncons(&__list_subject) {
                                                    Some((gs, __pat6)) => {
                                                        let __list_subject = __pat6;
                                                        match aver_rt::list_uncons(&__list_subject)
                                                        {
                                                            Some((p, __pat7)) => {
                                                                let __list_subject = __pat7;
                                                                match aver_rt::list_uncons(
                                                                    &__list_subject,
                                                                ) {
                                                                    Some((l, __pat8)) => {
                                                                        let __list_subject = __pat8;
                                                                        match aver_rt::list_uncons(&__list_subject) { Some((r, __pat9)) => { { let __list_subject = __pat9; if __list_subject.is_empty() { { let __arg20 @ _ = (h == &(head)); { let __arg21 @ _ = { let __arg19 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::typedVars(&__arg19, true) }?; { let __arg22 @ _ = crate::proof_std::aver_generated::kernel::decode::premise(p)?; { let __arg23 @ _ = crate::proof_std::aver_generated::kernel::decode::term(l)?; { let __arg24 @ _ = crate::proof_std::aver_generated::kernel::decode::term(r)?; crate::proof_std::aver_generated::kernel::decode::lawOf(__arg20, k, __arg21, __arg22, __arg23, __arg24) } } } } } } else { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(26usize); __b.push_str(&::aver_rt::str_lit!("malformed ")); __b }; __b.push_display(&(head)); __b })) } } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(26usize); __b.push_str(&::aver_rt::str_lit!("malformed ")); __b }; __b.push_display(&(head)); __b })) } }
                                                                    }
                                                                    None => Err(
                                                                        aver_rt::AverStr::from({
                                                                            let mut __b = {
                                                                                let mut __b = aver_rt::Buffer::with_capacity(26usize);
                                                                                __b.push_str(&::aver_rt::str_lit!("malformed "));
                                                                                __b
                                                                            };
                                                                            __b.push_display(
                                                                                &(head),
                                                                            );
                                                                            __b
                                                                        }),
                                                                    ),
                                                                }
                                                            }
                                                            None => Err(aver_rt::AverStr::from({
                                                                let mut __b = {
                                                                    let mut __b = aver_rt::Buffer::with_capacity(26usize);
                                                                    __b.push_str(
                                                                        &::aver_rt::str_lit!(
                                                                            "malformed "
                                                                        ),
                                                                    );
                                                                    __b
                                                                };
                                                                __b.push_display(&(head));
                                                                __b
                                                            })),
                                                        }
                                                    }
                                                    None => Err(aver_rt::AverStr::from({
                                                        let mut __b = {
                                                            let mut __b =
                                                                aver_rt::Buffer::with_capacity(
                                                                    26usize,
                                                                );
                                                            __b.push_str(&::aver_rt::str_lit!(
                                                                "malformed "
                                                            ));
                                                            __b
                                                        };
                                                        __b.push_display(&(head));
                                                        __b
                                                    })),
                                                }
                                            }
                                            None => Err(aver_rt::AverStr::from({
                                                let mut __b = {
                                                    let mut __b =
                                                        aver_rt::Buffer::with_capacity(26usize);
                                                    __b.push_str(&::aver_rt::str_lit!(
                                                        "malformed "
                                                    ));
                                                    __b
                                                };
                                                __b.push_display(&(head));
                                                __b
                                            })),
                                        }
                                    }
                                }
                                _ => Err(aver_rt::AverStr::from({
                                    let mut __b = {
                                        let mut __b = aver_rt::Buffer::with_capacity(26usize);
                                        __b.push_str(&::aver_rt::str_lit!("malformed "));
                                        __b
                                    };
                                    __b.push_display(&(head));
                                    __b
                                })),
                            },
                            None => Err(aver_rt::AverStr::from({
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(26usize);
                                    __b.push_str(&::aver_rt::str_lit!("malformed "));
                                    __b
                                };
                                __b.push_display(&(head));
                                __b
                            })),
                        }
                    }
                    _ => Err(aver_rt::AverStr::from({
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(26usize);
                            __b.push_str(&::aver_rt::str_lit!("malformed "));
                            __b
                        };
                        __b.push_display(&(head));
                        __b
                    })),
                },
                None => Err(aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = aver_rt::Buffer::with_capacity(26usize);
                        __b.push_str(&::aver_rt::str_lit!("malformed "));
                        __b
                    };
                    __b.push_display(&(head));
                    __b
                })),
            }
        }
        _ => Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(26usize);
                __b.push_str(&::aver_rt::str_lit!("malformed "));
                __b
            };
            __b.push_display(&(head));
            __b
        })),
    }
}

pub fn ending(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<AverStr, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        let __dispatch_subject = &**__pat3;
                        if &*__dispatch_subject == "plain" {
                            {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    Ok(::aver_rt::str_lit!(""))
                                } else {
                                    Err(::aver_rt::str_lit!("malformed termination marker"))
                                }
                            }
                        } else {
                            if &*__dispatch_subject == "ends" {
                                {
                                    let __list_subject = __pat2;
                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(f) => {
            let f = f.clone();
            { let __list_subject = __pat5; if __list_subject.is_empty() { Ok(f) } else { Err(::aver_rt::str_lit!("malformed termination marker")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed termination marker"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed termination marker")) } }
                                }
                            } else {
                                Err(::aver_rt::str_lit!("malformed termination marker"))
                            }
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed termination marker")),
                },
                None => Err(::aver_rt::str_lit!("malformed termination marker")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed termination marker")),
    }
}

/// The function a law or obligation says ends, or empty for a plain one.
pub fn marked(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<AverStr, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons_cloned(__list_subject) {
                Some((_, __pat1)) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons_cloned(&__list_subject) {
                        Some((_, __pat2)) => {
                            let __list_subject = __pat2;
                            match aver_rt::list_uncons(&__list_subject) {
                                Some((e, rest)) => {
                                    crate::proof_std::aver_generated::kernel::decode::ending(e)
                                }
                                None => Err(::aver_rt::str_lit!("malformed termination marker")),
                            }
                        }
                        None => Err(::aver_rt::str_lit!("malformed termination marker")),
                    }
                }
                None => Err(::aver_rt::str_lit!("malformed termination marker")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed termination marker")),
    }
}

/// A builtin fact is proved on its own, against no contract: it may not say that a function ends.
pub fn unmarked(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<(), AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __subject = crate::proof_std::aver_generated::kernel::decode::ending(s)?;
        match &*__subject {
            "" => Ok(()),
            _ => {
                let f = __subject;
                Err(aver_rt::AverStr::from({
                    let mut __b = {
                        let mut __b = {
                            let mut __b = aver_rt::Buffer::with_capacity(44usize);
                            __b.push_str(&::aver_rt::str_lit!("a fact cannot say that "));
                            __b
                        };
                        __b.push_display(&(f));
                        __b
                    };
                    __b.push_str(&::aver_rt::str_lit!(" ends"));
                    __b
                }))
            }
        }
    }
}

/// A law once its head was checked.
#[inline(always)]
pub fn lawOf(
    expected @ _: bool,
    k @ _: AverStr,
    mut gs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::TypedVar>,
    mut p @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::term::Term>,
    mut l @ _: crate::proof_std::aver_generated::kernel::term::Term,
    mut r @ _: crate::proof_std::aver_generated::kernel::term::Term,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Law, AverStr> {
    crate::proof_std::cancel_checkpoint();
    if expected {
        Ok(crate::proof_std::aver_generated::kernel::proof::Law {
            key: k,
            givens: gs,
            premise: p,
            lhs: l,
            rhs: r,
        })
    } else {
        Err(aver_rt::AverStr::from({
            let mut __b = {
                let mut __b = aver_rt::Buffer::with_capacity(36usize);
                __b.push_str(&::aver_rt::str_lit!("unexpected head for "));
                __b
            };
            __b.push_display(&(k));
            __b
        }))
    }
}

/// Cited laws, and cited builtin facts with their proofs.
#[inline(always)]
pub fn laws(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<Cited, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => {
                let __arg3 @ _ = crate::proof_std::aver_generated::kernel::decode::laws(&rest)?;
                crate::proof_std::aver_generated::kernel::decode::withCited(s, __arg3)
            }
            None => Ok(crate::proof_std::aver_generated::kernel::decode::Cited {
                endings: aver_rt::AverList::empty(),
                laws: aver_rt::AverList::empty(),
                facts: aver_rt::AverList::empty(),
            }),
        }
    }
}

/// One cited law or fact in front of the rest; (fact KEY ((NAME TYPE)…) PREMISE TERM TERM PROOF).
pub fn withCited(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
    mut rest @ _: Cited,
) -> Result<Cited, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => {
                    match __pat1 {
                        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                            match &**__pat3 {
                                "fact" => {
                                    let __list_subject = __pat2;
                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(k) => {
            let k = k.clone();
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((e, __pat6)) => { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((gs, __pat7)) => { { let __list_subject = __pat7; match aver_rt::list_uncons(&__list_subject) { Some((w, __pat8)) => { { let __list_subject = __pat8; match aver_rt::list_uncons(&__list_subject) { Some((l, __pat9)) => { { let __list_subject = __pat9; match aver_rt::list_uncons(&__list_subject) { Some((r, __pat10)) => { { let __list_subject = __pat10; match aver_rt::list_uncons(&__list_subject) { Some((p, __pat11)) => { { let __list_subject = __pat11; if __list_subject.is_empty() { { let _ = crate::proof_std::aver_generated::kernel::decode::unmarked(e)?; Ok(crate::proof_std::aver_generated::kernel::decode::Cited { endings: rest.endings, laws: rest.laws, facts: aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Fact { law: crate::proof_std::aver_generated::kernel::proof::Law { key: k, givens: { let __arg21 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::typedVars(&__arg21, true) }?, premise: crate::proof_std::aver_generated::kernel::decode::premise(w)?, lhs: crate::proof_std::aver_generated::kernel::decode::term(l)?, rhs: crate::proof_std::aver_generated::kernel::decode::term(r)? }, proof: crate::proof_std::aver_generated::kernel::decode::proof(p)? }, rest.facts) }) } } else { { let __arg22 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg23 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg22, __arg23, rest) } } } } }, None => { { let __arg24 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg25 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg24, __arg25, rest) } } } } } }, None => { { let __arg26 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg27 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg26, __arg27, rest) } } } } } }, None => { { let __arg28 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg29 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg28, __arg29, rest) } } } } } }, None => { { let __arg30 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg31 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg30, __arg31, rest) } } } } } }, None => { { let __arg32 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg33 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg32, __arg33, rest) } } } } } }, None => { { let __arg34 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg35 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg34, __arg35, rest) } } } } }
        },
        _ => {
            { let __arg36 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg37 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg36, __arg37, rest) } }
        }
    } }, None => { { let __arg38 @ _ = crate::proof_std::aver_generated::kernel::decode::law(s, ::aver_rt::str_lit!("law"))?; { let __arg39 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?; crate::proof_std::aver_generated::kernel::decode::withLaw(__arg38, __arg39, rest) } } } }
                                }
                                _ => {
                                    let __arg40 @ _ =
                                        crate::proof_std::aver_generated::kernel::decode::law(
                                            s,
                                            ::aver_rt::str_lit!("law"),
                                        )?;
                                    {
                                        let __arg41 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?;
                                        crate::proof_std::aver_generated::kernel::decode::withLaw(
                                            __arg40, __arg41, rest,
                                        )
                                    }
                                }
                            }
                        }
                        _ => {
                            let __arg42 @ _ =
                                crate::proof_std::aver_generated::kernel::decode::law(
                                    s,
                                    ::aver_rt::str_lit!("law"),
                                )?;
                            {
                                let __arg43 @ _ =
                                    crate::proof_std::aver_generated::kernel::decode::marked(s)?;
                                crate::proof_std::aver_generated::kernel::decode::withLaw(
                                    __arg42, __arg43, rest,
                                )
                            }
                        }
                    }
                }
                None => {
                    let __arg44 @ _ = crate::proof_std::aver_generated::kernel::decode::law(
                        s,
                        ::aver_rt::str_lit!("law"),
                    )?;
                    {
                        let __arg45 @ _ =
                            crate::proof_std::aver_generated::kernel::decode::marked(s)?;
                        crate::proof_std::aver_generated::kernel::decode::withLaw(
                            __arg44, __arg45, rest,
                        )
                    }
                }
            }
        }
        _ => {
            let __arg46 @ _ = crate::proof_std::aver_generated::kernel::decode::law(
                s,
                ::aver_rt::str_lit!("law"),
            )?;
            {
                let __arg47 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(s)?;
                crate::proof_std::aver_generated::kernel::decode::withLaw(__arg46, __arg47, rest)
            }
        }
    }
}

/// A cited law in front of the rest, listed with the function it says ends.
pub fn withLaw(
    mut l @ _: crate::proof_std::aver_generated::kernel::proof::Law,
    ends @ _: AverStr,
    mut rest @ _: Cited,
) -> Result<Cited, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __subject = ends;
        match &*__subject {
            "" => Ok(crate::proof_std::aver_generated::kernel::decode::Cited {
                laws: aver_rt::AverList::prepend_owned(l, rest.laws),
                ..rest
            }),
            _ => {
                let f = __subject;
                Ok(crate::proof_std::aver_generated::kernel::decode::Cited {
                    endings: aver_rt::AverList::prepend_owned(
                        crate::proof_std::aver_generated::kernel::proof::Ending {
                            f: f,
                            law: l.clone(),
                        },
                        rest.endings,
                    ),
                    laws: aver_rt::AverList::prepend_owned(l, rest.laws),
                    ..rest
                })
            }
        }
    }
}

/// (def NAME ((PARAM TYPE)…) TYPE ((NAME TERM)…) TERM): typed parameters, the result type, local bindings in order, the final expression.
pub fn def(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Def, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "def" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((ps, __pat6)) => { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((rt, __pat7)) => { { let __list_subject = __pat7; match aver_rt::list_uncons(&__list_subject) { Some((ls, __pat8)) => { { let __list_subject = __pat8; match aver_rt::list_uncons(&__list_subject) { Some((b, __pat9)) => { { let __list_subject = __pat9; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Def { name: n, params: { let __arg16 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ps)?; crate::proof_std::aver_generated::kernel::decode::typedVars(&__arg16, false) }?, ret: crate::proof_std::aver_generated::kernel::decode::typ(rt, false)?, lets: crate::proof_std::aver_generated::kernel::decode::bindings(ls)?, body: crate::proof_std::aver_generated::kernel::decode::term(b)? }) } else { Err(::aver_rt::str_lit!("malformed def")) } } }, None => { Err(::aver_rt::str_lit!("malformed def")) } } } }, None => { Err(::aver_rt::str_lit!("malformed def")) } } } }, None => { Err(::aver_rt::str_lit!("malformed def")) } } } }, None => { Err(::aver_rt::str_lit!("malformed def")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed def"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed def")) } }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed def")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed def")),
                },
                None => Err(::aver_rt::str_lit!("malformed def")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed def")),
    }
}

/// Definitions.
#[inline(always)]
pub fn defs(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Def>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::def(s)?,
                crate::proof_std::aver_generated::kernel::decode::defs(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (const NAME TYPE TERM)
pub fn constant(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Const, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "const" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((t, __pat6)) => { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((v, __pat7)) => { { let __list_subject = __pat7; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Const { name: n, ty: crate::proof_std::aver_generated::kernel::decode::typ(t, false)?, value: crate::proof_std::aver_generated::kernel::decode::term(v)? }) } else { Err(::aver_rt::str_lit!("malformed const")) } } }, None => { Err(::aver_rt::str_lit!("malformed const")) } } } }, None => { Err(::aver_rt::str_lit!("malformed const")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed const"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed const")) } }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed const")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed const")),
                },
                None => Err(::aver_rt::str_lit!("malformed const")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed const")),
    }
}

/// Module-level bindings.
#[inline(always)]
pub fn consts(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Const>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::constant(s)?,
                crate::proof_std::aver_generated::kernel::decode::consts(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (sum NAME (CTOR TYPE…)…)…: the sum types the program declares, each constructor in order with the types of its fields; `eq` after the name where == between two values of the type is equality.
#[inline]
pub fn sums(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Sum>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat4) => {
                                match &**__pat4 {
                                    "sum" => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat6.clone(); match aver_rt::list_uncons(&__list_subject) { Some((__pat7, __pat8)) => { match __pat7 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat9) => {
            match &**__pat9 {
        "eq" => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Sum { name: n, eq: true, variants: crate::proof_std::aver_generated::kernel::decode::variants(&__pat8)? }, crate::proof_std::aver_generated::kernel::decode::sums(&rest)?))
        },
        _ => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Sum { name: n, eq: false, variants: crate::proof_std::aver_generated::kernel::decode::variants(&__pat6)? }, crate::proof_std::aver_generated::kernel::decode::sums(&rest)?))
        }
    }
        },
        _ => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Sum { name: n, eq: false, variants: crate::proof_std::aver_generated::kernel::decode::variants(&__pat6)? }, crate::proof_std::aver_generated::kernel::decode::sums(&rest)?))
        }
    } }, None => { Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Sum { name: n, eq: false, variants: crate::proof_std::aver_generated::kernel::decode::variants(&__pat6)? }, crate::proof_std::aver_generated::kernel::decode::sums(&rest)?)) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed sum"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed sum")) } }
                                    }
                                    _ => Err(::aver_rt::str_lit!("malformed sum")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed sum")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed sum")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed sum")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (CTOR TYPE…)…
#[inline(always)]
pub fn variants(
    vs @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Variant>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = vs;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => {
                match __pat0 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(__list_subject) {
                            Some((__pat2, ts)) => match __pat2 {
                                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(c) => {
                                    let c = c.clone();
                                    Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Variant { name: c, fields: crate::proof_std::aver_generated::kernel::decode::tys(&ts, false)? }, crate::proof_std::aver_generated::kernel::decode::variants(&rest)?))
                                }
                                _ => Err(::aver_rt::str_lit!("malformed constructor of a sum")),
                            },
                            None => Err(::aver_rt::str_lit!("malformed constructor of a sum")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed constructor of a sum")),
                }
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (rec NAME (FIELD TYPE)…)…: the record types the program declares; `eq` after the name where == between two values of the type is equality.
#[inline]
pub fn recs(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Rec>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat4) => {
                                match &**__pat4 {
                                    "rec" => {
                                        let __list_subject = __pat3;
                                        match aver_rt::list_uncons(&__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat6.clone(); match aver_rt::list_uncons(&__list_subject) { Some((__pat7, __pat8)) => { match __pat7 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat9) => {
            match &**__pat9 {
        "eq" => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Rec { name: n, eq: true, fields: crate::proof_std::aver_generated::kernel::decode::typedVars(&__pat8, false)? }, crate::proof_std::aver_generated::kernel::decode::recs(&rest)?))
        },
        _ => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Rec { name: n, eq: false, fields: crate::proof_std::aver_generated::kernel::decode::typedVars(&__pat6, false)? }, crate::proof_std::aver_generated::kernel::decode::recs(&rest)?))
        }
    }
        },
        _ => {
            Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Rec { name: n, eq: false, fields: crate::proof_std::aver_generated::kernel::decode::typedVars(&__pat6, false)? }, crate::proof_std::aver_generated::kernel::decode::recs(&rest)?))
        }
    } }, None => { Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::Rec { name: n, eq: false, fields: crate::proof_std::aver_generated::kernel::decode::typedVars(&__pat6, false)? }, crate::proof_std::aver_generated::kernel::decode::recs(&rest)?)) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed rec"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed rec")) } }
                                    }
                                    _ => Err(::aver_rt::str_lit!("malformed rec")),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed rec")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed rec")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed rec")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (NAME (TYPE…) TYPE (NAME…))…: the signature of every function the script calls without opening it, and the other functions of its recursive loop in the source.
#[inline(always)]
pub fn sigs(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::FnSig>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, rest)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat1) => {
                    let __list_subject = __pat1;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((__pat2, __pat3)) => match __pat2 {
                            crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
                                let n = n.clone();
                                {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((ps, __pat4)) => {
                                            let __list_subject = __pat4;
                                            match aver_rt::list_uncons(&__list_subject) {
                                                Some((r, __pat5)) => {
                                                    let __list_subject = __pat5;
                                                    match aver_rt::list_uncons(&__list_subject) {
                                                        Some((gs, __pat6)) => {
                                                            let __list_subject = __pat6;
                                                            if __list_subject.is_empty() {
                                                                Ok(aver_rt::AverList::prepend_owned(crate::proof_std::aver_generated::kernel::proof::FnSig { name: n, params: { let __arg13 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ps)?; crate::proof_std::aver_generated::kernel::decode::tys(&__arg13, false) }?, ret: crate::proof_std::aver_generated::kernel::decode::typ(r, false)?, r#loop: { let __arg14 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg14) }? }, crate::proof_std::aver_generated::kernel::decode::sigs(&rest)?))
                                                            } else {
                                                                Err(::aver_rt::str_lit!(
                                                                    "malformed signature"
                                                                ))
                                                            }
                                                        }
                                                        None => Err(::aver_rt::str_lit!(
                                                            "malformed signature"
                                                        )),
                                                    }
                                                }
                                                None => {
                                                    Err(::aver_rt::str_lit!("malformed signature"))
                                                }
                                            }
                                        }
                                        None => Err(::aver_rt::str_lit!("malformed signature")),
                                    }
                                }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed signature")),
                        },
                        None => Err(::aver_rt::str_lit!("malformed signature")),
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed signature")),
            },
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// (shrink FUNCTION (PARAM…) GUARD (ENTRY…)).
pub fn shrink(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Shrink, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "shrink" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(f) => {
            let f = f.clone();
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((ps, __pat6)) => { { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((g, __pat7)) => { { let __list_subject = __pat7; match aver_rt::list_uncons(&__list_subject) { Some((es, __pat8)) => { { let __list_subject = __pat8; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Shrink { f: f, params: { let __arg14 @ _ = crate::proof_std::aver_generated::kernel::decode::items(ps)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg14) }?, guard: crate::proof_std::aver_generated::kernel::decode::premise(g)?, entries: { let __arg15 @ _ = crate::proof_std::aver_generated::kernel::decode::items(es)?; crate::proof_std::aver_generated::kernel::decode::terms(&__arg15) }? }) } else { Err(::aver_rt::str_lit!("malformed shrinks contract")) } } }, None => { Err(::aver_rt::str_lit!("malformed shrinks contract")) } } } }, None => { Err(::aver_rt::str_lit!("malformed shrinks contract")) } } } }, None => { Err(::aver_rt::str_lit!("malformed shrinks contract")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed shrinks contract"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed shrinks contract")) } }
                            }
                            _ => Err(::aver_rt::str_lit!("malformed shrinks contract")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("malformed shrinks contract")),
                },
                None => Err(::aver_rt::str_lit!("malformed shrinks contract")),
            }
        }
        _ => Err(::aver_rt::str_lit!("malformed shrinks contract")),
    }
}

#[inline(always)]
pub fn shrinks(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Shrink>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::shrink(s)?,
                crate::proof_std::aver_generated::kernel::decode::shrinks(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// A version 22 proof script, including independently checked indexed-child structural descent.
pub fn script(
    s @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Script, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match s {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "steps" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) { Some((__pat4, rest)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
            let v = v.clone();
            match &*v {
        "22" => {
            { let __list_subject = rest; match aver_rt::list_uncons(&__list_subject) { Some((o, __pat5)) => { { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((__pat6, __pat7)) => { match __pat6 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat8) => {
            { let __list_subject = __pat8; match aver_rt::list_uncons(__list_subject) { Some((__pat9, ds)) => { match __pat9 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat10) => {
            match &**__pat10 {
        "defs" => {
            { let __list_subject = __pat7; match aver_rt::list_uncons(&__list_subject) { Some((__pat11, __pat12)) => { match __pat11 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat13) => {
            { let __list_subject = __pat13; match aver_rt::list_uncons(__list_subject) { Some((__pat14, cs)) => { match __pat14 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat15) => {
            match &**__pat15 {
        "consts" => {
            { let __list_subject = __pat12; match aver_rt::list_uncons(&__list_subject) { Some((__pat16, __pat17)) => { match __pat16 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat18) => {
            { let __list_subject = __pat18; match aver_rt::list_uncons(__list_subject) { Some((__pat19, ss)) => { match __pat19 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat20) => {
            match &**__pat20 {
        "sums" => {
            { let __list_subject = __pat17; match aver_rt::list_uncons(&__list_subject) { Some((__pat21, __pat22)) => { match __pat21 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat23) => {
            { let __list_subject = __pat23; match aver_rt::list_uncons(__list_subject) { Some((__pat24, rs)) => { match __pat24 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat25) => {
            match &**__pat25 {
        "recs" => {
            { let __list_subject = __pat22; match aver_rt::list_uncons(&__list_subject) { Some((__pat26, __pat27)) => { match __pat26 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat28) => {
            { let __list_subject = __pat28; match aver_rt::list_uncons(__list_subject) { Some((__pat29, gs)) => { match __pat29 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat30) => {
            match &**__pat30 {
        "sigs" => {
            { let __list_subject = __pat27; match aver_rt::list_uncons(&__list_subject) { Some((__pat31, __pat32)) => { match __pat31 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat33) => {
            { let __list_subject = __pat33; match aver_rt::list_uncons(__list_subject) { Some((__pat34, hs)) => { match __pat34 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat35) => {
            match &**__pat35 {
        "shrinks" => {
            { let __list_subject = __pat32; match aver_rt::list_uncons(&__list_subject) { Some((__pat36, __pat37)) => { match __pat36 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat38) => {
            { let __list_subject = __pat38; match aver_rt::list_uncons(__list_subject) { Some((__pat39, ls)) => { match __pat39 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat40) => {
            match &**__pat40 {
        "laws" => {
            { let __list_subject = __pat37; match aver_rt::list_uncons(&__list_subject) { Some((__pat41, __pat42)) => { match __pat41 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat43) => {
            { let __list_subject = __pat43; match aver_rt::list_uncons(__list_subject) { Some((__pat44, __pat45)) => { match __pat44 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat46) => {
            match &**__pat46 {
        "proof" => {
            { let __list_subject = __pat45; match aver_rt::list_uncons(&__list_subject) { Some((p, __pat47)) => { { let __list_subject = __pat47; if __list_subject.is_empty() { { let __list_subject = __pat42; if __list_subject.is_empty() { { let __arg60 @ _ = crate::proof_std::aver_generated::kernel::decode::law(o, ::aver_rt::str_lit!("obligation"))?; { let __arg61 @ _ = crate::proof_std::aver_generated::kernel::decode::marked(o)?; { let __arg62 @ _ = crate::proof_std::aver_generated::kernel::decode::defs(&ds)?; { let __arg63 @ _ = crate::proof_std::aver_generated::kernel::decode::consts(&cs)?; { let __arg64 @ _ = crate::proof_std::aver_generated::kernel::decode::sums(&ss)?; { let __arg65 @ _ = crate::proof_std::aver_generated::kernel::decode::recs(&rs)?; { let __arg66 @ _ = crate::proof_std::aver_generated::kernel::decode::sigs(&gs)?; { let __arg67 @ _ = crate::proof_std::aver_generated::kernel::decode::shrinks(&hs)?; { let __arg68 @ _ = crate::proof_std::aver_generated::kernel::decode::laws(&ls)?; { let __arg69 @ _ = crate::proof_std::aver_generated::kernel::decode::proof(p)?; crate::proof_std::aver_generated::kernel::decode::scriptOf(__arg60, __arg61, __arg62, __arg63, __arg64, __arg65, __arg66, __arg67, &__arg68, __arg69) } } } } } } } } } } } else { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } } else { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } } }, None => { Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b })) } } }
        },
        _ => {
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(48usize); __b.push_str(&::aver_rt::str_lit!("unsupported step format version ")); __b }; __b.push_display(&(v)); __b }))
        }
    }
        },
        _ => {
            Err(::aver_rt::str_lit!("not a step script"))
        }
    } }, None => { Err(::aver_rt::str_lit!("not a step script")) } }
                            }
                            _ => Err(::aver_rt::str_lit!("not a step script")),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!("not a step script")),
                },
                None => Err(::aver_rt::str_lit!("not a step script")),
            }
        }
        _ => Err(::aver_rt::str_lit!("not a step script")),
    }
}

/// The script once its parts are read.
pub fn scriptOf(
    mut ob @ _: crate::proof_std::aver_generated::kernel::proof::Law,
    ends @ _: AverStr,
    mut ds @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Def>,
    mut cs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Const>,
    mut ss @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Sum>,
    mut rs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Rec>,
    mut gs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::FnSig>,
    mut hs @ _: aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Shrink>,
    ls @ _: &Cited,
    mut p @ _: crate::proof_std::aver_generated::kernel::proof::Proof,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Script, AverStr> {
    crate::proof_std::cancel_checkpoint();
    Ok(Box::new(
        crate::proof_std::aver_generated::kernel::proof::Script__Fields {
            ends: ends,
            endings: ls.endings.clone(),
            obligation: ob,
            defs: ds,
            consts: cs,
            sums: ss,
            recs: rs,
            sigs: gs,
            laws: ls.laws.clone(),
            shrinks: hs,
            facts: ls.facts.clone(),
            proof: p,
        },
    ))
}

/// (sizeinduct NAME TERM TERM [(carry NAME…)] (GENERAL…) (BOUND HYP LAW) PROOF)
pub fn sizeInductProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat12, __pat13)) => match __pat12 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(v) => {
                    let v = v.clone();
                    {
                        let __list_subject = __pat13;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((l, __pat14)) => {
                                let __list_subject = __pat14;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((r, rest)) => {
                                        let (ns, __pat0) = crate::proof_std::aver_generated::kernel::decode::carried(rest)?;
                                        {
                                            let __list_subject = __pat0;
                                            match aver_rt::list_uncons(&__list_subject) {
                                                Some((gs, __pat1)) => {
                                                    let __list_subject = __pat1;
                                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat2, __pat3)) => { match __pat2 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat4) => {
            { let __list_subject = __pat4; match aver_rt::list_uncons(__list_subject) { Some((__pat5, __pat6)) => { match __pat5 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(n) => {
            let n = n.clone();
            { let __list_subject = __pat6; match aver_rt::list_uncons(&__list_subject) { Some((__pat7, __pat8)) => { match __pat7 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(hn) => {
            let hn = hn.clone();
            { let __list_subject = __pat8; match aver_rt::list_uncons(&__list_subject) { Some((__pat9, __pat10)) => { match __pat9 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(ih) => {
            let ih = ih.clone();
            { let __list_subject = __pat10; if __list_subject.is_empty() { { let __list_subject = __pat3; match aver_rt::list_uncons(&__list_subject) { Some((c, __pat11)) => { { let __list_subject = __pat11; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PSizeInduct(crate::proof_std::aver_generated::kernel::proof::Proof__PSizeInduct(v, crate::proof_std::aver_generated::kernel::decode::term(l)?, crate::proof_std::aver_generated::kernel::decode::term(r)?, ns, { let __arg26 @ _ = crate::proof_std::aver_generated::kernel::decode::items(gs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg26) }?, n, hn, ih, crate::proof_std::aver_generated::kernel::decode::proof(c)?))) } else { Err(::aver_rt::str_lit!("malformed sizeinduct")) } } }, None => { Err(::aver_rt::str_lit!("malformed sizeinduct")) } } } } else { Err(::aver_rt::str_lit!("malformed sizeinduct")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed sizeinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed sizeinduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed sizeinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed sizeinduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed sizeinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed sizeinduct")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed sizeinduct"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed sizeinduct")) } }
                                                }
                                                None => {
                                                    Err(::aver_rt::str_lit!("malformed sizeinduct"))
                                                }
                                            }
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!("malformed sizeinduct")),
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed sizeinduct")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed sizeinduct")),
            },
            None => Err(::aver_rt::str_lit!("malformed sizeinduct")),
        }
    }
}

pub fn subtermProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, __pat0)) => {
                let __list_subject = __pat0;
                match aver_rt::list_uncons(&__list_subject) {
                    Some((b, __pat1)) => {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((hs, __pat2)) => {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PSubterm(crate::proof_std::aver_generated::kernel::proof::Proof__PSubterm(crate::proof_std::aver_generated::kernel::decode::term(a)?, crate::proof_std::aver_generated::kernel::decode::term(b)?, { let __arg7 @ _ = crate::proof_std::aver_generated::kernel::decode::items(hs)?; crate::proof_std::aver_generated::kernel::decode::atoms(&__arg7) }?)))
                                } else {
                                    Err(::aver_rt::str_lit!("malformed subterm"))
                                }
                            }
                            None => Err(::aver_rt::str_lit!("malformed subterm")),
                        }
                    }
                    None => Err(::aver_rt::str_lit!("malformed subterm")),
                }
            }
            None => Err(::aver_rt::str_lit!("malformed subterm")),
        }
    }
}

pub fn jointProof(
    args @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<crate::proof_std::aver_generated::kernel::proof::Proof, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = args;
        match aver_rt::list_uncons(__list_subject) {
            Some((__pat0, __pat1)) => match __pat0 {
                crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(root) => {
                    let root = root.clone();
                    {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(&__list_subject) {
                            Some((__pat2, __pat3)) => match __pat2 {
                                crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(ls) => {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) { Some((__pat4, __pat5)) => { match __pat4 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(ps) => {
            { let __list_subject = __pat5; match aver_rt::list_uncons(&__list_subject) { Some((__pat6, __pat7)) => { match __pat6 {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(es) => {
            { let __list_subject = __pat7; if __list_subject.is_empty() { Ok(crate::proof_std::aver_generated::kernel::proof::Proof::PJoint(crate::proof_std::aver_generated::kernel::proof::Proof__PJoint(root, crate::proof_std::aver_generated::kernel::decode::jointLaws(ls)?, crate::proof_std::aver_generated::kernel::decode::proofs(ps)?, crate::proof_std::aver_generated::kernel::decode::jointScripts(es)?))) } else { Err(::aver_rt::str_lit!("malformed joint proof")) } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed joint proof"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed joint proof")) } } }
        },
        _ => {
            Err(::aver_rt::str_lit!("malformed joint proof"))
        }
    } }, None => { Err(::aver_rt::str_lit!("malformed joint proof")) } }
                                }
                                _ => Err(::aver_rt::str_lit!("malformed joint proof")),
                            },
                            None => Err(::aver_rt::str_lit!("malformed joint proof")),
                        }
                    }
                }
                _ => Err(::aver_rt::str_lit!("malformed joint proof")),
            },
            None => Err(::aver_rt::str_lit!("malformed joint proof")),
        }
    }
}

/// (measure (claim LAW (ENTRY…) PROOF)…): the claims of a measure induction, each with its measure and its proof.
#[inline(always)]
pub fn measureClaims(
    cs @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::MeasureClaim>, AverStr>
{
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = cs;
        match aver_rt::list_uncons(__list_subject) {
            Some((c, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::measureClaim(c)?,
                crate::proof_std::aver_generated::kernel::decode::measureClaims(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

pub fn measureClaim(
    c @ _: &crate::proof_std::aver_generated::kernel::sexp::Sexp,
) -> Result<crate::proof_std::aver_generated::kernel::proof::MeasureClaim, AverStr> {
    crate::proof_std::cancel_checkpoint();
    match c {
        crate::proof_std::aver_generated::kernel::sexp::Sexp::Node(__pat0) => {
            let __list_subject = __pat0;
            match aver_rt::list_uncons(__list_subject) {
                Some((__pat1, __pat2)) => match __pat1 {
                    crate::proof_std::aver_generated::kernel::sexp::Sexp::Atom(__pat3) => {
                        match &**__pat3 {
                            "claim" => {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((l, __pat4)) => {
                                        let __list_subject = __pat4;
                                        match aver_rt::list_uncons(&__list_subject) {
                                            Some((es, __pat5)) => {
                                                let __list_subject = __pat5;
                                                match aver_rt::list_uncons(&__list_subject) {
                                                    Some((p, __pat6)) => {
                                                        let __list_subject = __pat6;
                                                        if __list_subject.is_empty() {
                                                            {
                                                                let __subject = crate::proof_std::aver_generated::kernel::decode::marked(l)?;
                                                                match &*__subject {
        "" => {
            Ok(crate::proof_std::aver_generated::kernel::proof::MeasureClaim { law: crate::proof_std::aver_generated::kernel::decode::law(l, ::aver_rt::str_lit!("law"))?, entries: { let __arg12 @ _ = crate::proof_std::aver_generated::kernel::decode::items(es)?; crate::proof_std::aver_generated::kernel::decode::terms(&__arg12) }?, proof: crate::proof_std::aver_generated::kernel::decode::proof(p)? })
        },
        _ => {
            let f = __subject;
            Err(aver_rt::AverStr::from({ let mut __b = { let mut __b = { let mut __b = aver_rt::Buffer::with_capacity(68usize); __b.push_str(&::aver_rt::str_lit!("a claim of a measure induction cannot say that ")); __b }; __b.push_display(&(f)); __b }; __b.push_str(&::aver_rt::str_lit!(" ends")); __b }))
        }
    }
                                                            }
                                                        } else {
                                                            Err(::aver_rt::str_lit!(
                                                                "malformed claim of a measure induction"
                                                            ))
                                                        }
                                                    }
                                                    None => Err(::aver_rt::str_lit!(
                                                        "malformed claim of a measure induction"
                                                    )),
                                                }
                                            }
                                            None => Err(::aver_rt::str_lit!(
                                                "malformed claim of a measure induction"
                                            )),
                                        }
                                    }
                                    None => Err(::aver_rt::str_lit!(
                                        "malformed claim of a measure induction"
                                    )),
                                }
                            }
                            _ => Err(::aver_rt::str_lit!(
                                "malformed claim of a measure induction"
                            )),
                        }
                    }
                    _ => Err(::aver_rt::str_lit!(
                        "malformed claim of a measure induction"
                    )),
                },
                None => Err(::aver_rt::str_lit!(
                    "malformed claim of a measure induction"
                )),
            }
        }
        _ => Err(::aver_rt::str_lit!(
            "malformed claim of a measure induction"
        )),
    }
}

#[inline(always)]
pub fn jointLaws(
    ls @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Law>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((l, rest)) => {
                let __subject = crate::proof_std::aver_generated::kernel::decode::marked(l)?;
                match &*__subject {
                    "" => Ok(aver_rt::AverList::prepend_owned(
                        crate::proof_std::aver_generated::kernel::decode::law(
                            l,
                            ::aver_rt::str_lit!("law"),
                        )?,
                        crate::proof_std::aver_generated::kernel::decode::jointLaws(&rest)?,
                    )),
                    _ => {
                        let f = __subject;
                        Err(aver_rt::AverStr::from({
                            let mut __b = {
                                let mut __b = {
                                    let mut __b = aver_rt::Buffer::with_capacity(56usize);
                                    __b.push_str(&::aver_rt::str_lit!(
                                        "a joint result law cannot say that "
                                    ));
                                    __b
                                };
                                __b.push_display(&(f));
                                __b
                            };
                            __b.push_str(&::aver_rt::str_lit!(" ends"));
                            __b
                        }))
                    }
                }
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn jointScripts(
    ss @ _: &aver_rt::AverList<crate::proof_std::aver_generated::kernel::sexp::Sexp>,
) -> Result<aver_rt::AverList<crate::proof_std::aver_generated::kernel::proof::Script>, AverStr> {
    crate::proof_std::cancel_checkpoint();
    {
        let __list_subject = ss;
        match aver_rt::list_uncons(__list_subject) {
            Some((s, rest)) => Ok(aver_rt::AverList::prepend_owned(
                crate::proof_std::aver_generated::kernel::decode::script(s)?,
                crate::proof_std::aver_generated::kernel::decode::jointScripts(&rest)?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}
