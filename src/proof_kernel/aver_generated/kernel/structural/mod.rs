#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

#[derive(Clone, Debug, Eq, Hash)]
pub struct Measure {
    pub def: crate::proof_kernel::aver_generated::kernel::proof::Def,
    pub at: aver_rt::AverInt,
    pub param: AverStr,
}

impl PartialEq for Measure {
    fn eq(&self, other: &Self) -> bool {
        self.at == other.at && self.param == other.param && self.def == other.def
    }
}

impl PartialOrd for Measure {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Measure {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.at.cmp(&other.at))
            .then_with(|| self.def.cmp(&other.def))
            .then_with(|| self.param.cmp(&other.param))
    }
}

impl aver_rt::AverDisplay for Measure {
    fn aver_display(&self) -> String {
        format!(
            "Measure({})",
            vec![
                format!("def: {}", self.def.aver_display_inner()),
                format!("at: {}", self.at.aver_display_inner()),
                format!("param: {}", self.param.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Edge {
    pub caller: AverStr,
    pub callee: AverStr,
}

impl PartialOrd for Edge {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Edge {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.callee.cmp(&other.callee))
            .then_with(|| self.caller.cmp(&other.caller))
    }
}

impl aver_rt::AverDisplay for Edge {
    fn aver_display(&self) -> String {
        format!(
            "Edge({})",
            vec![
                format!("caller: {}", self.caller.aver_display_inner()),
                format!("callee: {}", self.callee.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq, Hash)]
pub struct Visit {
    pub term: crate::proof_kernel::aver_generated::kernel::term::Term,
    pub strict: bool,
}

impl PartialEq for Visit {
    fn eq(&self, other: &Self) -> bool {
        self.strict == other.strict && self.term == other.term
    }
}

impl PartialOrd for Visit {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Visit {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.strict.cmp(&other.strict))
            .then_with(|| self.term.cmp(&other.term))
    }
}

impl aver_rt::AverDisplay for Visit {
    fn aver_display(&self) -> String {
        format!(
            "Visit({})",
            vec![
                format!("term: {}", self.term.aver_display_inner()),
                format!("strict: {}", self.strict.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[inline(always)]
pub fn accepts(
    mut group @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    if (((group).len() as i64) > 0i64) {
        {
            let (ok, _) = {
                let __arg2 @ _ = <aver_rt::AverList<Measure>>::empty();
                crate::proof_kernel::aver_generated::kernel::structural::select(
                    group,
                    __arg2,
                    aver_rt::AverInt::from_i64(256),
                )
            };
            ok
        }
    } else {
        false
    }
}

pub fn select(
    mut todo @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut chosen @ _: aver_rt::AverList<Measure>,
    fuel @ _: aver_rt::AverInt,
) -> (bool, aver_rt::AverInt) {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __subject = ((fuel > aver_rt::AverInt::from_i64(0)), todo);
        {
            let __int_match_subject = __subject;
            let (__lit0, __lit1) = &__int_match_subject;
            if (*__lit0) == false {
                (false, aver_rt::AverInt::from_i64(0))
            } else if (*__lit0) == true && (*__lit1).is_empty() {
                (
                    crate::proof_kernel::aver_generated::kernel::structural::checked(&chosen),
                    fuel.sub_owned(&aver_rt::AverInt::from_i64(1)),
                )
            } else if (*__lit0) == true && !(*__lit1).is_empty() {
                let Some((d, rest)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                    unreachable!("Aver Rust codegen: tuple element list mismatch")
                };
                crate::proof_kernel::aver_generated::kernel::structural::choose(
                    d.params.clone(),
                    aver_rt::AverInt::from_i64(0),
                    &d,
                    &rest,
                    chosen,
                    fuel.sub_owned(&aver_rt::AverInt::from_i64(1)),
                )
            } else {
                unreachable!("Aver Rust codegen: non-exhaustive guard-chain match")
            }
        }
    }
}

pub fn choose(
    mut ps @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    mut j @ _: aver_rt::AverInt,
    d @ _: &crate::proof_kernel::aver_generated::kernel::proof::Def,
    todo @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::proof::Def>,
    mut chosen @ _: aver_rt::AverList<Measure>,
    mut fuel @ _: aver_rt::AverInt,
) -> (bool, aver_rt::AverInt) {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __subject = ((fuel > aver_rt::AverInt::from_i64(0)), ps);
            {
                let __int_match_subject = __subject;
                let (__lit0, __lit1) = &__int_match_subject;
                if (*__lit0) == true && !(*__lit1).is_empty() {
                    let Some((p, rest)) = aver_rt::list_uncons_cloned(&(*__lit1)) else {
                        unreachable!("Aver Rust codegen: tuple element list mismatch")
                    };
                    {
                        let __subject = {
                            let __arg10 @ _ = aver_rt::AverList::concat(&chosen.clone(), &aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::structural::Measure { def: d.clone(), at: j.clone(), param: p.name }, aver_rt::AverList::empty()));
                            crate::proof_kernel::aver_generated::kernel::structural::select(
                                todo.clone(),
                                __arg10,
                                fuel,
                            )
                        };
                        match __subject {
                            (true, left) => {
                                return (true, left);
                            }
                            (false, left) => {
                                let __tco0 = rest;
                                let __tco1 = j.add_owned(&aver_rt::AverInt::from_i64(1));
                                let __tco5 = left;
                                ps = __tco0;
                                j = __tco1;
                                fuel = __tco5;
                                continue;
                            }
                        }
                    }
                } else {
                    return (false, fuel);
                }
            }
        }
    }
}

#[inline(always)]
pub fn checked(ms @ _: &aver_rt::AverList<Measure>) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    match crate::proof_kernel::aver_generated::kernel::structural::members(ms, ms) {
        Err(_) => false,
        Ok(es @ _) => {
            let __arg2 @ _ =
                crate::proof_kernel::aver_generated::kernel::structural::memberNames(ms);
            crate::proof_kernel::aver_generated::kernel::structural::acyclic(&__arg2, &es)
        }
    }
}

#[inline(always)]
pub fn memberNames(ms @ _: &aver_rt::AverList<Measure>) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ms;
        match aver_rt::list_uncons(__list_subject) {
            Some((m, rest)) => aver_rt::AverList::prepend_owned(
                m.def.name.clone(),
                crate::proof_kernel::aver_generated::kernel::structural::memberNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn members(
    todo @ _: &aver_rt::AverList<Measure>,
    ms @ _: &aver_rt::AverList<Measure>,
) -> Result<aver_rt::AverList<Edge>, ()> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = todo;
        match aver_rt::list_uncons(__list_subject) {
            Some((m, rest)) => {
                Ok(aver_rt::AverList::concat(
                    &{
                        let __arg5 @ _ = aver_rt::AverList::prepend_owned(
                            {
                                let __arg4 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TBool(crate::proof_kernel::aver_generated::kernel::term::Term__TBool(false));
                                crate::proof_kernel::aver_generated::kernel::term::bind(
                                    m.param.clone(),
                                    __arg4,
                                )
                            },
                            aver_rt::AverList::empty(),
                        );
                        crate::proof_kernel::aver_generated::kernel::structural::localCalls(
                            &m.def.lets,
                            &m.def.body,
                            m.def.name.clone(),
                            ms,
                            &__arg5,
                        )
                    }?,
                    &crate::proof_kernel::aver_generated::kernel::structural::members(&rest, ms)?,
                ))
            }
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn localCalls(
    ls @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    body @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    caller @ _: AverStr,
    ms @ _: &aver_rt::AverList<Measure>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<Edge>, ()> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ls;
        match aver_rt::list_uncons(__list_subject) {
            Some((b, rest)) => Ok(aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::structural::walk(
                    &b.value,
                    caller.clone(),
                    ms,
                    scope,
                )?,
                &{
                    let __arg8 @ _ = {
                        let __arg7 @ _ =
                            crate::proof_kernel::aver_generated::kernel::structural::origin(
                                &b.value, scope,
                            );
                        crate::proof_kernel::aver_generated::kernel::structural::bindOrigin(
                            b.name.clone(),
                            &__arg7,
                            scope,
                        )
                    };
                    crate::proof_kernel::aver_generated::kernel::structural::localCalls(
                        &rest, body, caller, ms, &__arg8,
                    )
                }?,
            )),
            None => crate::proof_kernel::aver_generated::kernel::structural::walk(
                body, caller, ms, scope,
            ),
        }
    }
}

#[inline(always)]
pub fn bindOrigin(
    n @ _: AverStr,
    value @ _: &Option<bool>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    crate::proof_kernel::cancel_checkpoint();
    let kept @ _ = {
        let __arg5 @ _ = aver_rt::AverList::prepend_owned(n.clone(), aver_rt::AverList::empty());
        crate::proof_kernel::aver_generated::kernel::subst::unbind(scope, __arg5)
    };
    match value {
        None => kept,
        Some(strict @ _) => {
            let strict = strict.clone();
            aver_rt::AverList::prepend_owned(
                {
                    let __arg6 @ _ = crate::proof_kernel::aver_generated::kernel::term::Term::TBool(
                        crate::proof_kernel::aver_generated::kernel::term::Term__TBool(strict),
                    );
                    crate::proof_kernel::aver_generated::kernel::term::bind(n, __arg6)
                },
                kept,
            )
        }
    }
}

pub fn origin(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Option<bool> {
    let mut __hold0: crate::proof_kernel::aver_generated::kernel::term::Term;
    let mut t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term = t;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __t = t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TVar(__n_fields) => {
                    let n = &__n_fields.0;
                    match crate::proof_kernel::aver_generated::kernel::subst::lookup(n, scope) {
                        Some(__pat0) => {
                            let __t = __pat0;
                            match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(_) => {
            let (strict,) = match __t.try_take::<crate::proof_kernel::aver_generated::kernel::term::Term__TBool>() { Ok(__f) => (__f.0,), Err(__t) => match __t.view() { crate::proof_kernel::aver_generated::kernel::term::Term__view::TBool(__f) => (__f.0.clone(),), _ => unreachable!() } };
            return Some(strict);
        },
        _ => {
            return None;
        }
    }
                        }
                        _ => {
                            return None;
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                    let o = &__o_fields.0;
                    match crate::proof_kernel::aver_generated::kernel::structural::origin(o, scope)
                    {
                        Some(_) => {
                            return Some(true);
                        }
                        _ => {
                            return None;
                        }
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(
                    ____pat1_fields,
                ) => {
                    let __pat1 = &____pat1_fields.1;
                    let __pat2 = &____pat1_fields.0;
                    {
                        let __dispatch_subject = &**__pat1;
                        if &*__dispatch_subject == "List.fromVector" {
                            {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(__list_subject) {
                                    Some((x, __pat3)) => {
                                        let __list_subject = __pat3;
                                        if __list_subject.is_empty() {
                                            {
                                                let __tco0 = x.clone();
                                                __hold0 = __tco0;
                                                t = &__hold0;
                                                continue;
                                            }
                                        } else {
                                            return None;
                                        }
                                    }
                                    None => {
                                        return None;
                                    }
                                }
                            }
                        } else {
                            if &*__dispatch_subject == "Vector.fromList" {
                                {
                                    let __list_subject = __pat2;
                                    match aver_rt::list_uncons(__list_subject) {
                                        Some((x, __pat4)) => {
                                            let __list_subject = __pat4;
                                            if __list_subject.is_empty() {
                                                {
                                                    let __tco0 = x.clone();
                                                    __hold0 = __tco0;
                                                    t = &__hold0;
                                                    continue;
                                                }
                                            } else {
                                                return None;
                                            }
                                        }
                                        None => {
                                            return None;
                                        }
                                    }
                                }
                            } else {
                                if &*__dispatch_subject == "List.drop" {
                                    {
                                        let __list_subject = __pat2;
                                        match aver_rt::list_uncons(__list_subject) {
                                            Some((x, __pat5)) => {
                                                let __list_subject = __pat5;
                                                match aver_rt::list_uncons_cloned(&__list_subject) {
                                                    Some((_, __pat6)) => {
                                                        let __list_subject = __pat6;
                                                        if __list_subject.is_empty() {
                                                            {
                                                                let __tco0 = x.clone();
                                                                __hold0 = __tco0;
                                                                t = &__hold0;
                                                                continue;
                                                            }
                                                        } else {
                                                            return None;
                                                        }
                                                    }
                                                    None => {
                                                        return None;
                                                    }
                                                }
                                            }
                                            None => {
                                                return None;
                                            }
                                        }
                                    }
                                } else {
                                    if &*__dispatch_subject == "List.take" {
                                        {
                                            let __list_subject = __pat2;
                                            match aver_rt::list_uncons(__list_subject) {
                                                Some((x, __pat7)) => {
                                                    let __list_subject = __pat7;
                                                    match aver_rt::list_uncons_cloned(
                                                        &__list_subject,
                                                    ) {
                                                        Some((_, __pat8)) => {
                                                            let __list_subject = __pat8;
                                                            if __list_subject.is_empty() {
                                                                {
                                                                    let __tco0 = x.clone();
                                                                    __hold0 = __tco0;
                                                                    t = &__hold0;
                                                                    continue;
                                                                }
                                                            } else {
                                                                return None;
                                                            }
                                                        }
                                                        None => {
                                                            return None;
                                                        }
                                                    }
                                                }
                                                None => {
                                                    return None;
                                                }
                                            }
                                        }
                                    } else {
                                        return None;
                                    }
                                }
                            }
                        }
                    }
                }
                _ => {
                    return None;
                }
            }
        }
    }
}

pub fn walk(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut caller @ _: AverStr,
    ms @ _: &aver_rt::AverList<Measure>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<Edge>, ()> {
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
                    return Ok(aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::structural::callEdge(
                            f,
                            xs,
                            caller.clone(),
                            ms,
                            scope,
                        )?,
                        &crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                            xs, caller, ms, scope,
                        )?,
                    ));
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TMatch(
                    __s_fields,
                ) => {
                    let s = &__s_fields.0;
                    let arms = &__s_fields.1;
                    return Ok(aver_rt::AverList::concat(
                        &crate::proof_kernel::aver_generated::kernel::structural::walk(
                            s,
                            caller.clone(),
                            ms,
                            scope,
                        )?,
                        &{
                            let __arg20 @ _ =
                                crate::proof_kernel::aver_generated::kernel::structural::origin(
                                    s, scope,
                                );
                            crate::proof_kernel::aver_generated::kernel::structural::walkArms(
                                arms, s, &__arg20, caller, ms, scope,
                            )
                        }?,
                    ));
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TGet(__o_fields) => {
                    let o = &__o_fields.0;
                    {
                        let __tco0 = o;
                        t = __tco0;
                        continue;
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(__xs_fields) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                        xs, caller, ms, scope,
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TOp(__a_fields) => {
                    let a = &__a_fields.1;
                    let b = &__a_fields.2;
                    {
                        let __arg21 @ _ = aver_rt::AverList::from_array([a.clone(), b.clone()]);
                        return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                            &__arg21, caller, ms, scope,
                        );
                    }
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
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                        xs, caller, ms, scope,
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TParts(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                        xs, caller, ms, scope,
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                        xs, caller, ms, scope,
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(
                    __xs_fields,
                ) => {
                    let xs = &__xs_fields.0;
                    return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                        xs, caller, ms, scope,
                    );
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(
                    __fs_fields,
                ) => {
                    let fs = &__fs_fields.1;
                    {
                        let __arg22 @ _ =
                            crate::proof_kernel::aver_generated::kernel::structural::fieldValues(
                                fs,
                            );
                        return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                            &__arg22, caller, ms, scope,
                        );
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TUpd(__b_fields) => {
                    let b = &__b_fields.1;
                    let fs = &__b_fields.2;
                    {
                        let __arg23 @ _ = aver_rt::AverList::prepend_owned(
                            b.clone(),
                            crate::proof_kernel::aver_generated::kernel::structural::fieldValues(
                                fs,
                            ),
                        );
                        return crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                            &__arg23, caller, ms, scope,
                        );
                    }
                }
                _ => {
                    return Ok(aver_rt::AverList::empty());
                }
            }
        }
    }
}

#[inline(always)]
pub fn fieldValues(
    fs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Field>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = fs;
        match aver_rt::list_uncons(__list_subject) {
            Some((f, rest)) => aver_rt::AverList::prepend_owned(
                f.value.clone(),
                crate::proof_kernel::aver_generated::kernel::structural::fieldValues(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn walkAll(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    caller @ _: AverStr,
    ms @ _: &aver_rt::AverList<Measure>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<Edge>, ()> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => Ok(aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::structural::walk(
                    t,
                    caller.clone(),
                    ms,
                    scope,
                )?,
                &crate::proof_kernel::aver_generated::kernel::structural::walkAll(
                    &rest, caller, ms, scope,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

#[inline(always)]
pub fn walkArms(
    arms @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Arm>,
    subject @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    part @ _: &Option<bool>,
    caller @ _: AverStr,
    ms @ _: &aver_rt::AverList<Measure>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<Edge>, ()> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = arms;
        match aver_rt::list_uncons(__list_subject) {
            Some((a, rest)) => Ok(aver_rt::AverList::concat(
                &{
                    let __arg9 @ _ = {
                        let __arg8 @ _ =
                            crate::proof_kernel::aver_generated::kernel::structural::armScope(
                                &a.pattern, part, scope,
                            );
                        crate::proof_kernel::aver_generated::kernel::structural::indexedScope(
                            subject.clone(),
                            &a.pattern,
                            scope,
                            __arg8,
                        )
                    };
                    crate::proof_kernel::aver_generated::kernel::structural::walk(
                        &a.body,
                        caller.clone(),
                        ms,
                        &__arg9,
                    )
                }?,
                &crate::proof_kernel::aver_generated::kernel::structural::walkArms(
                    &rest, subject, part, caller, ms, scope,
                )?,
            )),
            None => Ok(aver_rt::AverList::empty()),
        }
    }
}

/// Only the Some arm of a read from a tracked vector binds a strict child. Read the vector's origin before the pattern shadows names; keep the child only inside that arm.
pub fn indexedScope(
    mut subject @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    p @ _: &crate::proof_kernel::aver_generated::kernel::term::Pat,
    outer @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    mut inner @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let (__pat0, __pat1) = (subject, p.clone());
        {
            let __t = __pat0;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(
                    ____pat2_fields,
                ) => {
                    let __pat2 = &____pat2_fields.1;
                    let __pat3 = &____pat2_fields.0;
                    match &**__pat2 {
                        "Vector.get" => {
                            let __list_subject = __pat3;
                            match aver_rt::list_uncons(__list_subject) {
                                Some((vector, __pat4)) => {
                                    let __list_subject = __pat4;
                                    match aver_rt::list_uncons_cloned(&__list_subject) {
                                        Some((_, __pat5)) => {
                                            let __list_subject = __pat5;
                                            if __list_subject.is_empty() {
                                                match __pat1 {
        crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(__pat6, __pat7) => {
            match &*__pat6 {
        "Option.Some" => {
            { let __list_subject = __pat7; match aver_rt::list_uncons_cloned(&__list_subject) { Some((_, __pat8)) => { { let __list_subject = __pat8; if __list_subject.is_empty() { match crate::proof_kernel::aver_generated::kernel::structural::origin(vector, outer) { Some(_) => { { let __arg14 @ _ = crate::proof_kernel::aver_generated::kernel::subst::patNames(p); crate::proof_kernel::aver_generated::kernel::structural::bindParts(&__arg14, inner) } }, None => { inner } } } else { inner } } }, None => { inner } } }
        },
        _ => {
            inner
        }
    }
        },
        _ => {
            inner
        }
    }
                                            } else {
                                                inner
                                            }
                                        }
                                        None => inner,
                                    }
                                }
                                None => inner,
                            }
                        }
                        _ => inner,
                    }
                }
                _ => inner,
            }
        }
    }
}

#[inline]
pub fn armScope(
    p @ _: &crate::proof_kernel::aver_generated::kernel::term::Pat,
    part @ _: &Option<bool>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    crate::proof_kernel::cancel_checkpoint();
    let names @ _ = crate::proof_kernel::aver_generated::kernel::subst::patNames(p);
    let kept @ _ = crate::proof_kernel::aver_generated::kernel::subst::unbind(scope, names.clone());
    match part {
        None => kept,
        Some(strict @ _) => {
            let strict = strict.clone();
            match p {
                crate::proof_kernel::aver_generated::kernel::term::Pat::PVar(n) => {
                    let n = n.clone();
                    {
                        let __arg7 @ _ = Some(strict);
                        crate::proof_kernel::aver_generated::kernel::structural::bindOrigin(
                            n, &__arg7, &kept,
                        )
                    }
                }
                crate::proof_kernel::aver_generated::kernel::term::Pat::PCons(_, _) => {
                    crate::proof_kernel::aver_generated::kernel::structural::bindParts(&names, kept)
                }
                crate::proof_kernel::aver_generated::kernel::term::Pat::PCtor(_, _) => {
                    crate::proof_kernel::aver_generated::kernel::structural::bindParts(&names, kept)
                }
                crate::proof_kernel::aver_generated::kernel::term::Pat::PTuple(_) => {
                    crate::proof_kernel::aver_generated::kernel::structural::bindParts(&names, kept)
                }
                _ => kept,
            }
        }
    }
}

#[inline(always)]
pub fn bindParts(
    ns @ _: &aver_rt::AverList<AverStr>,
    mut scope @ _: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding> {
    let mut __hold0: aver_rt::AverList<AverStr> = <aver_rt::AverList<AverStr>>::empty();
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            match aver_rt::list_uncons_lent(__list_subject) {
                Some((n, rest)) => {
                    let __tco0 = rest;
                    let __tco1 = {
                        let __arg4 @ _ = Some(true);
                        crate::proof_kernel::aver_generated::kernel::structural::bindOrigin(
                            n, &__arg4, &scope,
                        )
                    };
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
                    scope = __tco1;
                    continue;
                }
                None => {
                    return scope;
                }
            }
        }
    }
}

#[inline(always)]
pub fn callEdge(
    mut f @ _: AverStr,
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut caller @ _: AverStr,
    ms @ _: &aver_rt::AverList<Measure>,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Result<aver_rt::AverList<Edge>, ()> {
    let mut __hold3: aver_rt::AverList<Measure> = <aver_rt::AverList<Measure>>::empty();
    let mut ms @ _: &aver_rt::AverList<Measure> = ms;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ms;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((m, rest)) => {
                    if (f == m.def.name) {
                        if (((xs).len() as i64) == ((m.def.params).len() as i64)) {
                            match crate::proof_kernel::aver_generated::kernel::structural::argument(
                                xs,
                                m.at.clone(),
                                scope,
                            ) {
                                None => {
                                    return Err(());
                                }
                                Some(__pat0 @ _) => {
                                    if __pat0 {
                                        return Ok(aver_rt::AverList::empty());
                                    } else {
                                        return Ok(aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::structural::Edge { caller: caller, callee: f }, aver_rt::AverList::empty()));
                                    }
                                }
                            }
                        } else {
                            return Err(());
                        }
                    } else {
                        {
                            let __tco3 = rest;
                            match __tco3 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ms = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold3 = __rest;
                                    ms = &__hold3;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ms, &__hold3) {
                                        aver_rt::list_step_rest(&mut __hold3);
                                    } else {
                                        __hold3 = aver_rt::list_rest(ms);
                                    }
                                    ms = &__hold3;
                                }
                            }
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
pub fn argument(
    xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    mut at @ _: aver_rt::AverInt,
    scope @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
) -> Option<bool> {
    let mut __hold0: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> =
        <aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>>::empty();
    let mut xs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> =
        xs;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = xs;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((x, rest)) => {
                    if (at == aver_rt::AverInt::from_i64(0)) {
                        return crate::proof_kernel::aver_generated::kernel::structural::origin(
                            x, scope,
                        );
                    } else {
                        {
                            let __tco0 = rest;
                            let __tco1 = at.sub_owned(&aver_rt::AverInt::from_i64(1));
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
                            at = __tco1;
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

pub fn acyclic(ns @ _: &aver_rt::AverList<AverStr>, es @ _: &aver_rt::AverList<Edge>) -> bool {
    let mut __hold0: aver_rt::AverList<AverStr>;
    let mut ns @ _: &aver_rt::AverList<AverStr> = ns;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ns;
            if __list_subject.is_empty() {
                return true;
            } else {
                {
                    let rest = crate::proof_kernel::aver_generated::kernel::structural::nonsinks(
                        ns, ns, es,
                    );
                    if (((rest).len() as i64) < ((ns).len() as i64)) {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            ns = &__hold0;
                            continue;
                        }
                    } else {
                        return false;
                    }
                }
            }
        }
    }
}

#[inline(always)]
pub fn nonsinks(
    todo @ _: &aver_rt::AverList<AverStr>,
    ns @ _: &aver_rt::AverList<AverStr>,
    es @ _: &aver_rt::AverList<Edge>,
) -> aver_rt::AverList<AverStr> {
    let mut __hold0: aver_rt::AverList<AverStr>;
    let mut todo @ _: &aver_rt::AverList<AverStr> = todo;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = todo;
            match aver_rt::list_uncons_cloned(__list_subject) {
                Some((n, rest)) => {
                    if crate::proof_kernel::aver_generated::kernel::structural::outgoing(&n, ns, es)
                    {
                        return aver_rt::AverList::prepend_owned(
                            n,
                            crate::proof_kernel::aver_generated::kernel::structural::nonsinks(
                                &rest, ns, es,
                            ),
                        );
                    } else {
                        {
                            let __tco0 = rest;
                            __hold0 = __tco0;
                            todo = &__hold0;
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
pub fn outgoing(
    n @ _: &AverStr,
    ns @ _: &aver_rt::AverList<AverStr>,
    es @ _: &aver_rt::AverList<Edge>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = es;
        match aver_rt::list_uncons(__list_subject) {
            Some((e, rest)) => {
                (((&(e.caller) == n) && ns.contains(&e.callee))
                    || crate::proof_kernel::aver_generated::kernel::structural::outgoing(
                        n, ns, &rest,
                    ))
            }
            None => false,
        }
    }
}

/// Equality edges and proper constructor parts justify strict size order. A view alone never suffices.
#[inline(always)]
pub fn below(
    mut small @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    mut large @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    equations @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn>,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    let __arg3 @ _ = crate::proof_kernel::aver_generated::kernel::structural::view(small);
    let __arg4 @ _ = aver_rt::AverList::prepend_owned(
        crate::proof_kernel::aver_generated::kernel::structural::Visit {
            term: crate::proof_kernel::aver_generated::kernel::structural::view(large),
            strict: false,
        },
        aver_rt::AverList::empty(),
    );
    let __arg5 @ _ = <aver_rt::AverList<Visit>>::empty();
    crate::proof_kernel::aver_generated::kernel::structural::search(
        &__arg3,
        __arg4,
        __arg5,
        equations,
        aver_rt::AverInt::from_i64(256),
    )
}

pub fn view(
    mut t @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> crate::proof_kernel::aver_generated::kernel::term::Term {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __t = &t;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(
                    ____pat0_fields,
                ) => {
                    let __pat0 = ____pat0_fields.1.clone();
                    let __pat1 = ____pat0_fields.0.clone();
                    {
                        let __dispatch_subject = &*__pat0;
                        if &*__dispatch_subject == "List.fromVector" {
                            {
                                let __list_subject = __pat1;
                                match aver_rt::list_uncons(&__list_subject) {
                                    Some((__pat2, __pat3)) => {
                                        let __t = __pat2;
                                        match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(____pat4_fields) => {
            let __pat4 = &____pat4_fields.1;
            let __pat5 = &____pat4_fields.0;
            match &**__pat4 {
        "Vector.fromList" => {
            { let __list_subject = __pat5; match aver_rt::list_uncons(__list_subject) { Some((x, __pat6)) => { { let __list_subject = __pat6; if __list_subject.is_empty() { { let __list_subject = __pat3; if __list_subject.is_empty() { {
            let __tco0 = x.clone();
            t = __tco0;
            continue;
        } } else { return t; } } } else { return t; } } }, None => { return t; } } }
        },
        _ => {
            return t;
        }
    }
        },
        _ => {
            return t;
        }
    }
                                    }
                                    None => {
                                        return t;
                                    }
                                }
                            }
                        } else {
                            if &*__dispatch_subject == "Vector.fromList" {
                                {
                                    let __list_subject = __pat1;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((__pat7, __pat8)) => {
                                            let __t = __pat7;
                                            match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(____pat9_fields) => {
            let __pat9 = &____pat9_fields.1;
            let __pat10 = &____pat9_fields.0;
            match &**__pat9 {
        "List.fromVector" => {
            { let __list_subject = __pat10; match aver_rt::list_uncons(__list_subject) { Some((x, __pat11)) => { { let __list_subject = __pat11; if __list_subject.is_empty() { { let __list_subject = __pat8; if __list_subject.is_empty() { {
            let __tco0 = x.clone();
            t = __tco0;
            continue;
        } } else { return t; } } } else { return t; } } }, None => { return t; } } }
        },
        _ => {
            return t;
        }
    }
        },
        _ => {
            return t;
        }
    }
                                        }
                                        None => {
                                            return t;
                                        }
                                    }
                                }
                            } else {
                                return t;
                            }
                        }
                    }
                }
                _ => {
                    return t;
                }
            }
        }
    }
}

pub fn search(
    small @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut todo @ _: aver_rt::AverList<Visit>,
    mut seen @ _: aver_rt::AverList<Visit>,
    equations @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn>,
    mut fuel @ _: aver_rt::AverInt,
) -> bool {
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __subject = (todo, (fuel > aver_rt::AverInt::from_i64(0)));
            {
                let __int_match_subject = __subject;
                let (__lit0, __lit1) = &__int_match_subject;
                if !(*__lit0).is_empty() && (*__lit1) == true {
                    let Some((at, rest)) = aver_rt::list_uncons_cloned(&(*__lit0)) else {
                        unreachable!("Aver Rust codegen: tuple element list mismatch")
                    };
                    {
                        let __subject = (
                            ((&(at.term) == small) & at.strict),
                            crate::proof_kernel::aver_generated::kernel::structural::listViewOf(
                                small, &at.term,
                            ),
                        );
                        match __subject {
                            (true, _) => {
                                return true;
                            }
                            (_, true) => {
                                return true;
                            }
                            _ => {
                                if seen.contains(&at) {
                                    {
                                        let __tco1 = rest;
                                        todo = __tco1;
                                        continue;
                                    }
                                } else {
                                    {
                                        let __tco1 = aver_rt::AverList::concat(&{ let __arg7 @ _ = aver_rt::AverList::concat(&crate::proof_kernel::aver_generated::kernel::structural::parts(&at.term), &crate::proof_kernel::aver_generated::kernel::structural::indexedParts(&at.term, equations)); crate::proof_kernel::aver_generated::kernel::structural::visits(&__arg7) }, &aver_rt::AverList::concat(&crate::proof_kernel::aver_generated::kernel::structural::equalTo(&at, equations), &rest));
                                        let __tco2 = aver_rt::AverList::prepend_owned(at, seen);
                                        let __tco4 = fuel.sub_owned(&aver_rt::AverInt::from_i64(1));
                                        todo = __tco1;
                                        seen = __tco2;
                                        fuel = __tco4;
                                        continue;
                                    }
                                }
                            }
                        }
                    }
                } else {
                    return false;
                }
            }
        }
    }
}

/// Equations are checked hypotheses in the caller's scope, never producer assertions. Only an exact successful read of this vector supplies an element.
#[inline(always)]
pub fn indexedParts(
    vector @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    equations @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn>,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = equations;
        match aver_rt::list_uncons(__list_subject) {
            Some((e, rest)) => aver_rt::AverList::concat(
                &crate::proof_kernel::aver_generated::kernel::structural::indexedPart(
                    vector,
                    e.lhs.clone(),
                    e.rhs.clone(),
                ),
                &aver_rt::AverList::concat(
                    &crate::proof_kernel::aver_generated::kernel::structural::indexedPart(
                        vector,
                        e.rhs.clone(),
                        e.lhs.clone(),
                    ),
                    &crate::proof_kernel::aver_generated::kernel::structural::indexedParts(
                        vector, &rest,
                    ),
                ),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

pub fn indexedPart(
    vector @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    mut get @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
    mut some @ _: crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let (__pat0, __pat1) = (get, some);
        {
            let __t = __pat0;
            match __t.view() {
                crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(
                    ____pat2_fields,
                ) => {
                    let __pat2 = &____pat2_fields.1;
                    let __pat3 = &____pat2_fields.0;
                    match &**__pat2 {
                        "Vector.get" => {
                            let __list_subject = __pat3;
                            match aver_rt::list_uncons(__list_subject) {
                                Some((source, __pat4)) => {
                                    let __list_subject = __pat4;
                                    match aver_rt::list_uncons_cloned(&__list_subject) {
                                        Some((_, __pat5)) => {
                                            let __list_subject = __pat5;
                                            if __list_subject.is_empty() {
                                                {
                                                    let __t = __pat1;
                                                    match __t.view() {
        crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(____pat6_fields) => {
            let __pat6 = &____pat6_fields.1;
            let __pat7 = &____pat6_fields.0;
            match &**__pat6 {
        "Option.Some" => {
            { let __list_subject = __pat7; match aver_rt::list_uncons(__list_subject) { Some((child, __pat8)) => { { let __list_subject = __pat8; if __list_subject.is_empty() { if (&(crate::proof_kernel::aver_generated::kernel::structural::view(source.clone())) == vector) { aver_rt::AverList::prepend_owned(child.clone(), aver_rt::AverList::empty()) } else { aver_rt::AverList::empty() } } else { aver_rt::AverList::empty() } } }, None => { aver_rt::AverList::empty() } } }
        },
        _ => {
            aver_rt::AverList::empty()
        }
    }
        },
        _ => {
            aver_rt::AverList::empty()
        }
    }
                                                }
                                            } else {
                                                aver_rt::AverList::empty()
                                            }
                                        }
                                        None => aver_rt::AverList::empty(),
                                    }
                                }
                                None => aver_rt::AverList::empty(),
                            }
                        }
                        _ => aver_rt::AverList::empty(),
                    }
                }
                _ => aver_rt::AverList::empty(),
            }
        }
    }
}

/// Array.toList is a strict structural-size part: sizeOf vector = 1 + sizeOf vector.toList. No other computed view is admitted here.
pub fn listViewOf(
    listView @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
    vector @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> bool {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = listView;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(____pat0_fields) => {
                let __pat0 = &____pat0_fields.1;
                let __pat1 = &____pat0_fields.0;
                match &**__pat0 {
                    "List.fromVector" => {
                        let __list_subject = __pat1;
                        match aver_rt::list_uncons(__list_subject) {
                            Some((inside, __pat2)) => {
                                let __list_subject = __pat2;
                                if __list_subject.is_empty() {
                                    (inside == vector)
                                } else {
                                    false
                                }
                            }
                            None => false,
                        }
                    }
                    _ => false,
                }
            }
            _ => false,
        }
    }
}

pub fn parts(
    t @ _: &crate::proof_kernel::aver_generated::kernel::term::Term,
) -> aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __t = t;
        match __t.view() {
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TCtor(__xs_fields) => {
                let xs = &__xs_fields.0;
                xs.clone()
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TTuple(__xs_fields) => {
                let xs = &__xs_fields.0;
                if (((xs).len() as i64) < 2i64) {
                    aver_rt::AverList::empty()
                } else {
                    xs.clone()
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TList(
                ____pat0_fields,
            ) => {
                let __pat0 = &____pat0_fields.0;
                {
                    let __list_subject = __pat0;
                    match aver_rt::list_uncons(__list_subject) {
                        Some((x, rest)) => aver_rt::AverList::from_array([
                            x.clone(),
                            crate::proof_kernel::aver_generated::kernel::term::Term::TList(
                                crate::proof_kernel::aver_generated::kernel::term::Term__TList(
                                    rest,
                                ),
                            ),
                        ]),
                        None => aver_rt::AverList::empty(),
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TBi(____pat1_fields) => {
                let __pat1 = &____pat1_fields.1;
                let __pat2 = &____pat1_fields.0;
                {
                    let __dispatch_subject = &**__pat1;
                    if &*__dispatch_subject == "List.prepend" {
                        {
                            let __list_subject = __pat2;
                            match aver_rt::list_uncons(__list_subject) {
                                Some((x, __pat3)) => {
                                    let __list_subject = __pat3;
                                    match aver_rt::list_uncons(&__list_subject) {
                                        Some((xs, __pat4)) => {
                                            let __list_subject = __pat4;
                                            if __list_subject.is_empty() {
                                                aver_rt::AverList::from_array([
                                                    x.clone(),
                                                    xs.clone(),
                                                ])
                                            } else {
                                                aver_rt::AverList::empty()
                                            }
                                        }
                                        None => aver_rt::AverList::empty(),
                                    }
                                }
                                None => aver_rt::AverList::empty(),
                            }
                        }
                    } else {
                        if &*__dispatch_subject == "Vector.fromList" {
                            {
                                let __list_subject = __pat2;
                                match aver_rt::list_uncons(__list_subject) {
                                    Some((xs, __pat5)) => {
                                        let __list_subject = __pat5;
                                        if __list_subject.is_empty() {
                                            aver_rt::AverList::prepend_owned(
                                                xs.clone(),
                                                aver_rt::AverList::empty(),
                                            )
                                        } else {
                                            aver_rt::AverList::empty()
                                        }
                                    }
                                    None => aver_rt::AverList::empty(),
                                }
                            }
                        } else {
                            aver_rt::AverList::empty()
                        }
                    }
                }
            }
            crate::proof_kernel::aver_generated::kernel::term::Term__view::TRec(__fs_fields) => {
                let fs = &__fs_fields.1;
                crate::proof_kernel::aver_generated::kernel::structural::fieldValues(fs)
            }
            _ => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn visits(
    ts @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
) -> aver_rt::AverList<Visit> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = ts;
        match aver_rt::list_uncons(__list_subject) {
            Some((t, rest)) => aver_rt::AverList::prepend_owned(
                crate::proof_kernel::aver_generated::kernel::structural::Visit {
                    term: crate::proof_kernel::aver_generated::kernel::structural::view(t.clone()),
                    strict: true,
                },
                crate::proof_kernel::aver_generated::kernel::structural::visits(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

#[inline(always)]
pub fn equalTo(
    at @ _: &Visit,
    es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn>,
) -> aver_rt::AverList<Visit> {
    let mut __hold1: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn>;
    let mut es @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Eqn> = es;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = es;
            match aver_rt::list_uncons(__list_subject) {
                Some((e, rest)) => {
                    let __subject = (
                        (at.term
                            == crate::proof_kernel::aver_generated::kernel::structural::view(
                                e.lhs.clone(),
                            )),
                        (at.term
                            == crate::proof_kernel::aver_generated::kernel::structural::view(
                                e.rhs.clone(),
                            )),
                    );
                    match __subject {
                        (true, _) => {
                            return aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::structural::Visit { term: crate::proof_kernel::aver_generated::kernel::structural::view(e.rhs.clone()), strict: at.strict }, crate::proof_kernel::aver_generated::kernel::structural::equalTo(at, &rest));
                        }
                        (_, true) => {
                            return aver_rt::AverList::prepend_owned(crate::proof_kernel::aver_generated::kernel::structural::Visit { term: crate::proof_kernel::aver_generated::kernel::structural::view(e.lhs.clone()), strict: at.strict }, crate::proof_kernel::aver_generated::kernel::structural::equalTo(at, &rest));
                        }
                        _ => {
                            let __tco1 = rest;
                            __hold1 = __tco1;
                            es = &__hold1;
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
