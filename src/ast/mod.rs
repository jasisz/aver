pub mod shared;
pub mod types;
pub use shared::Shared;
pub mod unparse;
pub use types::Type;

/// Source line number (1-based). 0 = synthetic/unknown.
pub type SourceLine = usize;

/// A `bool` that compares as always-equal. Used for `last_use` annotations
/// on `Expr::Resolved` — metadata that should not affect AST equality
/// (same pattern as `Spanned` ignoring `line` in its `PartialEq`).
#[derive(Debug, Clone, Copy, Default)]
pub struct AnnotBool(pub bool);

impl PartialEq for AnnotBool {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl From<bool> for AnnotBool {
    fn from(b: bool) -> Self {
        Self(b)
    }
}

/// AST node with source location plus an optional inferred type.
///
/// Line-agnostic equality: two `Spanned` values are equal iff their inner
/// nodes are equal, regardless of line or attached type. The type slot is a
/// `OnceLock<Type>` populated by the type checker; backends that have not
/// been migrated to consume it stay agnostic and continue inferring locally.
/// `OnceLock` (rather than `OnceCell`) keeps `Spanned` `Sync`, which matters
/// because parts of the AST live behind `Arc` and cross thread boundaries
/// (e.g. parallel verify execution, REPL background tasks).
#[derive(Debug)]
pub struct Spanned<T> {
    pub node: T,
    pub line: SourceLine,
    pub ty: std::sync::OnceLock<Shared<Type>>,
    /// The call is written `lazy f(…)` (see `docs/language.md`, "Deferred
    /// calls"). Only the parser sets it, only on a call, and only the Rust
    /// backend acts on it; everywhere else the call is an ordinary one. A
    /// pass that rebuilds the node and drops the mark makes the call eager,
    /// which changes how fast the program runs, never what it computes.
    pub lazy: Lazy,
}

/// How a call is marked deferred (see [`Spanned::lazy`]).
#[derive(Debug, Clone, Default, PartialEq)]
pub enum Lazy {
    #[default]
    Not,
    /// `lazy f(…)`.
    Deferred,
    /// `lazy f(…) knowing f.law(…)`.
    Knowing(Shared<Knowing>),
}

impl Lazy {
    pub fn is_deferred(&self) -> bool {
        !matches!(self, Lazy::Not)
    }

    pub fn knowing(&self) -> Option<&Knowing> {
        match self {
            Lazy::Knowing(knowing) => Some(knowing),
            _ => None,
        }
    }
}

/// `knowing f.law(x…)` after `lazy f(…)` (see `docs/language.md`,
/// "Deferred calls that know a value"): the law of `f` that gives the value
/// of one projection of the call's result, and the values of its givens, in
/// the law's order.
#[derive(Debug, Clone, PartialEq)]
pub struct Knowing {
    pub law: String,
    pub givens: Vec<Spanned<Expr>>,
}

// `OnceLock` does not derive `Clone` (the cell is invariant over `T`), so the
// inner type is cloned manually.
impl<T: Clone> Clone for Spanned<T> {
    fn clone(&self) -> Self {
        let ty = match self.ty.get() {
            Some(t) => std::sync::OnceLock::from(t.clone()),
            None => std::sync::OnceLock::new(),
        };
        Self {
            node: self.node.clone(),
            line: self.line,
            ty,
            lazy: self.lazy.clone(),
        }
    }
}

impl<T: PartialEq> PartialEq for Spanned<T> {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.node == other.node
    }
}

impl<T> Spanned<T> {
    pub fn new(node: T, line: SourceLine) -> Self {
        Self {
            node,
            line,
            ty: std::sync::OnceLock::new(),
            lazy: Lazy::Not,
        }
    }

    /// Create a Spanned with line=0 (synthetic/generated AST, no source location).
    pub fn bare(node: T) -> Self {
        Self::new(node, 0)
    }

    /// Record the inferred type for this node. No-op if a type is already set
    /// (later inference passes must not contradict the first one).
    pub fn set_ty(&self, ty: Type) {
        let _ = self.ty.set(Shared::new(ty));
    }

    /// Record a type another node already carries, sharing it.
    pub fn set_ty_shared(&self, ty: &Shared<Type>) {
        let _ = self.ty.set(ty.clone());
    }

    /// Inferred type for this node, if the type checker has visited it.
    pub fn ty(&self) -> Option<&Type> {
        self.ty.get().map(|t| &**t)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Literal {
    Int(i64),
    /// An integer literal whose magnitude does not fit `i64`. Aver's `Int` is
    /// arbitrary-precision (ℤ) at runtime, so such a literal is kept as its
    /// decimal digit string (unsigned magnitude — any sign is the surrounding
    /// negation/subtraction, exactly as for `Int`) and lowered to the same
    /// arbitrary-precision construction `Int.n("…")` uses on every backend.
    /// Small literals stay `Int(i64)` so the common path is byte-identical.
    BigInt(String),
    Float(f64),
    Str(String),
    Bool(bool),
    Unit,
}

/// Constructor-spelling predicate, shared by the surface parser and the HIR
/// resolver: a dotted name denotes a sum-type constructor exactly when its
/// last two segments both begin with an uppercase letter, so the tail spells
/// `Type.Variant`. Any number of module segments may precede it —
/// `Shade.Dark`, `Palette.Shade.Dark` and `Domain.Colour.Shade.Dark` are the
/// same constructor written from different distances.
///
/// Both consumers MUST share this one predicate. The parser applies it to
/// decide whether a dotted pattern is a constructor pattern; the resolver
/// applies it to decide whether a dotted expression is a constructor
/// reference rather than a chain of field accesses. A program the parser
/// accepts as a pattern and the resolver declines as an expression is the
/// shape where a module can pass `aver check` and then fail at run time.
pub fn dotted_name_spells_constructor(name: &str) -> bool {
    let mut tail = name.rsplit('.');
    let begins_uppercase = |segment: Option<&str>| segment.is_some_and(name_is_type_like);
    let variant = tail.next();
    let type_name = tail.next();
    begins_uppercase(variant) && begins_uppercase(type_name)
}

/// Whether a bare name segment is spelled like a type, module, namespace or
/// constructor: it begins with an uppercase letter. The leading `__` is the
/// compiler's namespace and does not take part in the decision, so the
/// items a lowering pass generates (`__LoopOutcome`, `__LoopRequest`) are
/// type-like exactly as their user-spelled counterparts are, and user code
/// may refer to them in type annotations, constructor calls and patterns.
/// A single leading underscore keeps its ordinary meaning (`_x` is a
/// discarded binder, not a type).
pub fn name_is_type_like(name: &str) -> bool {
    name.strip_prefix("__")
        .unwrap_or(name)
        .starts_with(char::is_uppercase)
}

/// Literal-divisor discharge predicate, shared by the typechecker and the
/// HIR resolver: `Int.div(a, K)` / `Int.mod(a, K)` type and lower as TOTAL
/// (plain `Int`, direct Euclidean division) exactly when the divisor `K` is
/// a syntactic nonzero integer literal — `2`, `-3` (a single unary minus
/// over a literal), or a `BigInt` literal (whose magnitude exceeds `i64`,
/// so it is nonzero by construction). Everything else — a `0` literal, a
/// double negation (`--5`), an identifier, a named constant, a constant
/// expression like `8 + 8` — keeps the `Result<Int, String>` path. The
/// boundary is deliberately syntactic: this is a typing rule for two
/// builtin callees, not a refinement system, and the typechecker stays
/// solver-free.
///
/// Both consumers MUST share this one predicate. Real pipelines resolve
/// without typechecking (`tests/eval_spec.rs` compiles straight from the
/// resolver), so the HIR rewrite cannot key on type stamps — a stamp-keyed
/// rewrite would fork semantics between checked and unchecked pipelines.
pub fn is_literal_nonzero_int_divisor(expr: &Spanned<Expr>) -> bool {
    fn is_nonzero_int_literal(node: &Expr) -> bool {
        match node {
            Expr::Literal(Literal::Int(k)) => *k != 0,
            // The lexer produces `BigInt` only when the magnitude overflows
            // `i64`, so a BigInt literal is never zero.
            Expr::Literal(Literal::BigInt(_)) => true,
            _ => false,
        }
    }
    match &expr.node {
        Expr::Neg(inner) => is_nonzero_int_literal(&inner.node),
        node => is_nonzero_int_literal(node),
    }
}

/// Literal-count discharge predicate for the two `Bits` operations that may
/// materialize a result proportional to their count: `Bits.shiftLeft(x, N)`
/// and `Bits.low(x, N)` type and lower as plain `Int` when `N` is a syntactic
/// non-negative integer literal no greater than the language's fixed
/// [`aver_rt::MAX_MATERIALIZED_BITS`] bound.
///
/// The two predicates differ in which literal they refuse, because the two
/// families are partial for different reasons. Division is undefined only at
/// `0`, so `-3` discharges it; a materializing bit count is refused below zero
/// and above the fixed bound, so `0` discharges (`Bits.low(x, 0)` is a
/// well-defined `0`) while `-3`, `536_870_913`, and every `BigInt` literal stay
/// on the catchable `Result` path.
///
/// Everything else — an identifier, a named constant, a constant expression
/// like `4 + 1`, a double negation — keeps `Result<Int, String>`. The
/// boundary is deliberately syntactic: this is a typing rule for three
/// builtin callees, not constant propagation, refinement inference or
/// dependent typing, and the typechecker stays solver-free.
///
/// Both consumers MUST share this one predicate, for the same reason the
/// divisor rule does: real pipelines resolve without typechecking, so the
/// HIR rewrite cannot key on type stamps.
pub fn is_literal_nonneg_int_count(expr: &Spanned<Expr>) -> bool {
    match &expr.node {
        Expr::Literal(Literal::Int(k)) => {
            *k >= 0 && (*k as u64) <= aver_rt::MAX_MATERIALIZED_BITS as u64
        }
        // A magnitude past `i64` necessarily exceeds the language's fixed
        // materialization bound; keep the catchable path.
        Expr::Literal(Literal::BigInt(_)) => false,
        _ => false,
    }
}

/// Whether `Int.to{Big,Little}Endian(value, width)` is statically total from
/// source syntax alone. Both operands must be literals: a valid width removes
/// only the allocation-bound error, while the unsigned value must separately
/// be proven to fit in exactly that many octets.
pub fn is_literal_total_int_endian_call(value: &Spanned<Expr>, width: &Spanned<Expr>) -> bool {
    let Expr::Literal(Literal::Int(width)) = &width.node else {
        return false;
    };
    if *width < 0 || (*width as u64) > aver_rt::MAX_FIXED_WIDTH_INT_OCTETS as u64 {
        return false;
    }
    let available_bits = (*width as u64) * 8;
    match &value.node {
        Expr::Literal(Literal::Int(value)) if *value >= 0 => {
            let required_bits = if *value == 0 {
                0
            } else {
                64 - (*value as u64).leading_zeros() as u64
            };
            required_bits <= available_bits
        }
        Expr::Literal(Literal::BigInt(value)) => {
            num_bigint::BigUint::parse_bytes(value.as_bytes(), 10)
                .is_some_and(|value| value.bits() <= available_bits)
        }
        _ => false,
    }
}

/// Literal discharge for `Bits.shiftRight(x, N)`. Right shift never grows its
/// result, so every syntactic non-negative integer literal is total — including
/// a `BigInt` count, which immediately returns the infinite sign tail.
pub fn is_literal_nonneg_shift_right_count(expr: &Spanned<Expr>) -> bool {
    matches!(
        &expr.node,
        Expr::Literal(Literal::Int(0..)) | Expr::Literal(Literal::BigInt(_))
    )
}

/// Literal discharge for `BranchPath.child(path, index)`. A branch index is
/// represented textually, so unlike allocation counts it has no host-sized
/// upper bound: every syntactic non-negative integer literal is total.
pub fn is_literal_branch_index(expr: &Spanned<Expr>) -> bool {
    matches!(
        &expr.node,
        Expr::Literal(Literal::Int(0..)) | Expr::Literal(Literal::BigInt(_))
    )
}

/// Literal discharge for `BranchPath.parse(text)`. The validator is repeated
/// here deliberately so the typechecker and resolver share one syntactic
/// decision even in pipelines that resolve without typechecking.
pub fn is_literal_branch_path(expr: &Spanned<Expr>) -> bool {
    let Expr::Literal(Literal::Str(raw)) = &expr.node else {
        return false;
    };
    raw.is_empty()
        || raw
            .split('.')
            .all(|segment| !segment.is_empty() && segment.bytes().all(|b| b.is_ascii_digit()))
}

/// Literal-size discharge for `Vector.new(N, fill)`. A syntactic integer
/// literal inside the portable element-materialization budget cannot hit the
/// builtin's value-level refusal, so it types and lowers as a plain `Vector<T>`.
/// Dynamic, negative, big-integer, and wider literals keep the catchable
/// `Result<Vector<T>, String>` path.
///
/// The element budget is lower than every backend's addressability ceiling.
/// It is intentionally not a byte estimate: Aver has no portable storage
/// layout for an arbitrary `T`.
pub fn is_literal_vector_size(expr: &Spanned<Expr>) -> bool {
    matches!(&expr.node, Expr::Literal(Literal::Int(n)) if *n >= 0 && (*n as u64) <= aver_rt::MAX_MATERIALIZED_VECTOR_ELEMENTS as u64)
}

/// Syntactic `Int` literal that fits the host capability transport, allowing
/// at most one unary minus. This is deliberately narrower than constant
/// folding: identifiers and arithmetic expressions stay on the catchable
/// `Result` path even when a human can see their value.
///
/// The one `BigInt` spelling admitted is `-9223372036854775808`: its unsigned
/// magnitude is one past `i64::MAX`, but applying the source-level negation
/// makes it exactly `i64::MIN`. Every other `BigInt` literal is outside the
/// portable capability boundary.
pub fn single_negation_i64_literal(expr: &Spanned<Expr>) -> Option<i64> {
    match &expr.node {
        Expr::Literal(Literal::Int(value)) => Some(*value),
        Expr::Neg(inner) => match &inner.node {
            Expr::Literal(Literal::Int(value)) => value.checked_neg(),
            Expr::Literal(Literal::BigInt(magnitude)) if magnitude == "9223372036854775808" => {
                Some(i64::MIN)
            }
            _ => None,
        },
        _ => None,
    }
}

/// Literal discharge for `Random.int(min, max)`. Both bounds must be
/// syntactic host-range integer literals and the inclusive interval must be
/// non-empty. The random effect still executes; only its unreachable `Err`
/// wrapper is discharged.
pub fn is_literal_random_int_range(min: &Spanned<Expr>, max: &Spanned<Expr>) -> bool {
    match (
        single_negation_i64_literal(min),
        single_negation_i64_literal(max),
    ) {
        (Some(min), Some(max)) => min <= max,
        _ => false,
    }
}

/// Literal discharge for `Time.sleep(ms)`. A syntactic non-negative duration
/// inside `i64` is accepted by every supported runtime lowering. The sleep
/// effect still executes (or is suppressed by replay); only argument
/// validation is removed from the source-level result.
pub fn is_literal_sleep_duration(ms: &Spanned<Expr>) -> bool {
    single_negation_i64_literal(ms).is_some_and(|ms| ms >= 0)
}

/// Syntactic value of an integer literal, allowing at most ONE unary minus:
/// `7` → `Some(7)`, `-7` → `Some(-7)`, `--7` / `x` / `3 + 4` → `None`.
/// A value past `i64` declines, so the predicate never depends on bignum
/// values, even inside an open interval (`n >= 0`). The one `BigInt`
/// spelling admitted is `-9223372036854775808`: its magnitude is one past
/// `i64::MAX`, but negated it is exactly `i64::MIN`, the low end of a
/// full-range refinement.
pub fn single_negation_int_literal(expr: &Spanned<Expr>) -> Option<i128> {
    fn plain(node: &Expr) -> Option<i128> {
        match node {
            Expr::Literal(lit) => int_literal_value(lit),
            _ => None,
        }
    }
    let value = match &expr.node {
        Expr::Neg(inner) => plain(&inner.node)?.checked_neg()?,
        node => plain(node)?,
    };
    i64::try_from(value).is_ok().then_some(value)
}

/// The value of an integer literal, a `BigInt` one included while it fits
/// `i128`; `None` for any other literal.
pub fn int_literal_value(lit: &Literal) -> Option<i128> {
    match lit {
        Literal::Int(k) => Some(i128::from(*k)),
        Literal::BigInt(digits) => digits.parse::<i128>().ok(),
        _ => None,
    }
}

/// Literal-list discharge predicate, shared by the typechecker and the HIR
/// resolver: the SYNTACTIC half of the "all-literal list argument" rule.
/// Returns the element values exactly when `expr` is a syntactic list
/// literal (`[…]`) whose every element is a plain integer literal with at
/// most one unary minus. An empty list literal returns an empty vector — it
/// satisfies any element-wise bound vacuously.
///
/// Declines for every other argument shape: an identifier, a call, a
/// `List.concat` / spread, an interpolated element, a `BigInt` literal, a
/// double negation. The boundary is deliberately syntactic and this
/// function is deliberately blind to WHICH refinement is being constructed
/// — the element bound comes from the derived refinement interval
/// (`crate::analysis::literal_refinement`), never from a hardcoded range.
///
/// Both consumers MUST share this one predicate. Real pipelines resolve
/// without typechecking (`tests/eval_spec.rs` compiles straight from the
/// resolver), so the HIR rewrite cannot key on type stamps — a stamp-keyed
/// rewrite would fork semantics between checked and unchecked pipelines.
pub fn literal_int_list_elements(expr: &Spanned<Expr>) -> Option<Vec<i128>> {
    let Expr::List(items) = &expr.node else {
        return None;
    };
    items.iter().map(single_negation_int_literal).collect()
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Eq,
    Neq,
    Lt,
    Gt,
    Lte,
    Gte,
}

#[derive(Debug)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub body: Shared<Spanned<Expr>>,
    /// Per-arm slot table for the pattern's bindings, in pattern order.
    /// Filled by the resolver pass; backend code reads from here
    /// instead of doing a name lookup, so two arms with the same
    /// binding name (e.g. `deadline` showing up in both `TaskCreated`
    /// and `DeadlineSet` with different field types) get separate
    /// slots without colliding in the function-level slot table.
    /// Wildcard-position bindings (`_`) are stored as `u16::MAX` and
    /// must never be read.
    pub binding_slots: std::sync::OnceLock<Vec<u16>>,
}

// `OnceLock` doesn't derive Clone (cell is invariant over T); copy
// the inner manually so the resolver's allocations survive the
// `Arc::make_mut` clones that happen during multimodule flatten.
impl Clone for MatchArm {
    fn clone(&self) -> Self {
        let binding_slots = std::sync::OnceLock::new();
        if let Some(v) = self.binding_slots.get() {
            let _ = binding_slots.set(v.clone());
        }
        Self {
            pattern: self.pattern.clone(),
            body: self.body.clone(),
            binding_slots,
        }
    }
}

impl PartialEq for MatchArm {
    fn eq(&self, other: &Self) -> bool {
        self.pattern == other.pattern && self.body == other.body
    }
}

impl MatchArm {
    /// Build a fresh arm with no binding-slot stamp yet — resolver
    /// fills `binding_slots` after slot allocation. Use this from any
    /// site that synthesises an arm (parser, AST rewrites, effect
    /// lifting, tests).
    pub fn new(pattern: Pattern, body: Spanned<Expr>) -> Self {
        Self {
            pattern,
            body: crate::ast::Shared::new(body),
            binding_slots: std::sync::OnceLock::new(),
        }
    }

    pub fn new_boxed(pattern: Pattern, body: Box<Spanned<Expr>>) -> Self {
        Self {
            pattern,
            body: crate::ast::Shared::from(body),
            binding_slots: std::sync::OnceLock::new(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Pattern {
    Wildcard,
    Literal(Literal),
    Ident(String),
    /// Empty list pattern: `[]`
    EmptyList,
    /// Cons-like list pattern: `[head, ..tail]`
    Cons(String, String),
    /// Tuple pattern: `(a, b)` / `(_, x)` / nested tuples.
    Tuple(Vec<Pattern>),
    /// Constructor pattern: fully-qualified name + list of binding names.
    /// Built-ins: Result.Ok(x), Result.Err(x), Option.Some(x), Option.None.
    /// User-defined: Shape.Circle(r), Shape.Rect(w, h), Shape.Point.
    Constructor(String, Vec<String>),
    /// Constructor pattern with at least one field that is not a plain
    /// binder: `Option.Some(0)`, `Result.Ok("x")`, `Pair.Of(1, x)`,
    /// `Option.Some(Option.Some(y))`. A constructor whose fields are all
    /// binders or `_` stays [`Pattern::Constructor`], except empty
    /// parentheses (`Shape.Rect()`): those are this form with no fields,
    /// so they stay apart from the bare `Shape.Rect`.
    ///
    /// Source-level only: the front door checks the match as written
    /// and then compiles it into nested flat matches
    /// (`crate::ir::nested_patterns`), so no backend, proof exporter or
    /// later pass ever sees this form.
    ConstructorNested(String, Vec<Pattern>),
    /// General list pattern: `[a, b]`, `[a, b, ..rest]`, `[0, ..rest]`,
    /// `[Option.Some(x), ..rest]`, `[..rest]`. `rest` is the binder after
    /// `..` (`_` allowed); `None` means the list has exactly
    /// `items.len()` elements. `[]` stays [`Pattern::EmptyList`] and
    /// `[head, ..tail]` with two binders stays [`Pattern::Cons`].
    ///
    /// Source-level only, like [`Pattern::ConstructorNested`].
    List {
        items: Vec<Pattern>,
        rest: Option<String>,
    },
}

impl Pattern {
    /// Every name this pattern spells in a binder position, in source
    /// order and at any depth — `_` included wherever the flat forms
    /// store it as a name, exactly as the per-form walks always did.
    pub fn binder_names(&self) -> Vec<&str> {
        let mut out = Vec::new();
        self.push_binder_names(&mut out);
        out
    }

    fn push_binder_names<'a>(&'a self, out: &mut Vec<&'a str>) {
        match self {
            Pattern::Wildcard | Pattern::Literal(_) | Pattern::EmptyList => {}
            Pattern::Ident(name) => out.push(name),
            Pattern::Cons(head, tail) => out.extend([head.as_str(), tail.as_str()]),
            Pattern::Constructor(_, names) => out.extend(names.iter().map(String::as_str)),
            Pattern::Tuple(items) | Pattern::ConstructorNested(_, items) => {
                items.iter().for_each(|item| item.push_binder_names(out))
            }
            Pattern::List { items, rest } => {
                items.iter().for_each(|item| item.push_binder_names(out));
                if let Some(rest) = rest {
                    out.push(rest);
                }
            }
        }
    }

    /// True for the source-level forms the front door compiles away
    /// ([`Pattern::ConstructorNested`], [`Pattern::List`]), anywhere
    /// inside this pattern.
    pub fn has_nested_form(&self) -> bool {
        match self {
            Pattern::ConstructorNested(_, _) | Pattern::List { .. } => true,
            Pattern::Tuple(items) => items.iter().any(Pattern::has_nested_form),
            Pattern::Wildcard
            | Pattern::Literal(_)
            | Pattern::Ident(_)
            | Pattern::EmptyList
            | Pattern::Cons(_, _)
            | Pattern::Constructor(_, _) => false,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum StrPart {
    Literal(String),
    Parsed(Shared<Spanned<Expr>>),
}

/// Data for a tail-call expression.
#[derive(Debug, Clone, PartialEq)]
pub struct TailCallData {
    /// Target function name (self or mutual-recursive peer).
    pub target: String,
    /// Arguments to pass.
    pub args: Vec<Spanned<Expr>>,
}

impl TailCallData {
    pub fn new(target: String, args: Vec<Spanned<Expr>>) -> Self {
        Self { target, args }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Expr {
    Literal(Literal),
    Ident(String),
    Attr(Shared<Spanned<Expr>>, String),
    FnCall(Shared<Spanned<Expr>>, Shared<Vec<Spanned<Expr>>>),
    BinOp(BinOp, Shared<Spanned<Expr>>, Shared<Spanned<Expr>>),
    /// Unary numeric negation: `-x`. Operand must be numeric (`Int` or
    /// `Float`); result is the same type. Used to be desugared in the
    /// parser to `BinOp(Sub, Literal(Int(0)), x)`, which loses the IEEE
    /// `-0.0` sign bit on `Float` operands and produces an `Int`/`Float`
    /// mixed `BinOp` that backends had to recognise with pattern hacks.
    Neg(Shared<Spanned<Expr>>),
    Match {
        subject: Shared<Spanned<Expr>>,
        arms: Shared<Vec<MatchArm>>,
    },
    Constructor(String, Option<Shared<Spanned<Expr>>>),
    ErrorProp(Shared<Spanned<Expr>>),
    InterpolatedStr(Vec<StrPart>),
    List(Shared<Vec<Spanned<Expr>>>),
    Tuple(Shared<Vec<Spanned<Expr>>>),
    /// Map literal: `{"a" => 1, "b" => 2}`
    MapLiteral(Shared<Vec<(Spanned<Expr>, Spanned<Expr>)>>),
    /// Record creation: `User(name = "Alice", age = 30)`
    RecordCreate {
        type_name: String,
        fields: Shared<Vec<(String, Spanned<Expr>)>>,
    },
    /// Record update: `User.update(base, field = newVal, ...)`
    RecordUpdate {
        type_name: String,
        base: Shared<Spanned<Expr>>,
        updates: Shared<Vec<(String, Spanned<Expr>)>>,
    },
    /// Tail-position call to a function in the same SCC (self or mutual recursion).
    /// Produced by the TCO transform pass before type-checking.
    /// Reuse info is populated by `ir::reuse::annotate_program_reuse`.
    TailCall(Box<TailCallData>),
    /// Independent product: `(a, b, c)!` or `(a, b, c)?!`.
    /// Elements are independent effectful expressions evaluated with no guaranteed order.
    /// `unwrap=true` (`?!`): all elements must be Result; unwraps Ok values, propagates first Err.
    /// `unwrap=false` (`!`): returns raw tuple of results.
    /// Produces a replay group (effects matched by branch_path + effect_occurrence + type + args).
    IndependentProduct(Shared<Vec<Spanned<Expr>>>, bool),
    /// Compiled variable lookup: `env[last][slot]` — O(1) instead of HashMap scan.
    /// Produced by the resolver pass for locals inside function bodies.
    /// `last_use` is set by `ir::last_use` — when true, this is the final
    /// reference to this slot and backends can move instead of copy.
    Resolved {
        slot: u16,
        name: String,
        last_use: AnnotBool,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub enum Stmt {
    Binding(String, Option<String>, Spanned<Expr>),
    Expr(Spanned<Expr>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum FnBody {
    Block(Vec<Stmt>),
}

impl FnBody {
    pub fn from_expr(expr: Spanned<Expr>) -> Self {
        Self::Block(vec![Stmt::Expr(expr)])
    }

    pub fn stmts(&self) -> &[Stmt] {
        match self {
            Self::Block(stmts) => stmts,
        }
    }

    pub fn stmts_mut(&mut self) -> &mut Vec<Stmt> {
        match self {
            Self::Block(stmts) => stmts,
        }
    }

    pub fn tail_expr(&self) -> Option<&Spanned<Expr>> {
        match self.stmts().last() {
            Some(Stmt::Expr(expr)) => Some(expr),
            _ => None,
        }
    }

    pub fn tail_expr_mut(&mut self) -> Option<&mut Spanned<Expr>> {
        match self.stmts_mut().last_mut() {
            Some(Stmt::Expr(expr)) => Some(expr),
            _ => None,
        }
    }
}

// Unsharing. Children are `Shared`, so a cloned tree shares its nodes with
// the original, and with them the cells the type checker and the resolver
// write through `&` (`Spanned::ty`, `MatchArm::binding_slots`). A tree that
// is about to be checked on its own, apart from the original, is unshared
// first: every node is copied, keeping the stamps already set, as cloning
// did when children were boxed. The matches are exhaustive on purpose, so a
// new kind of child cannot be missed.

impl Spanned<Expr> {
    /// Copy every node under this one that another tree still holds.
    pub fn unshare(&mut self) {
        self.node.unshare();
    }
}

impl Expr {
    /// Copy every child node that another tree still holds.
    pub fn unshare(&mut self) {
        match self {
            Expr::Literal(_) | Expr::Ident(_) | Expr::Resolved { .. } => {}
            Expr::Attr(e, _) | Expr::Neg(e) | Expr::ErrorProp(e) => e.unshare(),
            Expr::Constructor(_, arg) => {
                if let Some(e) = arg {
                    e.unshare();
                }
            }
            Expr::FnCall(f, args) => {
                f.unshare();
                args.iter_mut().for_each(Spanned::unshare);
            }
            Expr::BinOp(_, a, b) => {
                a.unshare();
                b.unshare();
            }
            Expr::Match { subject, arms } => {
                subject.unshare();
                for arm in arms.iter_mut() {
                    arm.body.unshare();
                }
            }
            Expr::InterpolatedStr(parts) => {
                for part in parts {
                    match part {
                        StrPart::Literal(_) => {}
                        StrPart::Parsed(e) => e.unshare(),
                    }
                }
            }
            Expr::List(items) | Expr::Tuple(items) | Expr::IndependentProduct(items, _) => {
                items.iter_mut().for_each(Spanned::unshare);
            }
            Expr::MapLiteral(entries) => {
                for (k, v) in entries.iter_mut() {
                    k.unshare();
                    v.unshare();
                }
            }
            Expr::RecordCreate { fields, .. } => {
                for (_, e) in fields.iter_mut() {
                    e.unshare();
                }
            }
            Expr::RecordUpdate { base, updates, .. } => {
                base.unshare();
                for (_, e) in updates.iter_mut() {
                    e.unshare();
                }
            }
            Expr::TailCall(data) => data.args.iter_mut().for_each(Spanned::unshare),
        }
    }
}

impl Stmt {
    /// Copy every node under this statement that another tree still holds.
    pub fn unshare(&mut self) {
        match self {
            Stmt::Binding(_, _, e) | Stmt::Expr(e) => e.unshare(),
        }
    }
}

impl VerifyGiven {
    fn unshare(&mut self) {
        match &mut self.domain {
            VerifyGivenDomain::IntRange { .. } => {}
            VerifyGivenDomain::Explicit(values) => values.iter_mut().for_each(Spanned::unshare),
        }
    }
}

impl VerifyBlock {
    /// Copy every node under this block that another tree still holds.
    pub fn unshare(&mut self) {
        let VerifyBlock {
            fn_name: _,
            process_verification: _,
            line: _,
            cases,
            case_spans: _,
            case_ids: _,
            case_givens,
            case_hostile_origins: _,
            case_hostile_profiles: _,
            case_reverse_order: _,
            kind,
            trace: _,
            cases_givens,
        } = self;
        for (l, r) in cases {
            l.unshare();
            r.unshare();
        }
        for (_, e) in case_givens.iter_mut().flatten() {
            e.unshare();
        }
        cases_givens.iter_mut().for_each(VerifyGiven::unshare);
        match kind {
            VerifyKind::Cases => {}
            VerifyKind::Law(law) => {
                let VerifyLaw {
                    name: _,
                    givens,
                    when,
                    because,
                    using: _,
                    induction: _,
                    by_plan: _,
                    shrinks,
                    lhs,
                    rhs,
                    sample_guards,
                } = &mut **law;
                givens.iter_mut().for_each(VerifyGiven::unshare);
                when.iter_mut().for_each(Spanned::unshare);
                because.iter_mut().for_each(Spanned::unshare);
                shrinks.iter_mut().flatten().for_each(Spanned::unshare);
                lhs.unshare();
                rhs.unshare();
                sample_guards.iter_mut().for_each(Spanned::unshare);
            }
        }
    }
}

impl TopLevel {
    /// A copy of this item that shares no node with it, for a check that
    /// must stamp its own copy: stamps already set are kept.
    pub fn unshared(&self) -> TopLevel {
        let mut item = self.clone();
        match &mut item {
            TopLevel::FnDef(fd) => std::sync::Arc::make_mut(&mut fd.body)
                .stmts_mut()
                .iter_mut()
                .for_each(Stmt::unshare),
            TopLevel::Verify(vb) => vb.unshare(),
            TopLevel::Stmt(s) => s.unshare(),
            TopLevel::Module(_)
            | TopLevel::Decision(_)
            | TopLevel::TypeDef(_)
            | TopLevel::Capability(_) => {}
        }
        item
    }
}

/// Compile-time resolution metadata for a function body.
/// Produced by `resolver::resolve_fn` — maps local variable names to slot indices
/// so the VM can use `Vec<Value>` instead of `HashMap` lookups.
#[derive(Debug, Clone, PartialEq)]
pub struct FnResolution {
    /// Total number of local slots needed (params + bindings in body).
    pub local_count: u16,
    /// Map from local variable name → slot index in the local `Slots` frame.
    ///
    /// Last allocation per name wins on collision, so a pattern binder
    /// that reuses a statement binding's spelling owns the entry.
    /// Consumers that need a *specific* binding's slot must not go
    /// through this map: pattern binders live in
    /// `MatchArm::binding_slots`, statement bindings in
    /// `stmt_binding_slots`.
    pub local_slots: std::sync::Arc<std::collections::HashMap<String, u16>>,
    /// Slot of each fn-body statement binding, in source order —
    /// one entry per `Stmt::Binding`, `u16::MAX` for a discarded
    /// `_` binding (which claims no slot). This is the identity
    /// the MIR statement-chain lowering and the alias pass read;
    /// looking the slot up by name in `local_slots` instead
    /// resolves to a later same-named pattern binder's slot
    /// (issue #948).
    ///
    /// CONTRACT (consumer side): zip positionally against the
    /// body's `Stmt::Binding`s and check the list drains exactly —
    /// a leftover means statements were added, removed, or
    /// reordered after resolution without rebuilding this table,
    /// and every zip may have paired a binding with a neighbor's
    /// slot.
    pub stmt_binding_slots: std::sync::Arc<Vec<u16>>,
    /// Aver type per slot index. Length == `local_count`. Built post-
    /// typecheck so each entry pulls from the matching `Spanned::ty()`
    /// stamp on the producer expression, plus pattern-binding shape
    /// rules (`Result.Ok` → T, `Cons head` → list element, tuple item
    /// → tuple element, …). Backends that need a typed local table
    /// (the wasm-gc lowering uses one to declare each `local` with a
    /// concrete `ValType`) consume this directly instead of re-deriving
    /// the same information from patterns.
    ///
    /// Default `Type::Invalid` for unreachable / unstamped slots — every
    /// real binding gets overwritten during the slot-types pass, so an
    /// `Invalid` reaching the backend means the slot was never the
    /// target of a binding (resolver counted but no expression
    /// produced into it; usually a wildcard slot the backend skips).
    pub local_slot_types: std::sync::Arc<Vec<Type>>,
    /// Whether each slot may share an arena entry with another slot.
    /// Length == `local_count`. Set by `ir::alias::annotate_program_alias_slots`
    /// post-`last_use`. Backends that have a `mem::take`-style fast path
    /// for `Vector.set` / `Map.set` (the VM's `CALL_BUILTIN_OWNED` mask
    /// plus the fused `VECTOR_SET_OR_KEEP`) must NOT take the fast path
    /// on a flagged slot — rewriting the shared arena entry would
    /// mutate the other binding too. Wasm-gc may use it to skip
    /// clone-on-write when the slot is provably non-aliased; otherwise
    /// it falls back to `array.copy` + `array.set` on the copy.
    ///
    /// Default `false` for slots the analysis hasn't reached (anything
    /// pre-`last_use`, REPL, partial pipelines), which is the safe-but-
    /// slow choice everywhere except the VM fast path.
    pub aliased_slots: std::sync::Arc<Vec<bool>>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct FnDef {
    pub name: String,
    pub line: usize,
    pub params: Vec<(String, String)>,
    pub return_type: String,
    pub effects: Vec<Spanned<String>>,
    pub desc: Option<String>,
    pub body: std::sync::Arc<FnBody>,
    /// `None` for unresolved (REPL, module loading).
    pub resolution: Option<FnResolution>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Module {
    pub name: String,
    pub line: usize,
    pub depends: Vec<String>,
    pub exposes: Vec<String>,
    pub exposes_opaque: Vec<String>,
    pub exposes_line: Option<usize>,
    pub intent: String,
    /// Module-level effect surface declaration. `None` is legacy/mixed
    /// (no enforcement, soft warning emitted by `aver check`); `Some([])`
    /// is explicit pure; `Some([...])` is a declared boundary — every
    /// function's `! [...]` must be a subset (namespace-level entry like
    /// `Disk` admits any `Disk.*` method).
    pub effects: Option<Vec<String>>,
    pub effects_line: Option<usize>,
    /// `kind = capability` in the module header. `None` is an
    /// ordinary module. The value is stored verbatim and read only
    /// by the refusal in `types::checker`; nothing downstream
    /// branches on it yet.
    pub kind: Option<String>,
    pub kind_line: Option<usize>,
    /// Mandatory semantic class for a capability module: `pure` or
    /// `effectful`. Ordinary modules carry `None`.
    pub semantics: Option<String>,
    pub semantics_line: Option<usize>,
    /// Compiler-owned descriptions of exposed yielding functions removed by
    /// lowering. Importers use these signatures only to compose protocols;
    /// no source function or runtime callable is reconstructed from a name.
    pub yield_protocols: Vec<crate::yield_lowering::ProcessExport>,
    /// Independently retained source definitions before process lowering,
    /// including private helpers. These are proof metadata, never callable
    /// declarations or additions to the module's export surface.
    pub yield_sources: Vec<FnDef>,
    /// Compiler-owned: the processes the front door derived for this module,
    /// each with why it is one, whether their lowering succeeded or not. An
    /// importer reads it to tell a call into a process from a plain call.
    pub processes: Vec<(String, String)>,
    /// `answers [Wire, Pool]` in the header: the capabilities this module
    /// answers inside the turn, one function per operation over one state.
    /// Empty for every other module.
    pub answers: Vec<String>,
    pub answers_line: Option<usize>,
    /// `plans [openByLength]` in the header: this module is a plans module,
    /// whose listed functions are proof plans a law names with `by`. `None`
    /// for every other module. A plans module is pure, never part of a
    /// program, and only another plans module may depend on it.
    pub plans: Option<Vec<String>>,
    pub plans_line: Option<usize>,
    /// `process peer seated by Sockets.peers` declarations written in this
    /// module: a process taking one key, seated once per key the named pure
    /// function of an answer module's state lists.
    pub seatings: Vec<ProcessSeating>,
}

/// `process peer seated by Sockets.peers`: the loop seats one instance of the
/// yielding function `process` per key that `by` returns for the state of
/// the answer module it belongs to.
#[derive(Debug, Clone, PartialEq)]
pub struct ProcessSeating {
    pub process: String,
    /// Module-qualified function, e.g. `Sockets.peers`.
    pub by: String,
    pub line: usize,
}

/// A declaration that only a capability module may carry. Both forms
/// live under a single [`TopLevel`] variant on purpose: three variants
/// would triple the match-site audit surface for no gain, and both
/// forms are refused by the same rule today.
#[derive(Debug, Clone, PartialEq)]
pub enum CapabilityItem {
    /// `resource ConnectionToken` — a provider-owned value with no Aver
    /// representation. Distinct from `exposes opaque [T]`, which hides a
    /// representation that exists inside the module.
    Resource { name: String, line: usize },
    /// `operation open(host: String, port: Int) -> Result<T, E>` with
    /// an indented block of `name = value` attributes.
    Operation(Operation),
}

impl CapabilityItem {
    pub fn name(&self) -> &str {
        match self {
            CapabilityItem::Resource { name, .. } => name,
            CapabilityItem::Operation(op) => &op.name,
        }
    }

    pub fn line(&self) -> usize {
        match self {
            CapabilityItem::Resource { line, .. } => *line,
            CapabilityItem::Operation(op) => op.line,
        }
    }

    /// The word that introduces the declaration, for diagnostics.
    pub fn keyword(&self) -> &'static str {
        match self {
            CapabilityItem::Resource { .. } => "resource",
            CapabilityItem::Operation(_) => "operation",
        }
    }
}

/// A boundary operation: a signature with no body, plus the model
/// attributes a proof binds to. Attribute values are stored as written
/// — no admissibility rule is applied at this stage.
#[derive(Debug, Clone, PartialEq)]
pub struct Operation {
    pub name: String,
    pub line: usize,
    /// `operation poll<K>(...)` — the key type one builtin operation is
    /// generic over, the way `Map` is generic over its key. Empty for every
    /// ordinary operation, and only a capability this compiler ships may
    /// declare one: a program writes concrete types.
    pub type_params: Vec<String>,
    pub params: Vec<(String, String)>,
    pub return_type: String,
    pub desc: Option<String>,
    /// `oracle = <ident>`.
    pub oracle: Option<String>,
    /// `replay = <ident>`.
    pub replay: Option<String>,
    /// `hostile = [a, b]`.
    pub hostile: Vec<String>,
    /// `unmodelled = [a, b]`.
    pub unmodelled: Vec<String>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum VerifyGivenDomain {
    /// Integer range domain in verify law: `1..50` (inclusive).
    IntRange { start: i64, end: i64 },
    /// Explicit domain values in verify law: `[v1, v2, ...]`.
    Explicit(Vec<Spanned<Expr>>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct VerifyGiven {
    pub name: String,
    pub type_name: String,
    pub domain: VerifyGivenDomain,
}

#[derive(Debug, Clone, PartialEq)]
pub struct VerifyLaw {
    pub name: String,
    pub givens: Vec<VerifyGiven>,
    /// Optional precondition for the law template, written as `when <bool-expr>`.
    pub when: Option<Spanned<Expr>>,
    /// Ordered Bool explanations to prove under the law's original guard.
    pub because: Vec<Spanned<Expr>>,
    /// Explicit law dependencies; `None` retains automatic selection.
    pub using: Option<Vec<String>>,
    /// The given an `induction x` line names: the one induction along the
    /// law's function follows when the claim passes it several.
    pub induction: Option<String>,
    /// The proof plan a `by Module.plan` line names: the plan writes the
    /// law's whole proof and the kernel checks it.
    pub by_plan: Option<String>,
    /// An explicit lexicographic termination measure. `Some` distinguishes
    /// an `ends` law from an ordinary equality law; the entries are written
    /// after `shrinks`, in source order.
    pub shrinks: Option<Vec<Spanned<Expr>>>,
    /// Template assertion from source before given-domain expansion.
    pub lhs: Spanned<Expr>,
    pub rhs: Spanned<Expr>,
    /// Per-sample substituted guards for `when`, aligned with `VerifyBlock.cases`.
    pub sample_guards: Vec<Spanned<Expr>>,
}

/// Source range for AST nodes that need location tracking.
/// Used by verify case spans: `cases[i] <-> case_spans[i]`.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct SourceSpan {
    pub line: usize,
    pub col: usize,
    pub end_line: usize,
    pub end_col: usize,
}

#[derive(Debug, Clone, PartialEq)]
pub enum VerifyKind {
    Cases,
    Law(Box<VerifyLaw>),
}

/// Compiler-owned routing for a process case, never parsed from source.
#[derive(Debug, Clone, PartialEq)]
pub struct ProcessVerification {
    pub source_fn_name: String,
    /// The generated request dispatcher; its operation calls require test
    /// stubs, not a live provider package.
    pub driver: String,
}

/// Identity assigned at parse time, before verify blocks can be merged.
/// A module scope completes this identity when used across a whole program.
/// Expanded given samples have distinct indices even when their spans coincide.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct VerifyCaseId {
    pub block_line: usize,
    pub case_index: usize,
    /// A law explanation is a separate obligation over the same sample.
    pub explanation_index: Option<usize>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct VerifyBlock {
    pub fn_name: String,
    /// The source function when lowering redirects cases through a generated
    /// process driver. Execution uses `fn_name`; reports and budgets use this.
    pub process_verification: Option<ProcessVerification>,
    pub line: usize,
    pub cases: Vec<(Spanned<Expr>, Spanned<Expr>)>,
    pub case_spans: Vec<SourceSpan>,
    /// Parallel to `cases`; absent for synthetic cases without source identity.
    pub case_ids: Vec<Option<VerifyCaseId>>,
    /// Per-case `given` bindings after domain expansion. Populated for
    /// both law-form and cases-form verify blocks.
    pub case_givens: Vec<Vec<(String, Spanned<Expr>)>>,
    /// Parallel to `cases`: `true` when the case was injected by
    /// `aver verify --hostile` (boundary-value expansion of a law's
    /// `given` clause), `false` for cases the user wrote directly.
    /// Empty under non-hostile runs; the renderer uses this to label
    /// failures as "outside declared given — encode as `when` if
    /// precondition" when they only fail under the hostile expansion.
    pub case_hostile_origins: Vec<bool>,
    /// Parallel to `cases`: per-case hostile effect-profile assignment
    /// for `--hostile` mode. Each inner Vec lists `(method, profile)`
    /// pairs (e.g. `("Time.now", "frozen")`) that the runner installs
    /// as oracle stubs before running the case, alongside any user-given
    /// stubs. Empty inner Vec for cases that aren't effect-hostile-
    /// expanded (declared, value-hostile-only, or fns without applicable
    /// classified effects). All entries empty under non-hostile runs.
    pub case_hostile_profiles: Vec<Vec<(String, String)>>,
    /// Parallel to `cases`: `true` when `aver verify --hostile` has
    /// injected a reverse-order twin of an earlier case. The twin
    /// shares LHS/RHS/given/profile with its forward sibling — only
    /// the execution order of independent-product branches
    /// (`(a, b)!` lowers to `CALL_PAR`) is flipped. A pure law claims
    /// its branches are independent, so the twin must produce the
    /// same result; divergence proves the claim doesn't hold under
    /// the stub map and surfaces as `verify-hostile-order-mismatch`.
    /// All entries `false` under non-hostile runs.
    pub case_reverse_order: Vec<bool>,
    pub kind: VerifyKind,
    /// Oracle v1: `trace` keyword enables trace-aware assertions
    /// (`.trace.*`, `.result`, event literals in `.contains` / match
    /// patterns). Without it, a law checks only the return value, so
    /// adding a debug print does not break proofs that do not care
    /// about traces.
    pub trace: bool,
    /// `given` clauses declared at the top of a cases-form block. Law-form
    /// stores its givens inside `VerifyKind::Law`; cases-form doesn't have
    /// that wrapper, so this field carries them for value-domain expansion
    /// and verify-time operation-stub mappings. Empty for law-form blocks.
    pub cases_givens: Vec<VerifyGiven>,
}

impl VerifyBlock {
    /// Unknown provenance (including regenerated hostile samples) fails closed.
    /// Trace checks are runtime-only and never supply proof ground truth.
    pub fn source_case_id(&self, index: usize) -> Option<VerifyCaseId> {
        if self.trace || self.case_ids.len() != self.cases.len() {
            return None;
        }
        self.case_ids.get(index).copied().flatten()
    }

    /// Compiler-owned helpers that exist only to execute this process case.
    pub fn process_driver_names(&self) -> impl Iterator<Item = &str> {
        self.process_verification
            .iter()
            .flat_map(|process| [self.fn_name.as_str(), process.driver.as_str()])
    }

    pub fn source_name(&self) -> &str {
        self.process_verification
            .as_ref()
            .map_or(&self.fn_name, |process| &process.source_fn_name)
    }

    /// Construct a VerifyBlock with default (zero) spans for each case.
    /// Use when source location tracking is not needed (codegen, tests).
    pub fn new_unspanned(
        fn_name: String,
        line: usize,
        cases: Vec<(Spanned<Expr>, Spanned<Expr>)>,
        kind: VerifyKind,
    ) -> Self {
        let case_spans = vec![SourceSpan::default(); cases.len()];
        let case_hostile_origins = vec![false; cases.len()];
        let case_hostile_profiles = vec![Vec::new(); cases.len()];
        let case_reverse_order = vec![false; cases.len()];
        Self {
            fn_name,
            process_verification: None,
            line,
            cases,
            case_spans,
            case_ids: vec![],
            case_givens: vec![],
            case_hostile_origins,
            case_hostile_profiles,
            case_reverse_order,
            kind,
            trace: false,
            cases_givens: vec![],
        }
    }

    pub fn iter_cases_with_spans(
        &self,
    ) -> impl Iterator<Item = (&(Spanned<Expr>, Spanned<Expr>), &SourceSpan)> {
        debug_assert_eq!(self.cases.len(), self.case_spans.len());
        self.cases.iter().zip(&self.case_spans)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct DecisionBlock {
    pub name: String,
    pub line: usize,
    pub date: String,
    pub reason: String,
    pub chosen: Spanned<DecisionImpact>,
    pub rejected: Vec<Spanned<DecisionImpact>>,
    pub impacts: Vec<Spanned<DecisionImpact>>,
    pub author: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum DecisionImpact {
    Symbol(String),
    Semantic(String),
}

impl DecisionImpact {
    pub fn text(&self) -> &str {
        match self {
            DecisionImpact::Symbol(s) | DecisionImpact::Semantic(s) => s,
        }
    }

    pub fn as_context_string(&self) -> String {
        match self {
            DecisionImpact::Symbol(s) => s.clone(),
            DecisionImpact::Semantic(s) => format!("\"{}\"", s),
        }
    }
}

/// A variant in a sum type definition.
/// e.g. `Circle(Float)` → `TypeVariant { name: "Circle", fields: ["Float"] }`
#[derive(Debug, Clone, PartialEq)]
pub struct TypeVariant {
    pub name: String,
    pub fields: Vec<String>, // type annotations (e.g. "Float", "String")
}

/// A user-defined type definition.
#[derive(Debug, Clone, PartialEq)]
pub enum TypeDef {
    /// `type Shape` with variants Circle(Float), Rect(Float, Float), Point
    Sum {
        name: String,
        variants: Vec<TypeVariant>,
        line: usize,
    },
    /// `record User` with fields name: String, age: Int
    Product {
        name: String,
        fields: Vec<(String, String)>,
        line: usize,
        /// The declaring module lists this record under `exposes opaque`.
        /// The parser sets it from the module header, so the fact stays on
        /// the declaration when the record is copied into another program
        /// view (a `ModuleInfo`, the flattened wasm-gc compile unit). Read
        /// by `analysis::shape::refinement_carrier`: only an opaque record
        /// can carry a smart constructor's invariant.
        opaque: bool,
    },
}

// The enum is no larger than before verify blocks were shared; only the
// second-largest variant shrank, which is what the lint measures.
#[allow(clippy::large_enum_variant)]
#[derive(Debug, Clone, PartialEq)]
pub enum TopLevel {
    Module(Module),
    FnDef(FnDef),
    Verify(Shared<VerifyBlock>),
    Decision(DecisionBlock),
    Stmt(Stmt),
    TypeDef(TypeDef),
    /// `operation` / `resource` — declarations that belong to a module
    /// whose header says `kind = capability`.
    Capability(CapabilityItem),
}
