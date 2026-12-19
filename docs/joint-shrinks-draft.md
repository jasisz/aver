# Result laws checked together with `shrinks`

A recursive function may need a fact about an inner result to show that its
next call is smaller:

```aver
fn down(n: Int) -> Int
    match n <= 0
        true -> 0
        false -> down(down(n - 1))

verify down law small
    given n: Int = [0, 1, 5]
    when 0 <= n
    Bool.and(0 <= down(n), down(n) <= n) holds

verify down law ends
    when 0 <= n
    using [down.small]
    shrinks n
```

Both laws now close with `aver proof --backend aver`. A `shrinks` law naming
a result law from its own recursive group asks for joint checking. Every
member of the complete group needs exactly one `shrinks` contract, with the
same positive number of measure entries. The first differing entry must
strictly decrease. Every entry must be nonnegative where it is used.

The kernel reconstructs ordinary proof goals by walking every body in
execution order. It visits arguments, bindings, and match subjects, including
unused computations. At a group call, its guard and decrease must be proved
before that call's result facts become available. Those facts are conditional
on the result laws' premises. They can help justify a later call, but cannot
justify access to the same call. Each path must establish every selected
result law of the function whose body it checks. Pattern and local names are
renamed before a continuation is placed beneath them.

For `down`, the first call uses `n - 1`. Its result bound makes the next call
smaller than the original `n`. Neither call assumes a result bound at the
original input. The published `down.ends` statement still contains the real
inner call, exactly as an ordinary `shrinks` statement does.

In this first version, result laws end in `holds`, have exactly their
function's typed parameters as givens, and mention the group only through
that function's call on those parameters. Several occurrences of that same
call are allowed. A result law's premise cannot call the group. The original
premise must imply the function's guard; no extra premise is added to the
published law. Unsupported laws stay open with a message naming the limit.

No new group admission is published unless all selected statements pass.
Outside citations need independently closed proofs and cannot depend on the
group, even through further citations. Shared definitions, signatures,
constants and type declarations must agree across the evidence.

Guards, measures and result-law helpers are checked transitively. No reachable
callee may be a member of the group, and every reachable recursive helper
must be independently admitted. The current implementation is conservative:
a guarded helper must be usable without additional assumptions at this
validation stage. Dependencies of script constants are also checked.

`shrinks` speaks about recursion of its own group. An outside helper used in
a **body** retains the ordinary logical meaning: without admission it is a
total opaque symbol of an inhabited type, with no usable defining equations.
The group can close even if executing such a helper would diverge. This does
not establish operational termination of the whole call tree.

Every function result and module constant in a proof script must have an
evidently inhabited type. See [Result types in proof scripts](inhabited-proof-results.md).
A recursive sum needs a finite base case. An opaque or undeclared result
without visible evidence is refused; `Option<Never>` is inhabited by `None`.

Ordinary `shrinks` laws without a same-group result citation keep their
existing checking path. In particular, that older path does not inspect the
callees behind a nonrecursive measure helper. The fixture
`shrinks_opaque_measure.av` records this behavior separately.

The guarantee applies under the declared guard. Execution outside that guard
is unchanged. Lean model exports use a guarded `WellFounded.fix` construction
and a default result outside the guard; only guarded source equations are
claimed. The separate joint export currently supports the primitive and list
terms used by the acceptance fixtures. Unsupported export forms report a
reason rather than inserting a proof placeholder.

With `-o out`, `aver proof --backend aver example.av` writes each supported
joint model to `out/proof_steps/<law>.lean`, beside its Aver certificate.
Run the local Lean executable on that file to check it independently. Each
file proves the guarded equations and its original publication, and prints
their axiom dependencies. An Aver verdict alone does not mean Lean has run.
The regular `--backend lean` definition emitter is not integrated with this
separate model exporter yet.

The model exporter is narrower than the Aver checker: it currently requires
a result premise to match its member guard, and supports only its listed
primitive, tuple and list operations. Unsupported declarations or expressions
produce a `.lean.refused` explanation. Recursive outside body helpers become
parameters with no equations; no axiom is added for their behavior.
