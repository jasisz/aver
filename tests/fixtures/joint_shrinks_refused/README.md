# Joint admission: refusal specifications

These are specifications for the accepted joint rule, which is not implemented
in this patch. They cover section 3 and its table in the accepted design. The
fixtures use the current indented function-body syntax; the design's `= expr`
abbreviation is no longer accepted by the parser.

The assertions are Rust integration specs. Run the pending reason assertions
explicitly from the repository root:

```sh
rtk proxy env CARGO_INCREMENTAL=0 RUSTC_WRAPPER= \
  perl -e 'alarm shift; exec @ARGV' 600 \
  cargo test --offline --test joint_shrinks_spec \
  joint_refusals_report_the_intended_reason -- --ignored --nocapture --test-threads=1
```

The test command runs under an alarm, and each subprocess has a 60-second
deadline. The spec checks source syntax and the
intended diagnostic, as well as absence of a closed target law. It does not run
samples: several examples deliberately diverge. Most assertions are currently
red because the existing front door refuses all same-component citations.
That blanket rejection does not count as evidence for descent, guard, result,
scope, or atomic-publication checks. The external citation cycle already has a
specific existing diagnostic, which the catalog preserves.

`cases.json` names the target law and expected diagnostic fragment. Original
examples whose result is not stated with `holds` now expect the version-one
diagnostic. They have not been silently rewritten. Supported `holds` variants
are still needed to exercise their deeper guards/result checks. Two additional
cases cover an extra given and an eager helper that reaches a divergent function.
These are
source-level cases only. The following certificate tests remain to be written
against the source-bound joint interface; the current step format has no such
interface, and rejecting an unknown proof tag would not test these boundaries.

| Mutation | Required refusal |
|---|---|
| Change the source base result after producing a certificate | Reconstructed result goal no longer matches/proves the original claim |
| Strengthen a result statement without changing its proof | Original statement binding or result goal fails |
| Omit an inner call's evidence | Missing kernel-generated call obligation |
| Omit a component member's evidence | Missing member; no partial admission |
| Substitute another argument or capture a binder | Wrong expected equation or capture refusal |
| Use a term of another type | Existing substitution/type check rejects it |
| Give members different measure arities | Group contract validation rejects it |
| Use a branch-local or call-local hypothesis elsewhere | Hypothesis is absent from that goal's scope |
| Reuse a provisional result after a failed group | No published fact exists |
| Unfold `u(1)` while constructing guarded `u(0)` | No group definition/signature in the local proof environment |

Additional attack cases still required: false guards, empty and recursively
empty return types, inhabited recursive return types, guards depending on the
group, a property mentioning another group call, lazy calls with eager
arguments, and extra givens. The direct/transitive recursive-measure and eager
argument/binding/match-subject source cases are already in this directory.

The corpus/parse and existing external-cycle specs run normally. The joint
reason spec is explicitly marked ignored while the feature is under review;
the command above runs it and returns nonzero for unmet specifications. An
ignored test is not a passing refusal test. The previous Python runner was
removed.
