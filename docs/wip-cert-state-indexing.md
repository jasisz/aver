# State and indexing certificates: WIP

Branch: `cert-state-indexing`, based on `68a8a7edc`.

No additional certificate credit has been checked. The changes here are WIP,
not a completed implementation of state/indexed-collection certificates.

## Changes started

- Certified builds retain user sums as constructor structs, including a
  single primitive payload. Plain builds retain newtype erasure.
- Certified sum matches use the existing scratch-held constructor dispatch.
  Proven machine-word carrier selection excludes sums in certified builds,
  keeping the representation decision consistent with that dispatch.
- Printable callers keep their original call sites even when an unsupported
  callee prevents certificate credit. Previously the emitter released these
  callers to twin calls, and byte-level dead-function elimination could
  remove the original callee still named by the printed plan.
- `tests/fixtures/cert_state_layout.av` covers one- and two-field sums,
  ignored fields, a Bool payload, and an Int above the signed 64-bit range.
- Targeted regressions were added to `cert_one_build_spec` and the plan
  printer's unit tests. They have not been run with the modified compiler.

## Required follow-up

The state compiler changes alone do **not** make the fixture certifiable:

- `Grammar.sumOk` still rejects a sum with one constructor and one field.
  The declared constructor struct and root are separately confirmed by
  `TypeTable.sumConfirmed`; the cardinality exclusion can be reconsidered
  without accepting erased payload bytes. Its Rust mirror is
  `MCtx::sum_ok` in `aver-cert/src/engine/plan_check.rs`.
- `Grammar.tyOf` still requires at least two arms for a user-sum match.
  `GrammarSound.agreement` uses `lowerVarArms_head` to recover a valid
  scratch-slot read from successful execution. A singleton match whose
  bindings are all ignored may never read that slot. Generalize the proof
  for that case; do not just delete the condition in the Rust producer.
- The source bridges must then be generated and checked against the actual
  emitted artifact, including ignored fields and non-Int newtypes.
- One-field records, `Vector.get`, `Map.get`, and their source bridges are
  not implemented by this WIP.
- Vector values now use persistent version structs; their reads can reroot
  a shared mutable array. The wall's existing `vecGetOrB` only models plain
  arrays and a narrow fused get/default shape. Reusing its type or encoder
  for the version struct would not establish the required semantics.
- The marriage module's `load` additionally requires `Vector.fromList` and
  its initializer call closure. Preserving call sites does not give a
  caller credit when its callee remains unsupported.

## Validation and environment

The installed `aver` passed all 8 source-level cases in
`tests/fixtures/cert_state_layout.av`; this does not validate the modified
compiler. `cargo fmt --all` was run. No modified-compiler tests or Lean
checks have run.

An offline release build was started in this worktree's own `target` with
`CARGO_INCREMENTAL=0`, an empty `RUSTC_WRAPPER`, `nice -n 15`, and `-j 4`.
The sandbox denied the priority change, so the build continued at normal
priority. The attempt to lower the running workers' priority via escalation
failed with `approval request failed`. The build was stopped; no Cargo,
Rust, or Lean worker remained at the subsequent check. The user was asked
whether normal-priority, single-worker validation is permitted. No answer
had arrived when this note was written.

The Pomny CLI at `../pomny-aot/aver/pomny.av` has the requested `compile`
command. Its `aot/README.md` was read. Tic-tac-toe was not regenerated, and
the Pomny worktree was not modified. The supplied marriage checker log
remains the only checked result: four helper functions, four source bridges,
and none of the five requested API functions.
