# State and indexing certificates

Branch: `cert-state-indexing`, based on `68a8a7edc`.

## Implemented

- Certified builds retain every user sum as constructor structs, including a
  single-constructor sum with primitive fields. Plain builds retain newtype
  erasure. The wall proves the scratch-held singleton match lowering, including
  an arm that ignores every field.
- Printable callers keep their original call sites when an unsupported callee
  prevents certificate credit. Dead-function renumbering updates the function
  and Map-helper indices stored in plans.
- Certified read-only `Vector<T>` values use the array itself. `Vector.get` has
  a wall-proved total lookup: `Some(array[i])` in range and `None` for negative
  or past-end indices. Its source encoder is `Array`, and its bridge states the
  same total semantics.
- `Map<K,V>` is represented in the plan grammar and source bridges as an ordered
  list of entries. `Map.get` returns the first equal-key value as `Some`, or
  `None` when absent. The manifest binds the helper index, function signature,
  Map heap type, and source encoder shapes to the artifact bytes.
- `tools/certkit/fixtures/mappass.av` covers initialized lookup for a present
  and an absent key. Both fixture functions receive source-bridge credit.

## Checked artifacts

The marriage module is accepted with 15 certified functions, 3/3 law claims,
3/3 bridged laws, and 15/15 source bridges. The credited API functions are
`start`, `may`, `happen`, and `answers`.

The regenerated tic-tac-toe module is accepted with the same 15 certified
functions, 3/3 law claims, 3/3 bridged laws, and 14/14 emitted source bridges.
Its `answers` artifact plan is certified, but its source bridge is not emitted
because the plan exceeds the existing 100-node bounded bridge limit.

`load` remains outside both packages. Its initializer closure reaches
`next0Build` and `said0Build`, whose remaining plan blocker is
`Vector.fromList`; inlining and function elimination no longer leave dangling
plan indices.

## Trusted-base decision

The Vector rule and singleton-sum lowering are proved in the Lean wall. Map
lookup adds an explicit runtime contract: the registered helper must implement
the ordered first-match/absent semantics above on represented values. The wall
checks use of that contract and byte-pins the helper's index and type, but does
not yet prove the open-addressed helper body itself. Accepting that contract, or
requiring a helper-body proof before merging, is a human review decision.
