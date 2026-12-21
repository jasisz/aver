# Result types in proof scripts

A proof treats a function call as a logical value even when it cannot open
that function's body. Before accepting a script, the kernel therefore checks
that every definition and signature returns an evidently inhabited type.
Module constants have the same requirement.

The check uses only the script's declarations. Starting with no known named
types, it repeatedly adds sums with at least one constructible variant and
records whose fields can all be constructed. It stops when no new name can be
added. Recursive types need a finite base case; revisiting a name is not proof
that it has a value. The equality flag on a declaration is irrelevant here.

Numbers, strings, booleans and Unit have values. List, Option, Map and Vector
have empty values, even when their element types are empty. A Result needs one
inhabited side; a tuple needs every component. An unknown type, an undeclared
name, or a capability resource has no visible evidence and is refused as a
result. Type variables are already forbidden in function declarations by the
script reader. The producer includes the transitive sum and record declarations
of result types, including opaque types when their defining source is available.
It does not invent inhabitants for representations it cannot see.

For example, a function returning `Never`, declared only as `Again(Never)`,
stays open with a message naming the function and `Never`. A function returning
`Option<Never>` is fine. A law quantified over `Never` can still be checked when
its script contains no function or constant producing an empty result type.
This check does not claim that a source function terminates.
