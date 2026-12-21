import Lake
open Lake DSL

package «inductiononlistwhen» where
  version := v!"0.1.0"

@[default_target]
lean_lib «AverProof» where
  srcDir := "."
  roots := #[`InductionOnListWhen, `AverCommon]
