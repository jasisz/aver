import AverCommon
import MapKeys

open MapKeys

set_option linter.unusedVariables false

set_option maxRecDepth 1000000

set_option autoImplicit false

namespace MapOrderCrossModule

set_option smartUnfolding false in
/-- The value paired with the lowest key, read through another module. -/
def firstListValue (m : List (List Int × Int)) : Int :=
  match MapKeys.listValues m with
  | x :: rest => x
  | _ => (0 : Int)

-- verify law firstListValue.firstIsLowestKeysValue: map iteration order is not exported — the proof model has no ordering for List<Int> keys, so the sequence such a map iterates in is not carried into the export; the program itself orders them the same way on every backend

end MapOrderCrossModule