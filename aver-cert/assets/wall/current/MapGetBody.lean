import MapGetBlock

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

set_option maxHeartbeats 800000
set_option maxRecDepth 1000000

theorem getBody_current_small (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (es : List (Int × WVal)) (q : Int) (bits : Nat)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (hq : -(2 ^ 63 : Int) ≤ q ∧ q < 2 ^ 63)
    (_hstored : ∀ i k, T.keys i = some k →
      -(2 ^ 63 : Int) ≤ k ∧ k < 2 ^ 63)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    let args := [mapWord L T, carrierSmall L.carrier q]
    let locals := args ++ (getCode M L v).helper.locals.map LTy.dflt
    hRun (dependencies L) (getFuel args) (getCode M L v).body locals [] =
      some (.ret (probeWord M L v (AverCert.MapPhysical.lookup q es))) := by
  dsimp only
  exact (enter_test M L v T q bits hcap hbits hq).trans
    (fullBlock_current_small M L v hv T es q bits hcap hbits R hroles)

end AverCert.MapHelpers
