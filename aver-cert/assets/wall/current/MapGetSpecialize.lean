import MapGetLoop

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

set_option maxHeartbeats 800000
set_option maxRecDepth 1000000

theorem stage_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (es : List (Int × WVal)) (q : Int) (bits : Nat)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    hRun (dependencies L) (26 + (T.cap - 1) + 72) [.loop (getLoop M L v)]
      ((loopLocals L T q ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)
        ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)).set
        7 .null) [] =
      some (.ret (probeWord M L v
        (AverCert.MapPhysical.probe AverCert.MapPhysical.intSmallHash T q
          (T.cap - 1 + 1) 0))) := by
  have hspan : 0 + (T.cap - 1 + 1) = T.cap := by
    have := T.positive
    omega
  exact getLoop_iter_probe_test M L v hv T q bits hcap hbits R hroles
    26 (T.cap - 1) 0 (.null) hspan

end AverCert.MapHelpers
