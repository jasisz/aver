import MapGetSpecialize

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

set_option maxHeartbeats 800000
set_option maxRecDepth 1000000

theorem physical_test (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (es : List (Int × WVal)) (q : Int) (bits : Nat)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    hRun (dependencies L) (26 + (T.cap - 1) + 72) [.loop (getLoop M L v)]
      ((loopLocals L T q ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)
        ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)).set
        7 .null) [] =
      some (.ret (probeWord M L v (AverCert.MapPhysical.lookup q es))) := by
  have hs := stage_test M L v hv T es q bits hcap hbits R hroles
  have hfuelCap : T.cap - 1 + 1 = T.cap := by
    have := T.positive
    omega
  rw [hfuelCap] at hs
  rw [AverCert.MapPhysical.small_map_get_correct T q es R] at hs
  exact hs

end AverCert.MapHelpers
