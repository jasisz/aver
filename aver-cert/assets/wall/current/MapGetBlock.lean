import MapGetPhysical

namespace AverCert.MapHelpers
open CertPrelude AverCert.Grammar AverCert.ListHelpers

set_option maxHeartbeats 800000
set_option maxRecDepth 1000000

theorem hRun_block_ret_exact (host : HostTbl) (fuel : Nat) (body rest : List HI)
    (l st : List WVal) (w : WVal)
    (h : hRun host fuel body l st = some (.ret w)) :
    hRun host (fuel + 1) (.block body :: rest) l st = some (.ret w) := by
  rw [hRun_block, h]

theorem fullBlock_current_small (M : MCtx) (L : Layout) (v : Ty)
    (hv : v.hasDefault = true) (T : AverCert.MapPhysical.Table WVal)
    (es : List (Int × WVal)) (q : Int) (bits : Nat)
    (hcap : T.cap = 2 ^ bits) (hbits : bits < 31)
    (R : AverCert.MapPhysical.Represents AverCert.MapPhysical.intSmallHash T es)
    (hroles : L.keyEq ≠ L.keyHash) :
    let home := (AverCert.MapPhysical.intSmallHash q).toNat % T.cap
    hRun (dependencies L) ((26 + (T.cap - 1) + 72) + 1)
      [.block [.loop (getLoop M L v)], .unreachable]
      ((loopLocals L T q home home).set 7 .null) [] =
      some (.ret (probeWord M L v (AverCert.MapPhysical.lookup q es))) := by
  dsimp only
  exact hRun_block_ret_exact (dependencies L) (26 + (T.cap - 1) + 72)
    [.loop (getLoop M L v)] [.unreachable]
    ((loopLocals L T q ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)
      ((AverCert.MapPhysical.intSmallHash q).toNat % T.cap)).set 7 .null) [] _
    (physical_test M L v hv T es q bits hcap hbits R hroles)

end AverCert.MapHelpers
