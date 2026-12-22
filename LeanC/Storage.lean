import LeanC.Context

namespace LeanC.Native.Resource

/-- Additional storage relative to an operation's entry. The unit is
fixed by its model. Subsequent operations inherit retained storage. -/
structure Storage where
  peak : CellCost
  retained : CellCost

instance : CResourceType Storage where isResourceType := True
instance : HasCost Storage where
  supports axis := axis == .memory
  cost a := a.peak.val
instance : CResource Storage where
  zero := ⟨CResource.zero, CResource.zero⟩
  seqCombine a b :=
    ⟨⟨fun n => max (a.peak.val n) (a.retained.val n + b.peak.val n)⟩,
     ⟨fun n => a.retained.val n + b.retained.val n⟩⟩
  branchCombine a b := ⟨CResource.branchCombine a.peak b.peak,
    CResource.branchCombine a.retained b.retained⟩

end LeanC.Native.Resource
