import LeanC.ScalarConstruction
import LeanC.Clight.Objects

namespace LeanC.Clight
open ObjectModel

/-- Count addressable scalar storage in the original declaration list.
Temporary values have no allocated block in this model. -/
def FrameDecl.localBytes : FrameDecl → Nat
  | .localVar d => (scalarObjectBytes d.kind).toNat
  | .temp _ => 0

def ObjectFrame.bytes {Γ : Type u} [CContext Γ] (frame : ObjectFrame Γ) : Nat :=
  (frame.slots.map FrameDecl.localBytes).sum

namespace LocalObjectRef
variable {scope : List Type} {frame : ObjectFrame (ScopedDraft scope)}
    {d : ScalarDecl} {r : LocalObjectRef frame d}

theorem location (r : LocalObjectRef frame d) :
    addressAt (frame.slots.map FrameDecl.entry) r.slot =
      some (.atLocalSlot (frame.slots.map FrameDecl.entry) r.slot d.kind) := by
  have h := r.word_correct.2.2
  unfold addressAt
  rw [show addressKind (frame.slots.map FrameDecl.entry) r.slot = some d.kind from h]
  rfl

theorem slotBound (r : LocalObjectRef frame d) : r.slot < scope.length := by
  obtain ⟨bound,_⟩ := List.getElem?_eq_some_iff.mp r.declared
  have eq := congrArg List.length frame.bindings
  rw [List.length_map] at eq
  change frame.slots.length = scope.length at eq
  exact eq ▸ bound

/-- There is no address constructor for a temporary in this frame. -/
theorem temporary {i : Nat} (tmp : frame.slots[i]? = some (.temp d)) :
    addressAt (frame.slots.map FrameDecl.entry) i = none := by
  simp [addressAt,addressKind,List.getElem?_map,tmp,FrameDecl.entry,localKind,Model.bind1]

structure Prepared (ctx : ScopedDraft scope) (r : LocalObjectRef frame d) : Prop where
  resources : CExpr.ResourceProof ctx r.address
  declaredAddress : addressAt (frame.slots.map FrameDecl.entry) r.slot =
    some (.atLocalSlot (frame.slots.map FrameDecl.entry) r.slot d.kind)

theorem prepare (r : LocalObjectRef frame d) (ctx : ScopedDraft scope)
    (resources : CExpr.ResourceProof ctx r.address := by exact sourceResources) :
    Prepared ctx r := ⟨resources,r.location⟩

theorem prepareConstant (r : LocalObjectRef frame d) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) r :=
  r.prepare _ (CExpr.constantResources fun _ => ⟨rfl,rfl⟩)

end LocalObjectRef
end LeanC.Clight
