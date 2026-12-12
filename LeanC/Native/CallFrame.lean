import LeanC.Native.IntegerCall
import LeanC.Native.FieldConstruction

namespace LeanC.Native.Aggregate.DeclaredPath
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {I : Type u} {k r : IntKind} {x y : I → Int}

/-- The caller owns the declared aggregate. Its allocation leaves the
function visible and preserves the registered composite environment. -/
theorem callFrame (access : DeclaredPath base source path u' tag v ds)
    (body : Body k r x y) :
    let id := tempId (scope.length+1)
    let g := globalenv (linked body id access.layouts)
    ∃ e m, alloc_variables g empty_env (IntegerCall.initial body id access.layouts)
        [(tempId base.toNat,annotation (root u' tag v ds))] e m ∧
      Resource.Resolves g e id (.Internal (fn body)) [intType k] (intType r) := by
  let id := tempId (scope.length+1)
  let layouts := access.layouts
  let g := globalenv (linked body id layouts)
  let start := IntegerCall.initial body id layouts
  obtain ⟨e,m,alloc⟩ := allocate_frame g empty_env start
    [(tempId base.toNat,annotation (root u' tag v ds))]
  have visible : PTree.get id e = none := by
    refine (frame_lookup alloc ?_).trans (PTree.gempty _ _)
    change id ∉ [tempId base.toNat]
    intro here
    have eq := tempId_injective (List.mem_singleton.mp here : tempId (scope.length+1) = _)
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp base.declared
    change base.toNat < scope.length at lt
    omega
  exact ⟨e,m,alloc,IntegerCall.resolves body layouts visible⟩

end LeanC.Native.Aggregate.DeclaredPath
