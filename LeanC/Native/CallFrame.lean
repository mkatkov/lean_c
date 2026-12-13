import LeanC.Native.IntegerPair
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

private theorem visible {ge initial e m} {i : Nat}
    (alloc : alloc_variables ge empty_env initial
      [(tempId base.toNat,annotation (root u' tag v ds))] e m) (high : scope.length ≤ i) :
    PTree.get (tempId i) e = none := by
  refine (frame_lookup alloc ?_).trans (PTree.gempty _ _)
  change tempId i ∉ [tempId base.toNat]
  intro here
  have eq := tempId_injective (List.mem_singleton.mp here)
  obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp base.declared
  change base.toNat < scope.length at lt
  omega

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
  exact ⟨e,m,alloc,IntegerCall.resolves body layouts (visible alloc (Nat.le_succ _))⟩

variable {ctx : ScopedDraft scope} {bindings : I → IntegerBindings}
    {sz sz' : CIntSize} {sg sg' : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {l : Control a} {t : Control b} {j s : IntKind} {w z : I → Int}
    {f : Callee scope k r} {g : Callee scope j s} {left : Body k r x y} {right : Body j s w z}
    {one : Prepared ctx l bindings x f left} {two : Prepared ctx t bindings w g right}

/-- The same aggregate allocation works for both functions. The
existing paired linker shares a definition when the slots agree. -/
theorem callsFrame (access : DeclaredPath base source path u' tag v ds)
    (pair : Together one two) :
    let ge := globalenv (pair.linked access.layouts)
    ∃ e m, alloc_variables ge empty_env (pair.initial access.layouts)
        [(tempId base.toNat,annotation (root u' tag v ds))] e m ∧ pair.Links ge e := by
  intro ge
  obtain ⟨e,m,alloc⟩ := allocate_frame ge empty_env (pair.initial access.layouts)
    [(tempId base.toNat,annotation (root u' tag v ds))]
  obtain ⟨a,b⟩ := pair.resolves access.layouts
  refine ⟨e,m,alloc,⟨a.1,?_,a.2.2⟩,b.1,visible alloc (Nat.le_succ _),b.2.2⟩
  unfold Together.firstId
  split <;> exact visible alloc (by omega)

end LeanC.Native.Aggregate.DeclaredPath
