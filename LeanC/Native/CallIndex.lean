import LeanC.CallIndex
import LeanC.Native.ArrayConstruction
import LeanC.Native.EffectfulIndex
import LeanC.Native.CallFrame

namespace LeanC.Native.Aggregate.ArrayAccess.PreparedCall
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall
open LeanC.Native.Resource LeanC.Native.Parameters
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y} {index : I → Fin n}
    {access : ArrayAccess d base source path u' tag v ds}

def assign (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick) :=
  certifyArrayAfterIn access.lower.property
    (h.call.operand size extras (tempId (scope.length+1)) tick) h.resources (tempId scope.length)
    (fun i _ m tr mid after j z => tr = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
      IntegerMatches ((bindings i).inScope scope) mid ∧ j = index i ∧ z = value i)
    (fun _ => tick _) access.small access.selected

variable (h : access.PreparedCall ctx values tree bindings x callee body index value)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]

/-- The caller establishes the selected cell in its initial memory. The
callee proof transports that fact to the actual memory of the load. -/
theorem ready (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i : I} {g e le m} (xi : ExternalCalls)
    (link : Resolves g e (tempId (scope.length+1)) (.Internal (fn body)) [intType k] (intType r))
    (matched : IntegerMatches ((bindings i).inScope scope) le)
    (init : ArrayEntry base.toNat (root u' tag v ds) access.lower.val.1 access.lower.val.2.2
      d (index i) (value i) g e m) :
    (h.assign size extras tick).entry i xi g e le m := by
  refine ⟨⟨link,matched⟩,?_⟩
  intro tr mid after z run
  obtain ⟨silent,same,kept,result⟩ := h.call.observed size extras tick _ run
  exact ⟨index i,result.trans (h.selected i),value i,⟨silent,same,kept,rfl,rfl⟩,init.unchanged same⟩

theorem covered (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n :=
    by exact standard_tick) : (h.assign size extras tick).Covered := by
  obtain ⟨e,m,alloc,link⟩ := access.callFrame body
  refine ⟨h.read.domain,?_⟩
  intro i
  obtain ⟨next,_,_,_,_,cells⟩ := access.initializedIn rfl alloc _ (h.read.valid i)
  exact ⟨Main.noProviders,_,e,_,next,h.ready size extras tick _ link
    ((bindings i).initialized scope) (cells _ _ (h.read.selected i))⟩

end LeanC.Native.Aggregate.ArrayAccess.PreparedCall
