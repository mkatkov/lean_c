import LeanC.CallStore
import LeanC.Native.OperandUse
import LeanC.Native.CallFrame
import LeanC.Native.FieldStore

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r dst : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

namespace IntegerCall

namespace Prepared
variable (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]

/-- Use the saved result of the call for the assignment conversion. -/
def asRhsAt (h : Prepared ctx tree bindings x callee body) (dst : IntKind) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  Argument.integer (sz := r.size) (sg := r.signed) (ctx := ctx) (extras := extras)
    (size := size) (extra := ((h.args size extras).context ctx.store).store)
    dst (tempId scope.length) (h.assign size extras id tick)
    (by
      rw [Control.ofCType_size]
      rintro i _ _ _ _ _ ⟨_,_,_,_,held⟩
      exact ⟨_,held⟩)

def asRhs (h : Prepared ctx tree bindings x callee body) (dst : IntKind)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n) :=
  h.asRhsAt size extras dst (tempId (scope.length+1)) tick

theorem assignedAt (h : Prepared ctx tree bindings x callee body) (id : ident)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i le m tr mid after z} (out : (h.asRhsAt size extras dst id tick).post i le m tr mid after z) :
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) mid ∧
    (∀ other, other ≠ tempId scope.length → PTree.get other mid = PTree.get other le) ∧
    z = convertInt dst (y i) := by
  obtain ⟨⟨silent,same,ints,kept,held⟩,v,read,rfl⟩ := out
  rw [Control.ofCType_size] at read
  exact ⟨silent,same,ints,kept,congrArg (convertInt dst) (read.unique held)⟩

theorem assigned (h : Prepared ctx tree bindings x callee body)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    {i le m tr mid after z} (out : (h.asRhs size extras dst tick).post i le m tr mid after z) :
    tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    IntegerMatches ((bindings i).inScope scope) mid ∧
    (∀ other, other ≠ tempId scope.length → PTree.get other mid = PTree.get other le) ∧
    z = convertInt dst (y i) :=
  h.assignedAt size extras _ tick out

end Prepared
end IntegerCall


namespace Aggregate.FieldAccess
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst))}

namespace PreparedCallStore
variable (h : field.PreparedCallStore ctx tree bindings x callee body)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports storeHistory extras ctx.store]

/-- A call can initialize an ordinary integer member of a nested object.
Use the returned value in its destination representation. -/
def assign (h : field.PreparedCallStore ctx tree bindings x callee body)
    (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :=
  (h.call.asRhs size extras dst tick).thenUse source h.resources
    (.Sassign field.lower.val.2.2) oneStepCosts
    (fun src write => PathCorrect base src path u' tag v ds field.lower.val.1 field.lower.val.2 ∧
      readable field.lower.val.2.1 = some (.plainRead (.scalarInt dst)) ∧
      FitsPointer field.lower.val.1 (annotation (root u' tag v ds)) ∧
      write = statement.Sassign field.lower.val.2.2)
    ⟨field.lower.property,field.readable_field,field.small,rfl⟩
    (fun i _ ge e _ m => field.writable ge e m (blocks i))
    (fun i => convertInt dst (y i))
    (fun i => field.storePost (d := .integer (.fixed dst)) (convertInt dst (y i)) (blocks i))
    tick limits (by
      intro i xi ge fn cont e le m ready tr mid changed z out range raw held cast
      obtain ⟨_,same,_,_,eq⟩ := h.call.assigned size extras tick out
      refine ⟨eq,?_⟩
      rw [← eq]
      have valid : InRange dst z := range
      have stored : (ScalarDecl.integer (.fixed dst)).stored z = z := convert_preserves valid
      apply write_step (d := .integer (.fixed dst)) z (writable.unchanged ready same)
        _ held _ ctx extras _ xi fn cont
      · rw [stored]
        exact ⟨valid,rfl,observe_int valid⟩
      · rw [stored,scalar_unqualified]
        exact cast)

theorem covered
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits).Covered := by
  obtain ⟨e,m,alloc,link⟩ := field.callFrame body
  exact ⟨h.call.arg.domain,fun i => ⟨Main.noProviders,_,e,_,m,⟨link,(bindings i).initialized scope⟩,
    field.writable_in rfl alloc⟩⟩


def storeReload (h : field.PreparedCallStore ctx tree bindings x callee body)
    (checked : h.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.asRhs size extras dst tick).KeepsLimits := by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits)
    ((h.reload checked.second).assign size extras)
    (h.covered size extras tick limits)
    (by
      rintro i xi ge e le m ⟨_,same,binding,_⟩ _ _ after
        ⟨_,_,_,_,_,_,_,_,_,_,off,_,_,_,ready⟩
      have initialized := (ready ge e same binding).2.1
      have stored : (ScalarDecl.integer (.fixed dst)).stored (convertInt dst (y i)) =
          convertInt dst (y i) := convert_preserves (convert_range dst _)
      rw [stored] at initialized
      exact ⟨_,off,.Full,initialized⟩)
    tick keeps

end PreparedCallStore
end Aggregate.FieldAccess
end LeanC.Native
