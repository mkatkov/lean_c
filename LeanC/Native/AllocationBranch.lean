import LeanC.Native.BranchResources
import LeanC.Native.HeapCalls

namespace LeanC.Native.Heap
open LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {h h' : CHeap scalarTarget} {d : ScalarDecl} {count : Int}
    {reply : CAllocatorReply} {ids : Blocks} {contents : Contents}
    {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env} {m : mem}
    {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {b : IntegerBindings} {x : Int} {tests : Nat} {id dst : ident}

def requestCode (p : Control g) (dst id : ident) (d : ScalarDecl) (a : expr) :=
  branchCode p (mallocCode dst id d a) .Sskip

/-- A failed or invalid request preserves all temporaries, so no pointer
is manufactured. A grant has the same postcondition as the direct call. -/
def requested (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count⟩ reply h')
    (ids : Blocks) (contents : Contents) (m : mem) (dst : ident) (le : temp_env) : Post :=
  fun tr le' after =>
    (∃ ref, outcome.block? = some ref ∧ allocated h ids contents m ref dst le tr le' after) ∨
    (outcome.block? = none ∧ h' = h ∧ tr = E0 ∧ le' = le ∧ after = m ∧
      Realizes h' ids after ∧ Agrees h' contents ids after)

/-- The guard must decide this allocation's actual outcome. The malloc
symbol, argument evaluation and conversion are needed only on a grant. -/
theorem request_statement [SupportsPure extras ctx.store] [Supports (callHistory .EF_malloc) extras ctx.store]
    {a : expr} {src : IntKind}
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count⟩ reply h')
    (run : Control.EvalIn b p x tests) (init : IntegerMatches b le)
    (decision : x ≠ 0 ↔ ∃ ref, outcome.block? = some ref)
    (call : x ≠ 0 → Linked ge e id .EF_malloc [intType .u64] voidPtr ∧
      typeof a = intType src ∧ InRange src count ∧ ExactValue ge e le m a (intValue src count)) :
    Executes (required extras)
      (withExtras (branchBounds p (callCosts allocationCost) skipBounds)
        (branchExtras extras ctx.store ctx.store ctx.store))
      (offset d count.toNat) xi ge fn k e le m (requestCode p dst id d a)
      (requested outcome ids contents m dst le) := by
  apply Executes.branch (guardCost := ctx.store) (yesCost := ctx.store) (noCost := ctx.store) run init
  · intro granted
    obtain ⟨ref, grant⟩ := decision.mp granted
    obtain ⟨link,ty,range,arg⟩ := call granted
    apply Total.weaken (allocate_statement (ctx := ctx) (extras := extras) (dst := dst)
      world agree outcome grant link ty range arg)
    rintro xs last ⟨⟨le',after,eq,post⟩,cost⟩
    exact ⟨⟨le',after,eq,.inl ⟨ref,grant,post⟩⟩,cost⟩
  · intro off
    have absent : outcome.block? = none := by
      cases eq : outcome.block? with
      | none => rfl
      | some ref => exact (decision.mpr ⟨ref,eq⟩ off).elim
    have same := outcome.unchanged_of_no_block absent
    exact Executes.skip (.inr ⟨absent, same, rfl, rfl, rfl, world.no_block outcome absent,
      by rw [same]; exact agree⟩)

/-- A rejection executes exactly the tests and the final decision. -/
theorem request_skipped (run : Control.EvalIn b p 0 tests) (init : IntegerMatches b le)
    (dst id : ident) (d : ScalarDecl) (a : expr) (xi : ExternalCalls) (ge : genv) (fn : function)
    (k : cont) (e : env) (m : mem) :
    Silent xi ge (tests+1) (.State fn (requestCode p dst id d a) k e le m)
      (.State fn .Sskip k e le m) := by
  simpa only [requestCode, ite_eq_right (show ¬ (0 : Int) ≠ 0 from fun h => h rfl)] using
    branch_steps run init (mallocCode dst id d a) .Sskip xi ge fn k e m

end LeanC.Native.Heap
