import LeanC.Native.ResizeMemory
import LeanC.Native.EffectfulBranch

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Resize

variable {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents} {m acquired changed after : mem}
    {prev d : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}
    {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env}
    {slot toId fromId allocId freeId : ident}

def code (allocId freeId slot toId fromId : ident) (prev d : ScalarDecl) (x y : expr) :=
  statement.Ssequence (mallocCode toId allocId d y)
    (.Ssequence (Copy.code slot toId fromId d prev (allocationSize prev x) (allocationSize d y))
      (freeCode freeId (.Etempvar fromId (ptrType prev))))

def bounds := sequenceCost standard oneStepCosts (callCosts allocationCost)
  (sequenceCost standard oneStepCosts Copy.bounds (callCosts CResource.zero))

def extra {rs : List Type} (rules : Rules rs) (tick take move drop : RStore rs) :=
  sequenceCost rules tick take (sequenceCost rules tick move drop)

/-- Size is the new payload in bytes. One copy iteration for at most
each new byte, with two external calls and both sequencing operations. -/
theorem costs (n : Nat) :
    (bounds.get .head).val n = 6*n+17 ∧
    (bounds.get (.tail .head)).peak.val n = n+8 ∧
    (bounds.get (.tail .head)).retained.val n = n+8 := by
  change 1 + (3 + (1 + (1 + ((6*n+7) + (1+3))))) = _ ∧
    max 0 (0 + max (n+8) (n+8 + max 0 (0 + max 0 (0 + max 0 (0 + max 0 (0 + 0)))))) = _ ∧
    0 + (n+8 + (0 + (0 + (0 + (0 + 0))))) = _
  omega

def allocatedTemps (le : temp_env) (toId : ident) (m : mem) :=
  PTree.set toId (.Vptr m.nextblock Ptrofs.zero) le

def post (ids : Blocks) (contents : Contents) (m : mem)
    (original : CDynamicMemoryBlock h ⟨prev,old⟩) (ref : CDynamicMemoryBlock h' ⟨d,count⟩)
    (le : temp_env) (slot toId : ident) : Post :=
  fun tr ts out => tr = E0 ∧ ts = Copy.remaining (allocatedTemps le toId m) slot 0 ∧
    Result ids contents m original ref out

variable {take move drop : RStore ctx.rs}
    [Supports (callHistory .EF_malloc) extras take] [Supports Copy.history extras move]
    [Supports (callHistory .EF_free) extras drop]

/-- Both byte sizes are computed from the caller's typed count
expressions. Their values must be preserved across the malloc call. -/
theorem execute {x y : expr} {a b : IntKind}
    (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref)
    (mallocLink : Linked ge e allocId .EF_malloc [intType .u64] voidPtr)
    (freeLink : Linked ge e freeId .EF_free [voidPtr] .Tvoid)
    (ptr : PTree.get fromId le = some (.Vptr (ids original.id) Ptrofs.zero))
    (distinct : fromId ≠ toId) (srcFresh : fromId ≠ slot) (dstFresh : toId ≠ slot)
    (tx : typeof x = intType a) (ty : typeof y = intType b)
    (rx : InRange a old) (ry : InRange b count)
    (arg : ExactValue ge e le m y (intValue b count))
    (kept : ∀ acquired, ExactValue ge e (allocatedTemps le toId m) acquired x (intValue a old) ∧
      ExactValue ge e (allocatedTemps le toId m) acquired y (intValue b count))
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (offset d count.toNat)) :
    Executes (required extras) (withExtras bounds (extra extras ctx.store take move drop))
      (offset d count.toNat) xi ge fn k e le m (code allocId freeId slot toId fromId prev d x y)
      (post ids contents m original ref le slot toId) := by
  obtain ⟨valid⟩ := h.valid _ _ original.live
  obtain ⟨prepared,_⟩ := outcome.granted grant
  have fits : offset d count.toNat ≤ 18446744073709551615 :=
    Nat.le_trans (Nat.le_of_eq (payload_eq prepared)) prepared.fits
  obtain ⟨acquired,alloc,new,same,empty⟩ := malloc (Volatile.symbols ge) m _ fits
  have space := (malloc_space alloc new).mpr (Nat.le_refl _)
  have args := allocation_args prepared ty ry arg
  let entered : Post := fun tr ts out => tr = E0 ∧ ts = allocatedTemps le toId m ∧ out = acquired
  unfold bounds extra code
  rw [sequence_split]
  apply Executes.seq tick (Executes.externalCall (ctx := estimates ctx take) (extras := extras)
    (post := entered) (bytes := allocationCost) (dst := some toId)
    mallocLink args (silent_call extcall_malloc_ok alloc) space ⟨rfl,rfl,rfl⟩)
  rintro tr ts out ⟨silent,eq,memEq⟩
  subst tr ts out
  have oldRegion := (world.live _ _ original.live).other same (world.fresh _ original.id_lt_next)
  have oldSaved : PTree.get fromId (allocatedTemps le toId m) = some (.Vptr (ids original.id) Ptrofs.zero) :=
    (PTree.gso _ _ distinct).trans ptr
  have newSaved : PTree.get toId (allocatedTemps le toId m) = some (.Vptr m.nextblock Ptrofs.zero) :=
    PTree.gss _ _ _
  have before := (allocation_value valid tx rx (kept acquired).1).2
  have requested := (allocation_value prepared ty ry (kept acquired).2).2
  let release := freeCode freeId (.Etempvar fromId (ptrType prev))
  obtain ⟨changed,steps,region,outside,copied⟩ :=
    Copy.full (old := offset prev old.toNat) oldRegion new (world.fresh _ original.id_lt_next)
      newSaved oldSaved dstFresh srcFresh rfl rfl before requested xi fn (.Kseq release k) d prev
  rw [sequence_split]
  apply Executes.seq tick (Copy.execute (ctx := estimates ctx move) (extras := extras) steps outside copied)
  rintro tr ts out ⟨silent,eq,memEq⟩
  subst tr ts out
  obtain ⟨after,free,done⟩ := finish original world agree outcome grant new same empty region outside
    copied (Volatile.symbols ge)
  have saved : PTree.get fromId (Copy.remaining (allocatedTemps le toId m) slot 0) =
      some (.Vptr (ids original.id) Ptrofs.zero) := (PTree.gso _ _ srcFresh).trans oldSaved
  have releaseArgs : ExactArgs ge e (Copy.remaining (allocatedTemps le toId m) slot 0) changed
      [.Etempvar fromId (ptrType prev)] [voidPtr] [.Vptr (ids original.id) Ptrofs.zero] :=
    .cons (temp_exact _ saved) rfl .nil
  exact Executes.externalCall (ctx := estimates ctx drop) (extras := extras) (bytes := CResource.zero)
    (dst := none) freeLink releaseArgs free (free_space ((free _ _ _).mpr ⟨rfl,rfl,rfl⟩))
    ⟨rfl,rfl,done⟩

end Resize
end LeanC.Native.Heap
