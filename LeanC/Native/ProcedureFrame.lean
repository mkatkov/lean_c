import LeanC.Native.RecordClient
import LeanC.Native.HeapCallStore

/-! Frame rule for a byte-slice procedure. The body receives the pointer,
signed scalar and extent in temporaries 6–8, and leaves its actual result
in temporary 8. Parameter identifiers are above the visible import slots. -/
namespace LeanC.Native.ProcedureFrame
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.LibcScan (Bytes)
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def params (offset : Nat) := [(tempId (10+offset),voidPtr),
  (tempId (11+offset),intType .s32),(tempId (12+offset),intType .u64)]

def temps := [(tempId 6,voidPtr),(tempId 7,intType .s32),(tempId 8,intType .u64)]

def action (offset : Nat) (body : statement) : statement :=
  .Ssequence (.Sset (tempId 6) (localPlace (tempId (10+offset)) voidPtr))
    (.Ssequence (.Sset (tempId 7) (localPlace (tempId (11+offset)) (intType .s32)))
      (.Ssequence (.Sset (tempId 8) (localPlace (tempId (12+offset)) (intType .u64))) body))

def definition (offset : Nat) (body : statement) : function :=
  { functionBody (params offset) (intType .u64)
    (.Ssequence (action offset body) (.Sreturn (some (Copy.counter (tempId 8))))) with
    fn_temps := temps }

theorem signature (offset : Nat) (body : statement) :
    type_of_fundef (.Internal (definition offset body)) = RecordClient.prototype := rfl

/-- Three staged reads cost three transitions each. Entry, sequence,
resume and return contribute four more. The caller retains all three
parameter slots for the entire body on this target. -/
def bounds (time : StepCost) (peak : CellCost) :=
  costs ⟨fun n => time.val n + 13⟩ ⟨fun n => 20 + peak.val n⟩ CResource.zero

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {ge : genv} {xi : ExternalCalls} {m : mem}
    {body : statement} {time : StepCost} {peak : CellCost} {sourcePost : Contents → Nat → Prop}

def Effect (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start n : Nat)
    (ids : Blocks) (m : mem) (sourcePost : Contents → Nat → Prop) : Resource.Post :=
  fun tr out after => tr = E0 ∧ Realizes h ids after ∧
    Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
    ∃ y len, Agrees h y ids after ∧ sourcePost y len ∧
      PTree.get (tempId 8) out = some (intValue .u64 len)

def Result (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start n : Nat)
    (ids : Blocks) (m : mem) (sourcePost : Contents → Nat → Prop)
    (binds : val → Nat → Prop := fun v len => v = intValue .u64 len) : ReturnPost :=
  fun tr v after => tr = E0 ∧ Realizes h ids after ∧
    Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
    ∃ y len, Agrees h y ids after ∧ sourcePost y len ∧ binds v len

/-- Reuse a verified statement under arbitrary caller continuations.
Only the active frame's old blocks need to survive until the return.
The body may replace the count and modify its live slice. -/
theorem run {offset : Nat} (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (runBody : ∀ {e : env} {fn : function} {k : cont} {le : temp_env} {mid : mem},
      (∀ j, j ≤ offset → PTree.get (Static.poolId 0 j) e = none) →
      Realizes h ids mid → Agrees h w ids mid →
      PTree.get (tempId 6) le = some (ptrValue byte (ids ref.id) start) →
      PTree.get (tempId 7) le = some (intValue .s32 c) →
      PTree.get (tempId 8) le = some (intValue .u64 n) →
      Executes standard (costs time peak CResource.zero) n xi ge fn k e le mid body
        (Effect ref start n ids mid sourcePost)) :
    Returns standard (bounds time peak) n xi ge (.Internal (definition offset body))
      [ptrValue byte (ids ref.id) start,intValue .s32 c,intValue .u64 n] m
      (Result ref start n ids m sourcePost) := by
  let base := Binding.address (tempId (10+offset)) .Tvoid (ids ref.id) (sizeWord (Heap.offset byte start))
  let target := Binding.mk (tempId (11+offset)) (.integer (.fixed .s32)) c arg
  let len := Binding.mk (tempId (12+offset)) (.integer (.fixed .u64)) n s.length
  let ps := [base,target,len]
  have unique : (ps.map Binding.id).Nodup := by
    change [tempId (10+offset),tempId (11+offset),tempId (12+offset)].Nodup
    simp only [List.nodup_cons,List.mem_cons,List.not_mem_nil,or_false,List.nodup_nil,
      and_true,not_or,not_false_eq_true]
    refine ⟨⟨?_,?_⟩,?_⟩
    all_goals intro eq; have := tempId_injective eq; omega
  obtain ⟨e,before,mid,after,frame⟩ := frame_exists ge m unique
  have visible (j : Nat) (inScope : j ≤ offset) : PTree.get (Static.poolId 0 j) e = none := by
    apply Eq.trans (frame_lookup frame.alloc _)
    · exact PTree.gempty ..
    · change tempId (0+1+j) ∉ [tempId (10+offset),tempId (11+offset),tempId (12+offset)]
      simp only [List.mem_cons,List.not_mem_nil,or_false,not_or]
      refine ⟨?_,?_,?_⟩
      all_goals intro eq; have := tempId_injective eq; omega
  have parent := frame.entry_preserves
  unfold definition bounds Result
  rw [show params offset = formals ps from rfl]
  apply frame.returnAfterWithTempsPost temps (t := ⟨fun n => time.val n + 9⟩) (peak := peak)
  intro f k
  let l := create_undef_temps temps
  let first := PTree.set (tempId 6) base.datum l
  let second := PTree.set (tempId 7) target.datum first
  let init := PTree.set (tempId 8) len.datum second
  have root : PTree.get (tempId 6) init = some base.datum :=
    (PTree.gso _ _ (by decide : tempId 6 ≠ tempId 8)).trans
      ((PTree.gso _ _ (by decide : tempId 6 ≠ tempId 7)).trans (PTree.gss _ _ _))
  have needle : PTree.get (tempId 7) init = some target.datum :=
    (PTree.gso _ _ (by decide : tempId 7 ≠ tempId 8)).trans (PTree.gss _ _ _)
  have ran := runBody (fn := f) (k := k) visible (world.unchanged parent)
    (Agrees.unchanged agree parent) root needle (PTree.gss _ _ _)
  have staged := StatementCost.setThenPeak (dst := tempId 8)
    (frame.bound.read (a := len) (.tail _ (.tail _ (.head _))) second) ran
  have staged' := StatementCost.setThenPeak (dst := tempId 7)
    (frame.bound.read (a := target) (.tail _ (.head _)) first) staged
  have full := StatementCost.setThenPeak (dst := tempId 6)
    (frame.bound.read (a := base) (.head _) l) staged'
  apply Total.weaken full
  rintro _ _ ⟨⟨out,changed,rfl,silent,live,outside,y,count,known,res,held⟩,budget⟩
  refine ⟨⟨_,changed,rfl,silent,?_,_,_,temp_exact _ held,rfl,?_⟩,budget⟩
  · apply Mem.unchanged_on_implies _ _ _ _ outside
    intro blk j localBlock valid
    exact ⟨valid,.inl (fun same => localBlock (same.symm ▸ world.valid _ ref.id_lt_next))⟩
  · intro final kept
    refine ⟨live.kept kept world.valid,
      Mem.unchanged_on_trans _ _ changed _ (Mem.unchanged_on_trans _ _ mid _ ?_ ?_) ?_,
      y,count,Agrees.kept known kept (fun j lt _ => world.valid j lt),res,rfl⟩
    · exact Mem.unchanged_on_implies _ _ _ _ parent (fun _ _ z _ => z.1)
    · exact Mem.unchanged_on_implies _ _ _ _ outside (fun b _ z _ =>
        ⟨Mem.valid_block_unchanged_on _ _ _ b parent z.1,z.2⟩)
    · exact Mem.unchanged_on_implies _ _ _ _ kept (fun _ _ z _ => z.1)

end LeanC.Native.ProcedureFrame
