import LeanC.Native.ScanBranch
import LeanC.Native.ByteTransfer
import LeanC.Native.PointerEquality
import LeanC.Contract.MoveDirection

namespace LeanC.Native.Transfer
open LeanC.Native.Resource LeanC.Native.Heap LeanC.ByteTransfer
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.LibcBuffer (byte)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

open CompCert4Lean.Lib.Integers CompCert4Lean.Cfrontend

variable {h : CHeap scalarTarget} {dn sn : Int} {start off n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w : Contents} {xs : LibcScan.Bytes n} {ids : Blocks}
    {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem}

/-- Source slots 0 and 1 hold the two roots. The scan and transfer
can share slot 2 because the transfer initializes its own cursor. -/
def directionProbe : expr :=
  .Ebinop .Oeq (.Etempvar (tempId 0) (ptrType byte))
    (address (tempId 2) false 1) (intType .s32)

theorem direction_exact (fits : start+n ≤ dn.toNat) (source : off+n ≤ sn.toNat)
    (world : Realizes h ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 1) le = some (ptrValue byte (ids src.id) off)) (i : Fin n) :
    ExactValue ge e (Copy.remaining le (tempId 2) i.val) m directionProbe
      (intValue .s32 (truthInt (MoveDirection.probe dst start src off i).isSome)) := by
  have b : (MoveDirection.probe dst start src off i).isSome =
      decide ((dst.id,start) = (src.id,off+i.val)) := by
    unfold MoveDirection.probe
    split <;> simp_all only [Option.isSome_some,Option.isSome_none,decide_true,decide_false]
  rw [b]
  have := i.isLt
  exact equal_address (dst := dst) (src := src) world (by omega) (by omega) rfl rfl
    (temp_exact _ ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 2)).trans root))
    (address_exact src source false i count input (by decide) (by decide))

def moveCode := ScanBranch.code (tempId 2) extent directionProbe
  (transferCode true) (transferCode false)

def moveBounds := ScanBranch.cost bounds

/-- The scan and transfer share a cursor. A miss resets it, a match
at the first cell already has cursor zero, and a positive cursor
selects the reverse copy. No direction argument enters the code. -/
theorem runMove {ctx : ScopedDraft ByteOffset.scope}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (paid : MoveDirection.Admitted ctx n)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 1) le = some (ptrValue byte (ids src.id) off)) :
    Executes standard moveBounds n xi ge fn k e le m moveCode
      (result (move dst start fits ok source) ids (tempId 2) le m) := by
  have checked := MoveDirection.construct (dst := dst) fits ok source paid
  obtain ⟨r,run,_⟩ := checked.covers () w ⟨rfl,ok⟩
  obtain ⟨p,visits,tests⟩ := run.2.1.2.2
  have decision : ScanBranch.selected r.history.1.1 = reverseNeeded dst start src off n := by
    rw [← MoveDirection.correct (checked.history _ run).1]
    cases r.history.1.1 <;> rfl
  apply ScanBranch.run visits source.length rfl rfl
  · intro i _
    exact temp_exact _ ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 2)).trans count)
  · intro i visited
    have eq : p i = MoveDirection.probe dst start src off i :=
      ((MoveDirection.body_iff fits source.1 _).mp (tests i visited)).2
    rw [eq]
    exact direction_exact fits source.1 world count root input i
  · let prev := Copy.remaining le (tempId 2) (ScanBranch.result r.history.1.1)
    have arm := runTransfer (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
      (le := prev) fits ok source (move_safe dst start src off n) world agree
      ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 2)).trans count)
      ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 2)).trans root)
      ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 2)).trans input)
    have keep : Copy.remaining prev (tempId 2) n = Copy.remaining le (tempId 2) n := by
      unfold prev Copy.remaining
      erw [PTree.set2]
    rw [decision,show (if reverseNeeded dst start src off n then transferCode true else transferCode false)
        = transferCode (reverseNeeded dst start src off n) by cases reverseNeeded dst start src off n <;> rfl]
    unfold result at arm
    rw [keep] at arm
    exact arm

end LeanC.Native.Transfer
