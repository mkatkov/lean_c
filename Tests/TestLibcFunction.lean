import Tests.TestLibcLimits
import Tests.TestLibcLink
import LeanC.Native.Traversal
import LeanC.Native.LibraryExport
import LeanC.Native.BoundedScan
import LeanC.Native.ByteProbe
import LeanC.Native.PointerReturn
import LeanC.Native.HeapCallStore

namespace LeanC.LibcFunction
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.LibcScan LeanC.LibcMemchr LeanC.LibcLimits
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def limitsAt (n : Nat) := limits n (4 + n * 10) 4 n

theorem ready : Ready limitsAt := by
  intro n
  have inner := (admission_iff n (4+n*10) 4 n).mpr (by omega)
  constructor
  · intro pos
    have single := inner.body pos
    refine CExpr.ResourceProof.derive ⟨single.accepted,?_⟩ ⟨single.additional,?_⟩
    · exact ⟨trivial,(show 7+1 ≤ 4+n*10 by omega),(by decide : 3 ≤ 4)⟩
    · exact ⟨trivial,(show 1+0 ≤ n from pos)⟩
  · refine ⟨inner.accepted,trivial,?_,?_⟩
    · change (scanWork probeExpr).val n + 1 ≤ 4 + n*10
      rw [exact_work]
      omega
    · exact Nat.add_le_add_right (bounds n).2 3
  · exact ⟨inner.additional,trivial,Nat.le_trans (Nat.le_of_eq (Nat.add_zero _)) inner.additional.2⟩

theorem rejects_short_frame : ¬ Ready (fun n => limits n (4+n*10) 3 n) := by
  intro h
  have bad := (h 0).accepted.2.2
  exact (by decide : ¬ 4 ≤ 3) bad.2

variable {ctx : Nat → ScopedDraft slots}

def linked (paid : Ready ctx) := functionImage (definition paid) symbol Pointer.callLayouts

theorem imported (paid : Ready ctx) :
    checkedImport (linked paid) symbol prototype = some (definition paid) := by
  apply (checkedImport_iff (by change [symbol].Nodup; simp)).mpr
  exact ⟨.head _,.head _,rfl⟩

open CompCert4Lean.Common.Globalenvs CompCert4Lean.Lib.Maps

/-- Every permitted slice can be realized by the memory model of the
linked library image. This includes an empty slice at the end. -/
def Covered (p : program) :=
  ∃ initial, Genv.init_mem (Static.image p) = some initial ∧
    ∀ {n start : Nat} {h : CHeap scalarTarget} {count : Int}
      (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n),
      start + n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) →
      ∃ m, let ids := frameBlock initial.nextblock
           Realizes h ids m ∧ Agrees h (LibcBuffer.contents ref xs start) ids m

structure Implements (ctx : Nat → ScopedDraft slots) (p : program) : Prop where
  admitted : Ready ctx
  exactCode : p = linked admitted
  checked : checkedImport p symbol prototype = some (definition admitted)
  covered : Covered p
  invocation : ∀ {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem},
    start + n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) → InRange .s32 c →
    Realizes h ids m → Agrees h (LibcBuffer.contents ref xs start) ids m →
    ∀ (xi : ExternalCalls) (k : cont), call_cont k = k →
      Executes xs (definition admitted) (globalenv p) xi k (ids ref.id) start c m

def deliver (paid : Ready ctx) : {p : program // Implements ctx p} := by
  refine ⟨linked paid,paid,rfl,imported paid,?_,?_⟩
  · obtain ⟨initial,init⟩ := function_initialized (definition paid) symbol Pointer.callLayouts
    refine ⟨initial,init,?_⟩
    intro n start h count ref xs fits range
    obtain ⟨m,world,agree,_⟩ := LibcBuffer.coverage ref xs fits range
      (Volatile.symbols (globalenv (linked paid))) initial
    exact ⟨m,world,agree⟩
  · intro n start h count ref xs c ids m fits range arg world agree
    exact executes ref xs paid fits range arg world agree _

theorem delivery_iff : (∃ p, Implements ctx p) ↔ Ready ctx :=
  ⟨fun ⟨_,h⟩ => h.admitted, fun a => ⟨_,(deliver a).property⟩⟩

/-- Any caller with a visible binding and correctly evaluated arguments
enters the very function for which invocation is proved. -/
theorem dispatch {p : program} (ok : Implements ctx p) {e le args values}
    (visible : PTree.get symbol e = none)
    (actual : ExactArgs (globalenv p) e le m args [voidPtr,intType .s32,intType .u64] values)
    (xi : ExternalCalls) caller k dst tr next :
    step1 xi (globalenv p) (.State caller
        (callCode dst symbol [voidPtr,intType .s32,intType .u64] voidPtr args) k e le m) tr next ↔
    tr = E0 ∧ next = .Callstate (.Internal (definition ok.admitted)) values (.Kcall dst caller e le k) m :=
  checkedImport_entry (by rw [ok.exactCode]; change [symbol].Nodup; simp)
    ok.checked visible actual xi caller k dst tr next

end LeanC.LibcFunction
