import LeanC.Native.BranchResources
import LeanC.Native.ByteProbe
import LeanC.Native.PointerValidity

/-! A saved void pointer is tested once. The null arm does not require
a readable address. The other arm uses the same pointer in the same
memory for the byte load and promotes the result to signed int. -/
namespace LeanC.Native.GuardedRead

open LeanC.Native.Resource LeanC.Native.Aggregate LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def test (p : ident) := expr.Eunop .Onotbool (.Etempvar p voidPtr) (intType .s32)

def read (p : ident) := intCastCode .s32
  (Pointer.loadCode Copy.byte (.Ecast (.Etempvar p voidPtr) (ptrType Copy.byte)))

def code (p dst : ident) := statement.Sifthenelse (test p)
  (.Sset dst (integerLiteral .s32 0)) (.Sset dst (read p))

def cost := selectedBounds 1 pureCosts pureCosts

variable {ge : genv} {e : env} {le : temp_env} {m : mem}
    {p dst : ident} {v : val} {x : Int} {b : block} {i : Nat}
    {size : Nat} {xi : ExternalCalls} {fn : function} {k : cont} {post : Post}

theorem null_test (held : PTree.get p le = some Vnullptr) :
    ExactValue ge e le m (test p) (intValue .s32 1) :=
  unary_exact _ (temp_exact voidPtr held) rfl

/-- On null the only successor assigns a literal. This holds even in a
memory with no readable bytes. -/
theorem skip_read (held : PTree.get p le = some Vnullptr) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) (dst : ident) tr next :
    step1 xi ge (.State fn (code p dst) k e le m) tr next ↔
      tr = E0 ∧ next = .State fn (.Sset dst (integerLiteral .s32 0)) k e le m :=
  (null_test (ge := ge) (e := e) (m := m) held).step_if rfl (by decide) xi fn
    (.Sset dst (integerLiteral .s32 0)) (.Sset dst (read p)) k tr next

theorem hit_test (held : PTree.get p le = some (ptrValue Copy.byte b i))
    (weak : Mem.weak_valid_pointer m b (Ptrofs.unsigned (sizeWord (offset Copy.byte i))) = true) :
    ExactValue ge e le m (test p) (intValue .s32 0) := by
  apply unary_exact _ (temp_exact voidPtr held)
  change (if Mem.weak_valid_pointer m b (Ptrofs.unsigned (sizeWord (offset Copy.byte i)))
      then some true else none).map (fun z => Val.of_bool (!z)) = _
  rw [ite_eq_left weak]
  rfl

theorem read_exact (held : PTree.get p le = some (ptrValue Copy.byte b i))
    (load : Mem.loadv .Mint8unsigned m (ptrValue Copy.byte b i) =
      some (scalarDatum Copy.byte.kind x)) (range : InRange .u8 x) :
    ExactValue ge e le m (read p) (intValue .s32 x) :=
  Scan.promote_byte rfl (Scan.load_byte (b := b) (j := i) (cast_exact _ (temp_exact voidPtr held) rfl)
    load) range

theorem test_exact {isNull : Bool} (held : PTree.get p le = some v)
    (miss : isNull = true → v = Vnullptr)
    (hit : isNull = false → ∃ b i, v = ptrValue Copy.byte b i ∧
      Mem.weak_valid_pointer m b (Ptrofs.unsigned (sizeWord (offset Copy.byte i))) = true) :
    ExactValue ge e le m (test p) (intValue .s32 (truthInt isNull)) := by
  cases isNull with
  | true => rw [miss rfl] at held; exact null_test held
  | false =>
    obtain ⟨b,i,rfl,weak⟩ := hit rfl
    exact hit_test held weak

/-- The pointer's weak validity justifies testing it. A successful
load additionally requires the byte in the current memory. -/
theorem executes {isNull : Bool} (held : PTree.get p le = some v)
    (miss : isNull = true → v = Vnullptr)
    (hit : isNull = false → ∃ b i, v = ptrValue Copy.byte b i ∧
      Mem.weak_valid_pointer m b (Ptrofs.unsigned (sizeWord (offset Copy.byte i))) = true ∧
      Mem.loadv .Mint8unsigned m v = some (scalarDatum Copy.byte.kind x) ∧ InRange .u8 x)
    (finish : post E0 (PTree.set dst (intValue .s32 (if isNull then 0 else x)) le) m) :
    Executes standard cost size xi ge fn k e le m (code p dst) post := by
  have guard : ExactValue ge e le m (test p) (intValue .s32 (truthInt isNull)) :=
    test_exact held miss (fun h => by
      obtain ⟨b,i,eq,weak,_⟩ := hit h
      exact ⟨b,i,eq,weak⟩)
  have range : InRange .s32 (truthInt isNull) := by cases isNull <;> decide
  refine Executes.selected (extras := .nil) (guardCost := .nil) (yesCost := .nil) (noCost := .nil)
    (y := pureCosts) (n := pureCosts) (limit := 1)
    (.next (guard.step_if rfl range xi fn _ _ k) rfl (.done _)) (Nat.le_refl 1) ?_ ?_
  · intro nonzero
    have eq : isNull = true := by cases isNull <;> first | rfl | contradiction
    rw [ite_eq_left eq] at finish
    exact Executes.set (integerLiteral_exact .s32 0) (standard_tick size _ _ rfl) finish
  · intro zero
    have eq : isNull = false := by cases isNull <;> first | rfl | contradiction
    rw [ite_eq_right (by simp [eq])] at finish
    obtain ⟨b,i,rfl,_,loaded,valid⟩ := hit eq
    exact Executes.set (read_exact held loaded valid) (standard_tick size _ _ rfl) finish

end LeanC.Native.GuardedRead
