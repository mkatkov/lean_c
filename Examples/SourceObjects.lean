import LeanC.ObjectConstruction
import LeanC.StaticConstruction
import Examples.SourceScalar

/-!
The source alone determines which objects exist, how much storage they
occupy, and which value is read on each input. The existing example
names remain valid in clients importing the target modules.
-/
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static

namespace Examples.NativeControl.Wide
open LeanC.Clight.IntegerModel

def guarded := Control.land (.integer input.term)
  (.integer (.division .quotient .u64 rfl input.term input.term))

theorem guarded_source (n : Input) : Control.EvalIn (bindings n) guarded
    (if n.val = 0 then 0 else 1) (if n.val = 0 then 1 else 2) := by
  have arg := Control.EvalIn.checked input n
  unfold guarded
  by_cases zero : n.val = 0
  · rw [ite_eq_left zero, ite_eq_left zero]
    rw [zero] at arg
    exact .andSkip arg
  · rw [ite_eq_right zero, ite_eq_right zero]
    have safe : DivisionSafe .u64 n.val n.val := ⟨zero, fun eq => zero eq |>.elim⟩
    have div := IntegerTerm.Evaluates.division .quotient rfl (input.evaluates n) (input.evaluates n) safe
    change IntegerTerm.Evaluates _ _ (n.val.tdiv n.val) at div
    rw [Int.tdiv_self zero] at div
    exact .andRight arg zero (.integer div)

theorem wideDivisionReady : Control.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) guarded bindings (fun n => if n.val = 0 then 0 else 1) :=
  guarded.prepareConstant fun n => ⟨_,guarded_source n⟩

end Examples.NativeControl.Wide

namespace Examples.NativeStatic

abbrev Scope := ScopedDraft []
/-- The original syntax carries the source vector and its range proof. -/
def table : CExpr Scope (CGlobalStaticMemoryBlock CInt16Type 3) :=
  .lit (.tableLit .I16 true 3 ⟨#[-32768, 0, 32767], rfl⟩ rfl) rfl

def first : CExpr Scope CInt16Type := .index table rfl ⟨0, by decide⟩

def checked := (fromExpr table).val

/-- Two UTF-8 bytes, an embedded zero, an ASCII byte and the terminator. -/
def text : CExpr Scope (CGlobalStaticMemoryBlock (CCharType Unit) 5) :=
  .lit (.strLit "é\x00X" rfl) rfl

def utf8 := (fromExpr text).val

def byte (i : Fin 5) : CExpr Scope (CCharType Unit) := .index text rfl i

def entries : List CheckedStaticLiteral := [utf8,checked,checked]

theorem sizes : poolCells (entries.map cellEntry) = 11 ∧
    poolCells (entries.map byteEntry) = 17 := by decide +kernel

theorem readyText : Prepared (constantContext []) text utf8 := prepareConstant rfl

theorem readyFirst : PreparedIndex (constantContext []) first checked ⟨0,by decide⟩ :=
  prepareIndexConstant ⟨rfl,rfl,rfl,rfl⟩

def frame := ObjectFrame.ofDecls
  [.localVar (.integer (.fixed .u16)),.temp (.integer (.fixed .s32)),.localVar (.floating .binary64)]

def localDouble : LocalObjectRef frame (.floating .binary64) := ⟨2,rfl⟩
theorem localBytes : frame.bytes = 10 := by decide +kernel

end Examples.NativeStatic

namespace Examples.NativeIndex
open Examples.NativeControl.Wide

/-- Use the existing signed table in the scope of the U64 input. -/
abbrev lit := Examples.NativeStatic.checked
def table := lit.expr Scope

def index (i : Input) : Int := if i.val = 0 then 0 else 1
def tests (i : Input) : Nat := if i.val = 0 then 1 else 2

theorem inside (i : Input) : 0 ≤ index i ∧ index i < (lit.source.count : Int) := by
  unfold index
  split <;> decide

theorem invalid :
    Static.lookup lit.source (-1) = none ∧ Static.lookup lit.source 3 = none := ⟨rfl,rfl⟩

def answer (i : Input) : Int := if i.val = 0 then -32768 else 0

theorem read_value (i : Input) : Static.result lit.source (index i) (inside i) = answer i := by
  have h : Static.lookup lit.source (index i) = some (answer i) := by
    unfold index answer
    split <;> rfl
  exact Option.some.inj ((Option.some_get ((lookup_domain lit.source (index i)).mpr (inside i))).trans h)

theorem sourceRead (i : Input) :
    ∃ n, Reads lit.source (bindings i) guarded (answer i) n := by
  rw [← read_value]
  exact ⟨_,reads_result (guarded_source i) (inside i)⟩

theorem ready : PreparedRead (constantContext [CUInt64Type]) table lit guarded bindings answer :=
  prepareReadConstant (resolve_original lit Scope) sourceRead

/-- The fixed three-element table cannot be used under a two-cell cap. -/
abbrev tooSmall := (ScopedDraft.empty [CUInt64Type]).requiring
  (fun _ cells => ∀ n, cells.val n ≤ 2)

theorem insufficient : ¬ PreparedRead tooSmall table lit guarded bindings answer := by
  intro h
  have impossible : 3 ≤ 2 := h.resources.accepted.2 0
  omega

end Examples.NativeIndex
