import LeanC.ObjectConstruction
import LeanC.StaticConstruction
import LeanC.Program
import Examples.SourceScalar

/-!
The source alone determines which objects exist, how much storage they
occupy, and which value is read on each input. The existing example
names remain valid in clients importing the target modules.
-/
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static

namespace Examples.NativeControl.Wide
open LeanC.Clight.IntegerModel

/-- The denominator is available only on the selected inputs. -/
def nonzero := input.atInputs (fun i : {i : Input // i.val ≠ 0} => i.val)
def quotient := nonzero.dividePromoted .quotient nonzero
  (fun i => ⟨i.property,fun eq => (i.property eq).elim⟩)

abbrev division := (Control.Computes.integer input).land (.integer quotient)
def guarded := division.control

theorem guarded_source : Control.Computes guarded bindings
    (fun n => if n.val = 0 then 0 else 1) (fun n => if n.val = 0 then 1 else 2) := by
  refine division.result ?_
  intro i
  by_cases zero : i.val = 0
  · simp only [dite_eq_left zero,ite_eq_left zero]
  · have one : divValue .quotient i.val i.val = 1 := Int.tdiv_self zero
    simp only [dite_eq_right zero,ite_eq_right zero,one,ite_eq_left (show (1 : Int) ≠ 0 by decide)]

theorem wideDivisionReady : Control.Prepared
    (((ScopedDraft.empty [CUInt64Type]).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) guarded bindings (fun n => if n.val = 0 then 0 else 1) :=
  guarded_source.prepareConstant

/-- The high word is nonzero. No input ever selects the division. -/
def high : CheckedInteger Scope bindings (.fixed .s64) (fun _ => 4294967296) := .literal _ _
abbrev Unreachable := { _i : Input // (4294967296 : Int) = 0 }
theorem unreachable : ¬ Nonempty Unreachable := by
  rintro ⟨⟨_,bad⟩⟩
  contradiction

def unused := high.atInputs (fun i : Unreachable => i.val)
def dead := unused.dividePromoted .quotient (.literal .s64 0)
  (fun i => (unreachable ⟨i⟩).elim)
abbrev disjunction := (Control.Computes.integer high).lor (.integer dead)
def skipped := disjunction.control
theorem skipped_source : Control.Computes skipped bindings (fun _ => 1) (fun _ => 1) :=
  disjunction

theorem dead_denied (ctx : Scope) : ¬ dead.scalar.Prepared ctx :=
  fun h => unreachable h.domain

theorem skippedReady : Control.Prepared (CExpr.constantLimits [CUInt64Type])
    skipped bindings (fun _ => 1) :=
  skipped_source.prepareConstant

def byte : CheckedInteger Scope bindings (.fixed .u8) (fun _ => 255) := .literal _ _
abbrev promotion := (Control.Computes.integer input).select
  ((Control.Computes.integer byte).atInputs (fun i : {i : Input // i.val ≠ 0} => i.val))
  ((Control.Computes.integer byte).atInputs (fun i : {i : Input // i.val = 0} => i.val))
def promoted := promotion.control

theorem byte_result : Control.Computes promoted bindings (fun _ => 255) (fun _ => 1) := by
  intro i
  have h := promotion i
  by_cases zero : i.val = 0
  · simp only [dite_eq_left zero] at h
    exact h
  · simp only [dite_eq_right zero] at h
    exact h

theorem promotedReady : Control.Prepared (CExpr.constantLimits [CUInt64Type])
    promoted bindings (fun _ => 255) :=
  byte_result.prepareConstant

/-- Switching the operator changes which inputs evaluate the quotient. -/
def wrongGuard := Control.lor (.integer input.term) (.integer quotient.term)
theorem wrong_guard_denied (ctx : Scope) (spec : Input → Int) :
    ¬ Control.Prepared ctx wrongGuard bindings spec := by
  intro ready
  let i : Input := ⟨0,by decide⟩
  obtain ⟨_,h⟩ := ready.defined i
  rcases (Control.eval_iff _ _ _ _).mp h with ⟨_,_,left,nz,_⟩ | ⟨_,_,_,_,right,_⟩
  · exact nz (left.unique (.checked input i)).1
  · obtain ⟨_,run⟩ := (Control.eval_iff _ _ _ _).mp right
    have bad := run.correct
    change (none : Option Int) = some _ at bad
    contradiction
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

namespace Examples.CopyIndex
open LeanC.Clight.IntegerModel Static.Copy

def table : CExpr DraftCtx (CGlobalStaticMemoryBlock CUInt16Type 3) :=
  .lit (.tableLit .I16 false 3 ⟨#[2,0,1],rfl⟩ rfl) rfl

def lit := (fromExpr table).val
def src : Fin lit.source.count := ⟨0,by decide⟩
def dst : Fin lit.source.count := ⟨2,by decide⟩
abbrev slots := [Signature]
def callee : Callee slots := ⟨0,rfl⟩

def contents (x : Int) (j : Fin lit.source.count) := if j = src then x else if j = dst then 1 else 0
def data (i : Fin 3) := contents i.val

def copy : Returning lit (updated lit src dst) (fun s => convertInt .s32 (s dst)) :=
  ⟨.one (.copy src dst),.cell dst⟩

/-- The copy changes the value returned by the call and the caller's
load. Looking up the old index or loading from the old table is wrong. -/
theorem changed :
    (∀ j, element lit.source j = data 2 j) ∧
    data 2 dst = 1 ∧ data 2 ⟨1,by decide⟩ = 0 ∧
    updated lit src dst (data 2) dst = 2 ∧ result copy data id 2 = 2 := by
  decide +kernel

theorem ready : Copy.Prepared copy callee data id (constantContext slots) :=
  Copy.prepareConstant copy callee data id (by intro eq; cases eq)
    (by intro i; unfold Valid; revert i; decide) (by decide)

abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

theorem fits_iff (work cells : Nat) :
    Copy.Prepared copy callee data id (budget work cells) ↔ 12 ≤ work ∧ 3 ≤ cells := by
  rw [show Copy.Prepared copy callee data id (budget work cells) ↔ _ from
    Copy.fits_iff copy callee data id work cells]
  exact ⟨fun h => h.2.2.2.2,fun h => ⟨ready.admitted.writable,ready.domain,ready.valid,ready.selected,h⟩⟩

/-- The old index is valid. Copying 3 into its cell makes this invocation
unsafe for a three-element array, regardless of the resource limit. -/
theorem invalid (ctx : ScopedDraft slots) (index : Unit → Fin lit.source.count) :
    ¬ Copy.Prepared copy callee (fun _ => contents 3) index ctx := by
  intro h
  have eq : (3 : Int) = (index ()).val := h.selected ()
  have lt : (index ()).val < 3 := (index ()).isLt
  omega

/-- Both writes read their actual input state. In reverse order, the last
cell would contain the old middle value, zero, on every input. -/
def middle : Fin lit.source.count := ⟨1,by decide⟩

def twice : Returning lit (fun s => updated lit middle dst (updated lit src middle s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy src middle)) (.one (.copy middle dst)),.cell dst⟩

theorem twice_ready : Copy.Prepared twice callee data id (constantContext slots) :=
  Copy.prepareConstant twice callee data id ready.admitted.writable
    ready.valid (by decide)

def definition : CFunc.{0} := .withSteps twice twice_ready.admitted

theorem changed_twice :
    (∀ i j, (twice.run (data i)).1 j = (i.val : Int)) ∧
    (∀ i, result twice data id i = (i.val : Int)) := by decide +kernel

theorem body_rejected : ¬ Admitted twice (budget 13 3).requiresCost := by
  intro h
  have bad : 14 ≤ 13 := (h.accepted.2 0).1
  omega

theorem read_rejected : ¬ Copy.Prepared twice callee data id (budget 16 3) := by
  intro h
  have bad : 17 ≤ 16 := (h.resources.accepted.2 0).1
  omega

def registry : CProgram.{0} :=
  ⟨[⟨[definition],[cellEntry lit]⟩],0,[cellEntry lit],(budget 14 3).requiresCost⟩

theorem registered : ProgramMeetsSpec registry := by
  refine mkProgramMeetsSpec registry ⟨definition,rfl⟩ ?_ ?_ ?_ ?_
  · intro f hf
    obtain rfl := List.mem_singleton.mp (show f ∈ [definition] from hf)
    exact .steps
  · intro _ h
    exact False.elim (List.not_mem_nil h)
  · intro _ h
    exact False.elim (List.not_mem_nil h)
  · exact ⟨trivial,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩

theorem registry_rejected :
    ¬ ProgramMeetsSpec {registry with requiresCost := (budget 14 2).requiresCost} := by
  intro h
  have bad : 3 ≤ 2 := (h.cost.2 0).2
  omega

end Examples.CopyIndex
