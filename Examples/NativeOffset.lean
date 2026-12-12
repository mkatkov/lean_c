import LeanC.Construction
import Examples.NativeHeapMain

namespace Examples.NativeOffset
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeHeap
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def difference (c : Int) (small : 1 ≤ c ∧ c ≤ 2) :
    CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun n => n.val - c) := by
  have fits : InRange .s64 c := by
    change -9223372036854775808 ≤ c ∧ c < 9223372036854775808
    omega
  refine ⟨.ring .differenceOp .s64 rfl count.term (.literal .s64 c fits), fun n => ?_⟩
  apply IntegerTerm.Evaluates.ring .differenceOp rfl (count.evaluates n) (.literal .s64 c fits)
  have range : InRange .s64 n.val := (count.evaluates n).range
  rw [ringAt, convert_preserves range, convert_preserves fits]
  apply checkInt_some.mpr
  exact ⟨rfl, by
    change -9223372036854775808 ≤ n.val - c ∧ n.val - c < 9223372036854775808
    omega⟩

def previous := difference 1 (by decide)
def before := difference 2 (by decide)
def minusOne : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => -1) :=
  .literal .s64 (-1)
def minusTwo : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => -2) :=
  .literal .s64 (-2)
def zero : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 0) :=
  .literal .s64 0

def base := Heap.Pointer.var (d := element) ptr
def past := base.add (.integer count.term)
def back := Control.tern (.integer previous.term) (.integer minusTwo.term) (.integer minusOne.term) rfl
def forward := Control.tern (.integer previous.term) (.integer before.term) (.integer zero.term) rfl

/-- Write from the one-past pointer. Read from the base. For a singleton
the selected element is the first, otherwise it is the penultimate. -/
def writeAt := past.add back
def readAt := base.add forward
def index (n : Input) : Fin n.val.toNat := ⟨(n.val-2).toNat, by omega⟩

theorem past_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 past n.val.toNat 0 :=
  .add (.var (Nat.zero_le _)) (.checked count n) (by omega) (Nat.le_refl _)

theorem write_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 writeAt (index n).val 1 := by
  have test := Control.EvalIn.checked previous n
  simp only [index]
  by_cases h : n.val - 1 = 0
  · rw [h] at test
    exact .add (past_source n) (.no test (.checked minusOne n)) (by omega) (by omega)
  · have pos : 2 ≤ n.val := by omega
    exact .add (past_source n) (.yes test h (.checked minusTwo n)) (by omega) (by omega)

theorem read_source (n : Input) :
    Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 readAt (index n).val 1 := by
  have test := Control.EvalIn.checked previous n
  simp only [index]
  by_cases h : n.val - 1 = 0
  · rw [h] at test
    exact .add (.var (Nat.zero_le _)) (.no test (.checked zero n)) (by omega) (by omega)
  · have pos : 2 ≤ n.val := by omega
    exact .add (.var (Nat.zero_le _)) (.yes test h (.checked before n)) (by omega) (by omega)

private def integerResult {sz sg} {a : CExpr (ScopedDraft slots) (CIntType sz sg)}
    (p : Control a) (n : Input) (x : Int) : Prop :=
  match sz, sg, a, p with
  | _, _, _, @Control.integer _ _ kind t => intMeaning (bindings n) t.tree = some x
  | _, _, _, _ => True

private theorem result_eq {sz sg} {a : CExpr (ScopedDraft slots) (CIntType sz sg)}
    {p : Control a} {n : Input} {x : Int} {t : Nat} (run : Control.EvalIn (bindings n) p x t) :
    integerResult p n x := by
  cases run with
  | integer h => exact h.correct
  | _ => trivial

theorem too_low (n : Input) (t : Nat) :
    ¬ ∃ j, Heap.Pointer.EvalIn (bindings n) n.val.toNat 0 (base.add (.integer minusOne.term)) j t := by
  intro bad
  obtain ⟨_,x,arg,lo,_⟩ := Heap.Pointer.add_domain.mp bad
  have result : intMeaning (bindings n) minusOne.term.tree = some x := result_eq arg
  have eq : x = -1 := Option.some.inj (result.symm.trans (minusOne.evaluates n).correct)
  omega

/-- Forming p + n produces a pointer without touching the end of the array.
Use an independent temporary so that the original base remains available. -/
theorem form_past (n : Input) {h : CHeap Heap.scalarTarget} {ids : Heap.Blocks}
    {ref : CDynamicMemoryBlock h ⟨element,n.val⟩} {le : temp_env} {m : mem}
    (ready : past.Ready (bindings n) ids ref 0 le m)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) :
    let start := state.State fn (past.addressCode (tempId 6)) k e le m
    let out := Heap.ptrValue element (ids ref.id) n.val.toNat
    Total xi ge start fun xs last =>
      last = .State fn .Sskip k e (PTree.set (tempId 6) out le) m ∧
      Heap.Pointer.Address ids ref n.val.toNat m ∧ Budget start xs last 1 0 0 ∧ events xs = E0 := by
  intro start out
  have fresh : past.Fresh (tempId 6) (bindings n) := by
    constructor
    · decide
    intro i kind x found
    unfold bindings at found
    split at found
    · subst i; decide
    · contradiction
  let c := certifyPointerIn (resources := sourceResources) ctx rules (fun _ : Unit => size n) past (tempId 6)
    (heap := fun _ => h) (count := fun _ => n.val) (fun _ => ref)
    (bindings := fun _ => bindings n) (start := fun _ => 0)
    (pos := fun _ => n.val.toNat) (tests := fun _ => 0)
    (fun _ => past_source n) (fun _ => fresh)
  apply Total.weaken (c.guarantees ((),ids) xi ge fn k e le m ready)
  rintro xs last ⟨⟨_, _, eq, silent, rfl, rfl, _, _, addr⟩, budget, _⟩
  exact ⟨eq, addr, budget, silent⟩

def code := bodyAt writeAt readAt

theorem complete (n : Input) (xi : ExternalCalls) :
    ∃ s, initial_state (harness n code) s ∧
      Total xi (envOf n code) s fun xs last =>
        final_state last (answer n) ∧ events xs = E0 ∧
        Budget s xs last 23 (n.val.toNat * 2 + 8) 0 :=
  completeAt writeAt readAt rfl rfl n (index n) (write_source n) (read_source n) xi

theorem execution (n : Input) :
    ∃ s last steps, initial_state (harness n code) s ∧
      CompCert4Lean.Common.Smallstep.starN (step1 noProviders) (envOf n code) steps s E0 last ∧
      steps ≤ 23 ∧ final_state last (answer n) := by
  obtain ⟨s, start, total⟩ := complete n noProviders
  obtain ⟨xs, last, path, final, silent, bound⟩ := total.execution
  rw [silent] at path
  exact ⟨s,last,_,start,path,bound.time,final⟩

end Examples.NativeOffset
