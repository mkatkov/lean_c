import Examples.SourceAllocation
import Examples.NativeBranch
import LeanC.Native.AllocationBranch

namespace Examples.NativeAdmission
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeResources (EventLimit observable)
open Examples.NativeHeap (element)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev ctx := CContext.setResource (Heap.freshLimits slots) (EventLimit.mk 0)
abbrev rules : Rules ctx.rs := .cons observable .nil

variable {h h' : CHeap Heap.scalarTarget} {ids : Heap.Blocks} {contents : Heap.Contents}
    {ge : genv} {e : env} {le : temp_env} {m : mem}

/-- For U16 even the largest positive I64 count fits a U64 byte count.
The reply is the source allocator's admission input. -/
theorem agrees (i : Input) {action : CAllocationAction h}
    (outcome : CAllocationResult action (request i) (response i) h') :
    decision i ≠ 0 ↔ ∃ ref, outcome.block? = some ref :=
  admission.agrees i outcome

theorem monitored : Heap.PreparedFresh ctx check decision element count response requested id :=
  ⟨fresh.decision,fresh.fits,fresh.accepted,fresh.additional⟩

def delivered := monitored.deliver rules
def code := delivered.val

/-- The same generated code serves both the general capacity and the
restricted domain. The resource requirement changes the proof. -/
theorem same_code :
    (fresh.deliver .nil).val = code ∧ (capped.deliver .nil).val = code := ⟨rfl,rfl⟩

/-- One Clight statement handles negative, zero, refused and granted
requests. The destination is updated only on a grant. -/
theorem execute (i : Input)
    (outcome : CAllocationResult (.fresh (heap := h)) (request i) (response i) h')
    (world : Heap.Realizes h ids m) (agree : Heap.Agrees h contents ids m)
    (init : IntegerMatches (bindings i) le)
    (link : decision i ≠ 0 → Linked ge e (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr)
    (xi : ExternalCalls) (fn : function) (k : cont) :
    let start := state.State fn code k e le m
    Total xi ge start fun xs last =>
      (∃ le' after, last = .State fn .Sskip k e le' after ∧
        Heap.requested outcome ids contents m (Heap.resultId slots) le (events xs) le' after) ∧
      Budget start xs last 6 (i.1.val.toNat * 2 + 8) (i.1.val.toNat * 2 + 8) ∧ (events xs).length = 0 := by
  intro start
  apply Total.weaken (delivered.property i world agree outcome (IntegerBindings.restrict init slots) link)
  rintro xs last ⟨result,time,space,extra,_⟩
  exact ⟨result, ⟨time,space.space,space.exit⟩, Nat.eq_zero_of_le_zero extra⟩

theorem rejected (i : Input) (off : i.1.val ≤ 0 ∨ i.2.val = 0)
    (init : IntegerMatches (bindings i) le)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) :
    let start := state.State fn code k e le m
    Total xi ge start fun xs last => last = .State fn .Sskip k e le m ∧
      events xs = E0 ∧ xs.length = tests i + 1 ∧ Budget start xs last (tests i + 1) 0 0 := by
  have cond := checked i
  have no : decision i = 0 := by unfold decision; exact ite_eq_right (by omega)
  rw [no] at cond
  exact (pure_steps (Heap.request_skipped cond (Heap.resultId slots) (tempId 3) element
    (lowerInteger count.term.tree) xi ge fn k e m (init := init))).weaken
      fun _ _ result => ⟨result.result,result.silent,result.length,result.budget⟩

/-- A nonpositive count does not require an initialized reply temporary
or a valid allocator binding. The identical code stops after two tests. -/
theorem nonpositive (n : Int) (fits : InRange .s64 n) (off : n ≤ 0)
    (found : PTree.get (tempId 0) le = some (intValue .s64 n))
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) :
    Silent xi ge 2 (.State fn code k e le m) (.State fn .Sskip k e le m) := by
  let b : IntegerBindings := fun j => if j = 0 then some (.s64,n) else none
  let arg : CheckedInteger (ScopedDraft slots) (fun _ : Unit => b) (.fixed .s64) (fun _ => n) :=
    .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => fits)
  have ev := Control.EvalIn.checked (CheckedInteger.compare .greaterThan arg (.literal .s64 0)) ()
  have eq : compareAt .greaterThan .s64 n 0 = 0 := by
    rw [compareAt,convert_preserves fits,convert_preserves (show InRange .s64 0 from by decide)]
    change (if decide (0 < n) then (1 : Int) else 0) = 0
    simp [Int.not_lt.mpr off]
  change Control.EvalIn b (.integer positive.term) (compareAt .greaterThan .s64 n 0) 0 at ev
  rw [eq] at ev
  have short : Control.EvalIn b check 0 1 := .andSkip ev
  have init : IntegerMatches b le := by
    intro j kind z val
    unfold b at val
    split at val
    · subst j; cases Option.some.inj val; exact found
    · contradiction
  exact Heap.request_skipped short init _ _ _ _ _ _ _ _ _ _

def inputs (i : Input) : temp_env := PTree.set (tempId 1) (intValue .s32 i.2.val)
  (PTree.set (tempId 0) (intValue .s64 i.1.val) (PTree.empty _))

theorem inputs_match (i : Input) : IntegerMatches (bindings i) (inputs i) := by
  intro j t x h
  match j with
  | 0 =>
    cases Option.some.inj h
    exact (PTree.gso _ _ (show tempId 0 ≠ tempId 1 by decide)).trans (PTree.gss _ _ _)
  | 1 => cases Option.some.inj h; exact PTree.gss _ _ _
  | _+2 => contradiction

def allocation (i : Input) :=
  (Heap.evaluated element count i (CHeap.empty Heap.scalarTarget)).allocate .fresh (response i)

def bytes (i : Input) := if decision i ≠ 0 then i.1.val.toNat * 2 + 8 else 0
def limit (i : Input) := if decision i ≠ 0 then 6 else tests i + 1

/-- Run from the two input temporaries in arbitrary initial memory. The
resulting generation is exactly the one computed by CHeap.allocate. -/
theorem run (i : Input) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont)
    (link : Linked ge e (tempId 3) .EF_malloc [intType .u64] Heap.voidPtr) :
    let start := state.State fn code k e (inputs i) m
    Total xi ge start fun xs last =>
      (∃ le' after, last = .State fn .Sskip k e le' after ∧
        Heap.requested (allocation i).2 (fun _ => m.nextblock) (fun _ _ => none)
          m (Heap.resultId slots) (inputs i) (events xs) le' after) ∧
      Budget start xs last (limit i) (bytes i) (bytes i) ∧ (events xs).length = 0 := by
  intro start
  let ids : Heap.Blocks := fun _ => m.nextblock
  let contents : Heap.Contents := fun _ _ => none
  have world := Heap.Realizes.empty (target := Heap.scalarTarget) ids m
  have agree : Heap.Agrees (CHeap.empty Heap.scalarTarget) contents ids m := Heap.Agrees.empty
  by_cases on : decision i ≠ 0
  · simp only [limit,bytes,ite_eq_left on]
    exact execute i (allocation i).2 world agree (inputs_match i) (fun _ => link) xi fn k
  · have off : i.1.val ≤ 0 ∨ i.2.val = 0 := by
      unfold decision at on
      split at on
      · contradiction
      · omega
    have absent : (allocation i).2.block? = none := by
      cases eq : (allocation i).2.block? with
      | none => rfl
      | some ref => exact (on ((agrees i (allocation i).2).mpr ⟨ref,eq⟩)).elim
    have same := (allocation i).2.unchanged_of_no_block absent
    simp only [limit,bytes,ite_eq_right on]
    apply Total.weaken (rejected i off (inputs_match i) xi ge fn k e m)
    rintro xs last ⟨eq,quiet,_,budget⟩
    exact ⟨⟨_,_,eq,.inr ⟨absent,same,quiet,rfl,rfl,world.no_block _ absent,
      by rw [same]; exact agree⟩⟩,budget,by rw [quiet]; rfl⟩

end Examples.NativeAdmission
