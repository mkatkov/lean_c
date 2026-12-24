import LeanC.Contract.PointerBinding

/-! Transfer a checked search continuation to the contents available at
use. A traversal's state is the needle. A change of heap or contents
therefore needs a separate proof for the returned address. -/
namespace LeanC.Contracts.LiveBinding

open BoundedScan LibcScan Native.Heap

variable {h after : CHeap scalarTarget} {count needle : Int} {w now : Contents}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩}
    {n start : Nat} {xs : Bytes n}

/-- A present result denotes the original generation in the supplied
post-state, at an element strictly inside its allocation. -/
def Live (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩) (loc : Option Nat) : Prop :=
  ∀ i, loc = some i → current.id = ref.id ∧ i < count.toNat

/-- Only a consumer that actually reads needs contents to agree. -/
def SameByte (w now : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩) (loc : Option Nat) : Prop :=
  ∀ i, loc = some i → read? now current i = read? w ref i

theorem live_self (a : LibcDifference.Slice w ref start xs) :
    Live ref ref (GuardedRead.address start (memchr xs needle)) := by
  intro i hit
  obtain ⟨j,_,rfl⟩ := Option.map_eq_some_iff.mp hit
  exact ⟨rfl,Nat.lt_of_lt_of_le (Nat.add_lt_add_left j.isLt start) a.1⟩

theorem released {dead : CDynamicMemoryBlock (h.free ref) ⟨LibcBuffer.byte,count⟩}
    {i : Nat} : ¬ Live ref dead (some i) := by
  intro live
  have absent := dead.live
  rw [(live i rfl).1,h.free_dead] at absent
  contradiction

variable {H : Type}

/-- The history projection retains the callee visits in either history
format. The consumer sees exactly the result and final state of this run. -/
def runs (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat) (xs : Bytes n)
    (needle : Int) (visits : H → List Nat)
    (next : Option (Fin n × Unit) → Run Unit Int Int H → Prop) : Behavior Unit Int Int H := fun r =>
  r.initial = needle ∧ ∃ answer,
    traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),r.initial,answer,r.final,visits r.history⟩ ∧ next answer r

/-- A stale or substituted address cannot feed a continuation, even
when both addresses would return identical bytes. -/
def resume (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (next : Option (Fin n × Unit) → Run Unit Int Int H → Prop)
    (answer : Option (Fin n × Unit)) (r : Run Unit Int Int H) : Prop :=
  Live ref current (GuardedRead.address start (answer.map Prod.fst)) ∧ next answer r

/-- The only property of the callee needed for transport. A first-hit
postcondition proves this for every allowed run on the actual input. -/
def Returns (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (needle : Int) : Prop :=
  ∀ {answer final history}, traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
    ⟨(),needle,answer,final,history⟩ → answer.map Prod.fst = memchr xs needle

theorem live_of_run (returns : Returns ref start xs needle)
    {visits : H → List Nat} {next : Option (Fin n × Unit) → Run Unit Int Int H → Prop}
    {r : Run Unit Int Int H}
    (run : runs ref start xs needle visits (resume ref current start next) r) :
    Live ref current (GuardedRead.address start (memchr xs needle)) := by
  obtain ⟨entered,answer,callee,live,_⟩ := run
  rw [entered] at callee
  rw [returns callee] at live
  exact live

/-- Whole-run-set equality preserves even non-hereditary contract
extensions. Agreement is needed only for addresses the callee returns.
This is a change of interpretation of the saved result. Any intervening
operation would still need its own execution proof and charges. -/
theorem transport (returns : Returns ref start xs needle)
    (live : Live ref current (GuardedRead.address start (memchr xs needle)))
    (visits : H → List Nat)
    (before next : Option (Fin n × Unit) → Run Unit Int Int H → Prop)
    (agree : ∀ answer, answer.map Prod.fst = memchr xs needle →
      ∀ r, before answer r ↔ next answer r) :
    runs ref start xs needle visits (resume ref current start next) =
      runs ref start xs needle visits before := by
  funext r
  apply propext
  apply and_congr_right
  intro entered
  apply exists_congr
  intro answer
  apply and_congr_right
  intro run
  rw [entered] at run
  have returned := returns run
  exact ⟨fun ev => (agree _ returned r).mpr ev.2,fun ev =>
    ⟨by rw [returned]; exact live,(agree _ returned r).mp ev⟩⟩

/-- A guarded read needs only the matching byte at a hit. Other bytes
in the slice may be different. -/
theorem guarded {scope : List Type} {p : CVarRef (ScopedDraft scope) Traversal.VoidPtr}
    (ok : ValidContents h w) (valid : ValidContents after now)
    {loc : Option Nat} (same : SameByte w now ref current loc) {x reads} :
    GuardedRead.Eval w ref p (GuardedRead.expr p) loc x reads ↔
      GuardedRead.Eval now current p (GuardedRead.expr p) loc x reads := by
  cases loc with
  | none => rw [GuardedRead.null_iff,GuardedRead.null_iff]
  | some i => rw [GuardedRead.load_iff ok,GuardedRead.load_iff valid,same i rfl]

end LeanC.Contracts.LiveBinding

namespace LeanC.LocalBinding.Pointer
open Contracts Contracts.LiveBinding Native.Heap LibcScan Clight.IntegerModel

variable {h after : CHeap scalarTarget} {count needle : Int} {w now : Contents}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩}
    {n start : Nat} {xs : Bytes n} (b : Pointer)

def consume (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (answer : Option (Fin n × Unit)) (r : Run Unit Int Int (List Nat × List Nat)) :=
  b.use.Eval b.saved w ref (GuardedRead.address start (answer.map Prod.fst)) r.result r.history.2

/-- The provider still searches its original slice. Only the second
expression observes the supplied heap and contents. -/
def resumed (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (current : CDynamicMemoryBlock after ⟨LibcBuffer.byte,count⟩) (now : Contents) (start : Nat)
    (xs : Bytes n) (needle : Int) :=
  LiveBinding.runs ref start xs needle Prod.fst (resume ref current start (b.consume now current start))

include b in
theorem returned (a : LibcDifference.Slice w ref start xs) (needle : Int) :
    Returns ref start xs needle := by
  intro answer final history run
  have first := ((LibcLoop.checked ref xs a.1 (b.ready n)).ensures _ run).1
  exact congrArg (Option.map Prod.fst) first.eq_scan

/-- Preserve the entire observation relation, including any extensions
that refer to a set of runs. The two continuations charge their original
expressions and ask for different evidence about the saved pointer. -/
theorem resumed_eq (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (valid : ValidContents after now)
    (live : Live ref current (GuardedRead.address start (memchr xs needle)))
    (same : b.use = .readByte →
      SameByte w now ref current (GuardedRead.address start (memchr xs needle))) :
    b.resumed ref current now start xs needle = b.runs w ref start xs needle := by
  refine transport (b.returned a needle) live Prod.fst (b.consume w ref start)
    (b.consume now current start) ?_
  intro answer returned r
  unfold consume
  rw [returned]
  cases use : b.use with
  | isNull => exact Iff.rfl
  | readByte => exact guarded ok valid (same use)

/-- A miss bypasses the load. Even changing the generation and forgetting
all known bytes leaves the complete set of runs unchanged. -/
theorem resumed_miss (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (miss : memchr xs needle = none) (valid : ValidContents after now) :
    b.resumed ref current now start xs needle = b.runs w ref start xs needle := by
  apply b.resumed_eq ok a valid
  all_goals simp [Live,SameByte,miss,GuardedRead.address]

/-- Exact post-state requirements for retaining the original result and
history. The charges cover only the registered body. If an intervening
operation produced this state, its cost and effects remain separate. -/
theorem resume_iff {ctx : Nat → ScopedDraft b.scope} (ready : b.Prepared ctx)
    (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (arg : InRange .s32 needle) (valid : ValidContents after now) :
    CContext.Satisfies (ctx n) (b.spec start xs needle) (fun _ _ => False)
      (b.resumed ref current now start xs needle) b.body.work b.body.cells b.body.charges ↔
    Live ref current (GuardedRead.address start (memchr xs needle)) ∧
      (b.use = .readByte → SameByte w now ref current (GuardedRead.address start (memchr xs needle))) := by
  have returns : Returns ref start xs needle := b.returned a needle
  constructor
  · intro sat
    obtain ⟨r,run,_,entered⟩ := sat.covers () needle rfl
    refine ⟨live_of_run returns run,?_⟩
    intro read i atHit
    obtain ⟨j,hit,rfl⟩ := Option.map_eq_some_iff.mp atHit
    have correct : r.result = b.use.value xs r.initial := (sat.ensures _ run).1
    rw [entered,read,PointerUse.value,GuardedRead.value,hit,ite_eq_right (by simp)] at correct
    obtain ⟨_,answer,callee,_,observed⟩ := run
    rw [entered] at callee
    unfold consume at observed
    rw [read,returns callee,hit,correct] at observed
    have seen : GuardedRead.Eval now current b.saved (GuardedRead.expr b.saved)
        (some (start+j.val)) (convertInt .u8 needle) r.history.2 := observed
    exact ((GuardedRead.load_iff valid).mp seen).1.trans (a.read_hit hit).2.symm
  · rintro ⟨live,same⟩
    rw [b.resumed_eq ok a valid live same]
    exact b.source ready ok a arg

end LeanC.LocalBinding.Pointer
