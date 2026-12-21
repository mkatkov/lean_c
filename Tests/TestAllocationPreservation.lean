import LeanC.Native.Contract.Allocation
import Examples.NativeAdmission

/-! A single U16 request, accepted or declined by the source allocator.
The event-limited client keeps the same delivered statement in both runs. -/
namespace TestAllocationPreservation
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Contracts.Allocation LeanC.Native.AllocationHistory
open Examples.NativeAdmission (Input monitored rules code request response decision)
open Examples.NativeHeap (element)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def input (accept : Bool) : Input :=
  ⟨⟨1,by decide⟩,⟨if accept then 1 else 0,by cases accept <;> decide⟩⟩

/-- Both replies record the same one-cell request. The grant needs
exactly ten accessible bytes, including the header. Refusal uses zero. -/
theorem fresh (accept : Bool) (xi : ExternalCalls) (fn : function) (k : cont) :
    let h := CHeap.empty scalarTarget
    ∃ ids m le obs, obs.request = some ⟨element,1⟩ ∧
      reserved obs = (if accept then 1 else 0) ∧
      let start := state.State fn code k empty_env le m
      Total xi allocatorGlobals start fun xs last =>
        Actual xi allocatorGlobals start xs last ∧ (events xs).length = 0 ∧
        (∀ cap, Fits m xs cap ↔ (if accept then 10 else 0) ≤ cap) ∧
        (if accept then Grant h ids m element obs xs else
          memoryOf last = m ∧ ∀ x ∈ xs, memoryOf x.2 = m) := by
  intro h
  let i := input accept
  obtain ⟨ids,m,le,world,agree,init,link⟩ := monitored.covered i (@ValidContents.empty h)
  obtain ⟨t,out⟩ := h.allocate .fresh (request i) (response i)
  obtain ⟨checked,run,exec⟩ := AllocationHistory.fresh (xi := xi) (fn := fn) (k := k)
    monitored rules i world @agree out init (fun _ => link)
  have history := checked.history _ run
  have amount : reserved (observe out) = (if accept then 1 else 0) := by
    refine history.2.2.2.1.trans ?_
    cases accept <;> rfl
  have answer : (observe out).installed.isSome = accept := by
    have grant : (∃ j, (observe out).installed = some j) ↔ decision i ≠ 0 :=
      (checked.ensures _ run).1.symm
    apply Bool.eq_iff_iff.mpr
    rw [Option.isSome_iff_exists,grant]
    cases accept <;> decide
  refine ⟨ids,m,le,observe out,history.1,amount,?_⟩
  apply Total.weaken exec
  rintro xs last ⟨⟨path,_,corr⟩,_,_,quiet,_⟩
  change Corresponds h ids m element (observe out) xs last at corr
  refine ⟨path,Nat.eq_zero_of_le_zero quiet,?_,?_⟩
  · intro cap
    rw [corr.1,peak,amount,answer]
    cases accept <;> rfl
  · rcases corr.2.2 with ⟨absent,_,same,kept⟩ | grant
    · rw [← answer,absent]
      exact ⟨same,kept⟩
    · rw [← answer,grant.1]
      exact grant

/-- Release a one-cell generation. Its source lookup fails afterwards
and the Clight free call removes its permissions. -/
theorem release (xi : ExternalCalls) (fn : function) (k : cont) :
    ∃ (h : CHeap scalarTarget) (r : CDynamicMemoryBlock h ⟨element,1⟩), ∃ ids m le,
      let start := state.State fn (Examples.NativeAdmission.release.deliver .nil).val k empty_env le m
      Total xi allocatorGlobals start fun xs last =>
        Actual xi allocatorGlobals start xs last ∧ (h.free r).lookup r.id = none ∧
        Free ids m ⟨none,none,some r.id⟩ xs ∧ Dead (memoryOf last) (ids r.id) := by
  obtain ⟨h,⟨r⟩⟩ := Examples.NativeAdmission.release.inhabited
  obtain ⟨ids,m,le,world,agree,link,ptr⟩ :=
    Examples.NativeAdmission.release.covered r (@ValidContents.empty h)
  obtain ⟨checked,run,exec⟩ := AllocationHistory.release (xi := xi) (fn := fn) (k := k)
    Examples.NativeAdmission.release .nil r world @agree link ptr
  refine ⟨h,r,ids,m,le,?_⟩
  apply Total.weaken exec
  rintro xs _ ⟨⟨path,⟨_,_,rfl,_,_,_,_,dead,_⟩,free⟩,_⟩
  exact ⟨path,(checked.ensures _ run).1,free,dead⟩

end TestAllocationPreservation
