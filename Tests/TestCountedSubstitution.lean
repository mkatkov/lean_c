import LeanC.Contract.Counted
import Tests.TestLibcRegisterSource

/-! These clients ask for first-hit semantics and a cap on the number
of visits. The stronger published guarantee fixes their exact order too.
The contents and saved arguments are explicit hypotheses. Both costs
and semantic claims use the count recovered from those arguments. -/
namespace Tests.CountedSubstitution

open LeanC LeanC.BoundedScan LeanC.Contracts LeanC.Contracts.Counted
open LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Heap
open LeanC.LibcScan LeanC.LibcDifference Tests.LibcRegister

variable {n : Nat} {S A : Type}

/-- Replace the exact prefix constraint by its length bound alone. -/
def capped (c : Contract Unit (Option (Fin n × A)) S Empty (List Nat)) :
    Contract Unit (Option (Fin n × A)) S Empty (List Nat) :=
  {c with history := fun r => r.history.length ≤ n}

theorem relax (c : Contract Unit (Option (Fin n × A)) S Empty (List Nat))
    (bound : ∀ r, c.history r → r.history.length ≤ n) :
    c.Refines (capped c) (fun _ _ => False) :=
  Contract.Refines.of_permits (a := c) (b := capped c) (fun _ _ h => h)
    (fun r h => ⟨h.1,h.2.1,h.2.2.1,bound r h.2.2.2⟩)
    (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩) (fun h => h.extensions)

variable {h : CHeap scalarTarget} {w : Contents} {count count' : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {other : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩}
    {start off : Nat} {xs ys : Bytes n} {frame : Arguments.Frame}

abbrev SearchUse (ok : ValidContents h w) (a : Slice w ref start xs)
    (frame : Arguments.Frame) (needle : Int) :=
  VerifiedInvocation declarations searchSite (Source.search ok a)
    (capped ((traversalSpec Traversal.search.expr (LibcLoop.inv xs) (matchByte xs)).activation
      Traversal.search.params)) frame needle (ScopedDraft.empty (LibcRegistry.callerScope compareLib))
    searchCall (8+10*n) 4 LibcLimits.loads Examples.CopyIndex.countLaw ⟨n+1⟩

theorem search_iff (ok : ValidContents h w) (a : Slice w ref start xs)
    (frame : Arguments.Frame) (needle : Int) :
    SearchUse ok a frame needle ↔ Arguments.Search frame searchCall ref start needle n := by
  refine ⟨fun use => use.arguments,fun actual => ?_⟩
  have pub := publish (site := searchSite) (ready := LibcFunction.ready)
    (Source.search ok a) searchFound ⟨rfl,rfl,rfl⟩
    (relax _ (fun _ hist => by exact hist.2))
  exact pub.invoke registered actual selections.2.1 (searchPaid n).1 (searchPaid n).2

theorem search (ok : ValidContents h w) (a : Slice w ref start xs)
    {needle : Int} (actual : Arguments.Search frame searchCall ref start needle n) :
    (∃ result trace,
      traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
        ⟨(),needle,result,needle,trace⟩ ∧
      First (matchByte xs needle) 0 result ∧ trace.length ≤ n) ∧
    ((registered.prices LibcLimits.loads n).invoke (LibcRegistry.callerScope compareLib)
      searchSite).val = n ∧ (searchCall.usage n).Fits (8 + 10*n) 4 := by
  have use := (search_iff ok a frame needle).mpr actual
  obtain ⟨spec,runAt,price,fits,_⟩ := use.guarantees
  refine ⟨?_,(congrArg ExactCount.val price).trans (LibcRegistry.body_loads n),fits⟩
  obtain ⟨⟨_,u,r,t,tr⟩,run,_,eq⟩ := runAt
  change u = needle at eq
  subst u
  obtain ⟨first,same⟩ := spec.ensures _ run
  change t = needle at same
  subst t
  exact ⟨r,tr,run,first,spec.history _ run⟩

abbrev ComparisonUse (ok : ValidContents h w) (a : Slice w ref start xs)
    (b : Slice w other off ys) (frame : Arguments.Frame) :=
  VerifiedInvocation declarations compareSite (Source.compare ok a b)
    (capped (((traversalSpec Traversal.compare.expr inv
      (fun _ => difference xs ys)).keeping 1).activation Traversal.compare.params))
    frame () (ScopedDraft.empty compareScope) compareCall (8+12*n) 5
    LibcLimits.loads Examples.CopyIndex.countLaw ⟨n*2+1⟩

theorem comparison_iff (ok : ValidContents h w) (a : Slice w ref start xs)
    (b : Slice w other off ys) (frame : Arguments.Frame) :
    ComparisonUse ok a b frame ↔ Arguments.Compare frame compareCall ref start other off n := by
  refine ⟨fun use => use.arguments,fun actual => ?_⟩
  have pub := publish (site := compareSite) (ready := LibcDifference.ready)
    (Source.compare ok a b) compareFound ⟨rfl,rfl,rfl⟩ (relax _ (fun _ hist => by exact hist.2))
  exact pub.invoke registered actual selections.1 (comparePaid n).1 (comparePaid n).2

theorem comparison (ok : ValidContents h w) (a : Slice w ref start xs)
    (b : Slice w other off ys) (actual : Arguments.Compare frame compareCall ref start other off n) :
    (∃ result trace,
      traversals inv (body w ref other start off) ⟨(),(),result,(),trace⟩ ∧
      First (difference xs ys) 0 result ∧ trace.length ≤ n) ∧
    ((registered.prices LibcLimits.loads n).invoke compareScope compareSite).val = n*2 ∧
    (compareCall.usage n).Fits (8 + 12*n) 5 := by
  have use := (comparison_iff ok a b frame).mpr actual
  obtain ⟨spec,runAt,price,fits,_⟩ := use.guarantees
  refine ⟨?_,(congrArg ExactCount.val price).trans (LibcLimits.two_buffers n),fits⟩
  obtain ⟨⟨_,_,r,_,tr⟩,run,_,_⟩ := runAt
  exact ⟨r,tr,run,(spec.ensures _ run).1,spec.history _ run⟩

/-- A constant-zero postcondition changes neither the prototype nor the
two resource clauses. Unequal slices exclude that promise. -/
theorem reject_zero (ok : ValidContents h w) (a : Slice w ref start xs)
    (b : Slice w other off ys) (different : ∃ i, xs i ≠ ys i) :
    let c := ((traversalSpec Traversal.compare.expr inv
      (fun _ => difference xs ys)).keeping 1).activation Traversal.compare.params
    ¬ Published declarations compareSite (Source.compare ok a b)
      {c with ensures := fun _ _ result _ => (result.map Prod.snd).getD 0 = 0} := by
  intro c wrong
  obtain ⟨r,run,_,_⟩ := wrong.holds.covers () () trivial
  have zero := wrong.holds.ensures _ run
  have first : First (difference xs ys) 0 r.result :=
    (Traversal.compare.correct LibcDifference.ready n ok a b).ensures r run |>.1
  change (r.result.map Prod.snd).getD 0 = 0 at zero
  cases eq : r.result with
  | none =>
    obtain ⟨i,ne⟩ := different
    rw [eq] at first
    have hit := first i (Nat.zero_le _)
    simp [difference,Int.sub_eq_zero,ne] at hit
  | some p =>
    obtain ⟨i,d⟩ := p
    rw [eq] at first zero
    change d = 0 at zero
    have hit := first.2.1
    simp [difference,zero] at hit

/-- Even after relaxing the history cap, an extra clause cannot prohibit
all visits on a nonempty search. This uses the inhabited slice domain. -/
theorem reject_no_reads (ok : ValidContents h w) (a : Slice w ref start xs)
    (positive : 0 < n) :
    let c := (traversalSpec Traversal.search.expr (LibcLoop.inv xs)
      (matchByte xs)).activation Traversal.search.params
    ¬ Published declarations searchSite (Source.search ok a)
      ((capped c).extend (fun runs => ∀ r, runs r → r.history = [])) := by
  intro c wrong
  obtain ⟨state,allowed⟩ := wrong.domain
  obtain ⟨r,run,_,_⟩ := wrong.holds.covers () state allowed
  have empty := (extend_iff.mp wrong.holds).2 r run
  obtain ⟨_,_,_,v,_⟩ := run
  have length := v.count.1
  rw [empty,List.length_nil] at length
  cases eq : r.result with
  | none => rw [eq,stop] at length; omega
  | some pair => cases pair; rw [eq,stop] at length; omega

end Tests.CountedSubstitution
