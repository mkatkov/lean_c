import LeanC.Contract.RecordClientCost
import LeanC.Contract.RecordClientLocate

/-! The selected path uses the returned offset, including when the
retained suffix is empty. A miss skips both the equality scan and
the two calls to writers. -/
namespace LeanC.RecordClient
open LeanC.CExpr (Usage Paths)
open LeanC.LibcBuffer (byte)
open LeanC.Native.Heap
open LeanC.ConsumeRecord (remaining partition)
open LeanC.CResource

variable {h : CHeap scalarTarget} {dn : Int} {n : Nat}

private def assign (n : Nat) : RecordSetup.Assign Usage :=
  fun lhs rhs => lhs.assignment rhs n

def selected : Option (Fin n) → Usage
  | none => RecordSetup.onMiss (assign n)
  | some i =>
    (BoundedScan.scanUsage MoveDirection.expr (some (i,())) (List.range (i.val+1))).seq
      ((RecordSetup.beforeMove Usage.seq (assign n)).seq
        (((moveCall.usage (remaining i)).seq (RecordSetup.onMiss (assign n))).seq
          ((RecordSetup.beforeClear Usage.seq (assign n)).seq (fillCall.usage (i.val+1)))))

def path (found : Option (Fin n)) :=
  (searchCall.usage n).seq ((guard.usage n).seq (Usage.unit.seq (selected found)))

def usage (found : Option (Fin n)) : Usage := fun t m =>
  ∃ a b, path found a b ∧ t = a+1 ∧ m = b+5+formals.length

/-- The partition recovers a tighter bound than pricing both writers
on all n bytes. The call expressions include argument and dispatch work. -/
theorem selected_fits
    (found : Option (Fin n)) : (selected found).Fits (48+n*33) 5 := by
  obtain ⟨before,after,save⟩ := RecordSetup.setup_fits n
  cases found with
  | none => exact save.relax (by omega) (by decide)
  | some i =>
    have scan := BoundedScan.scan_fits_of_length MoveDirection.expr (r := some (i,()))
      (tr := List.range (i.val+1)) (by rw [List.length_range]; exact i.isLt)
    have move := moveCall.resource_fits (remaining i)
    have fill := fillCall.resource_fits (i.val+1)
    rw [(locate_cost n).1,(locate_cost n).2] at scan
    rw [(move_cost _).1,(move_cost _).2] at move
    rw [(fill_cost _).1,(fill_cost _).2] at fill
    have := partition i
    exact (scan.seq (before.seq ((move.seq save).seq (after.seq fill)))).relax
      (by omega) (by decide)

theorem usage_fits
    (found : Option (Fin n)) : (usage found).Fits (work.val n) (cells.val n) := by
  have search := searchCall.resource_fits n
  rw [(search_cost n).1,(search_cost n).2] at search
  have test : (guard.usage n).Fits 2 0 := guard.resource_fits n
  have fit := search.seq (test.seq ((Usage.exact_fits 1 0).seq (selected_fits found)))
  obtain ⟨a,b,run⟩ := fit.1
  refine ⟨⟨_,_,a,b,run,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,p,rfl,rfl⟩
  have := fit.2 p
  rw [(cost n).1,(cost n).2]
  change _ ∧ _ + 5 + 3 ≤ 13
  omega

variable {R : Type} [CResourceType R] [CResource R]
    (law : SourceLaw R) (prices : SourceCharges R)

/-- The selected equality scan pays exactly the probes through i.
The caller makes no further pointer comparisons. -/
def locatePaths (i : Fin n) : Paths law := ⟨fun r =>
  ∃ visit : Nat → R, (∀ j ∈ List.range (i.val+1),
    (CExpr.operationPaths law prices MoveDirection.expr none).has (visit j)) ∧
    r = seqCombine (prices.store CUInt64Type)
      (BoundedScan.selected law prices visit true (List.range (i.val+1)))⟩

theorem locatePaths_fits (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (i : Fin n) :
    (locatePaths law prices i).Fits (BoundedScan.charges MoveDirection.expr n prices) := by
  obtain ⟨r,path⟩ := (CExpr.operationPaths_fits (source := MoveDirection.expr)
    (write := none) law prices).1
  refine ⟨⟨_,fun _ => r,fun _ _ => path,rfl⟩,?_⟩
  rintro _ ⟨visit,actual,rfl⟩
  exact law.seq (law.refl _) ((locate_visits ref start i).covered
    MoveDirection.expr law prices visit actual)

private def callPaths (call : CExpr Local Traversal.VoidPtr) (site : CallSite)
    (provider : Nat → SourceCosts) (n : Nat) :=
  CExpr.operationPaths law (SizedCall.quote site.slot provider id n prices) call none

private def decision (branch : Paths law) : Paths law :=
  ⟨fun r => ∃ q, branch.has q ∧ r = law.selected q⟩

def paths (found : Option (Fin n)) : Paths law :=
  let assignments := @RecordSetup.assignmentPath _ _ _ law prices
  let saved := RecordSetup.onMiss assignments
  let selected := match found with
    | none => saved
    | some i =>
      seqCombine (locatePaths law prices i)
        (RecordSetup.onHit assignments
          (seqCombine (callPaths law prices moveCall moveSite MemoryWriter.move.price (remaining i)) saved)
          (callPaths law prices fillCall fillSite MemoryWriter.fill.price (i.val+1)))
  seqCombine (callPaths law prices searchCall searchSite Traversal.search.price n)
    (seqCombine (CExpr.operationPaths law prices guard none) (decision law selected))

private theorem decide_fits {p : Paths law} {x y : R}
    (fit : p.Fits x) (paid : ∀ r, law.covers r x → law.covers (law.selected r) y) :
    (decision law p).Fits y := by
  obtain ⟨a,run⟩ := fit.1
  refine ⟨⟨_,a,run,rfl⟩,?_⟩
  rintro _ ⟨_,path,rfl⟩
  exact paid _ (fit.2 _ path)

theorem paths_fit (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (found : Option (Fin n)) : (paths law prices found).Fits (charges found prices) := by
  obtain ⟨a,b,save⟩ := RecordSetup.setup_paths law prices
  have search := CExpr.operationPaths_fits (source := searchCall) (write := none)
    law (SizedCall.quote searchSite.slot Traversal.search.price id n prices)
  have test := CExpr.operationPaths_fits (source := guard) (write := none) law prices
  cases found with
  | none => exact search.seq (test.seq (decide_fits law save (fun _ h => law.yes _ h)))
  | some i =>
    have moved := CExpr.operationPaths_fits (source := moveCall) (write := none)
      law (SizedCall.quote moveSite.slot MemoryWriter.move.price id (remaining i) prices)
    have clear := CExpr.operationPaths_fits (source := fillCall) (write := none)
      law (SizedCall.quote fillSite.slot MemoryWriter.fill.price id (i.val+1) prices)
    have yes := (locatePaths_fits law prices ref start i).seq
      (a.seq ((moved.seq save).seq (b.seq clear)))
    exact search.seq (test.seq (decide_fits law yes (fun _ h => law.no _ h)))

theorem Admitted.paths_fit {ctx : Local} {limit : R}
    (paid : Admitted (ctx.limiting prices law limit) n)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (found : Option (Fin n)) :
    (seqCombine (paths law prices found) (.single (prices.returning formals.length))).Fits limit :=
  ((RecordClient.paths_fit law prices ref start found).seq
    (Paths.single_fits _)).weaken ((paid.additional found).2.2)

end LeanC.RecordClient
