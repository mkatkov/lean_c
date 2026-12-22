import Tests.TestLibcRegister

/-!
Can two uses of the same declaration take distinct lengths without
charging both at the longer length? This checks the source paths for
two invocations, given their respective argument environments. The first
result is discarded. No hosting program or state change is assumed.
-/
namespace Tests.LibcPrice
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.SizedCall
open LeanC.Tests.LibcLink Tests.LibcRegistry Tests.LibcLimits
open Examples.CopyIndex (countLaw)

variable (client : CProgram.{0})

def lengthTerm : IntegerTerm (ScopedDraft (callerScope client)) (.fixed .u64) :=
  .temp ⟨((programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature).length + 2,
    by
      let global := (programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature
      change (global ++ Memchr.formals)[global.length + 2]? = some CUInt64Type
      rw [List.getElem?_append_right (Nat.le_add_right _ _), Nat.add_sub_cancel_left]
      rfl⟩

def count (env : IntegerBindings) (n : Nat) :=
  CountAt Memchr.params (Memchr.args work cells client) ⟨2,by decide⟩ (lengthTerm client) env n

def env (n : Nat) : IntegerBindings := fun slot =>
  if slot = ((programFuncs (client.appendLibrary (Memchr.library work cells))).map CFunc.signature).length + 2
  then some (.u64,n) else none

theorem count_iff (n m : Nat) (fits : InRange .u64 n) :
    count client (env client n) m ↔ m = n := by
  have real : count client (env client n) n :=
    ⟨HEq.rfl,.temp _ (by simp [env]; rfl) fits⟩
  exact ⟨fun other => CountAt.unique other real,fun eq => eq.symm ▸ real⟩

abbrev cost (n : Nat) : SourceCosts :=
  useCost (source client) (site client) (only_call client) body n

theorem cost_value (n : Nat) : (cost client n loads).val = n + 1 := by
  let prices := SizedCall.quote (site client).slot body id n loads
  change 0 + (0 + (0 + ((prices.invoke (callerScope client) (site client)).val + 1))) = _
  simp only [prices,quote_same,body_loads,id_eq,Nat.zero_add]

/-- Independent invocation limits are not a joint allowance. Both
dispatches and both activations must fit the same outer cap. -/
theorem seq_iff (n m cap : Nat) :
    ((ScopedDraft.empty (callerScope client)).limiting loads countLaw ⟨cap⟩).requiresResources
      (SourceCosts.seq (cost client n) (cost client m)) ↔ n + m + 2 ≤ cap := by
  change True ∧ (cost client n loads).val + (cost client m loads).val ≤ cap ↔ _
  rw [cost_value,cost_value,true_and]
  omega

private theorem time_eq (k : Nat) : exprTimeFn (source client) k = 8 + 10*k := by
  change 3 + ((BoundedScan.scanWork LibcMemchr.probeExpr).val k + 1) + 1 = _
  rw [exact_work]
  omega

private theorem space_eq (k : Nat) : exprMemFn (source client) k = 4 := by
  change max 0 (max 0 (max 0 (cells k))) = _
  simp only [Nat.zero_max]
  have le := (LibcMemchr.bounds k).2
  have ge : 1 ≤ (BoundedScan.scanCells LibcMemchr.probeExpr).val k := Nat.le_add_right _ _
  change (BoundedScan.scanCells LibcMemchr.probeExpr).val k + 3 = _
  omega

/-- The two integer environments determine the sizes. The outer budget
checks both standard projections as well as the extra allowance. -/
theorem joint_iff {n m : Nat} (na : InRange .u64 n) (mb : InRange .u64 m)
    (x y time space cap : Nat) :
    let call := source client
    let c := ((ScopedDraft.empty (callerScope client)).requiring
      (fun t s => t.val 0 ≤ time ∧ s.val 0 ≤ space)).limiting loads countLaw ⟨cap⟩
    count client (env client n) x ∧ count client (env client m) y ∧
      c.requiresCost
        (CResource.seqCombine (⟨fun _ => exprTimeFn call x⟩ : StepCost) ⟨fun _ => exprTimeFn call y⟩)
        (CResource.seqCombine (⟨fun _ => exprMemFn call x⟩ : CellCost) ⟨fun _ => exprMemFn call y⟩) ∧
      c.requiresResources (SourceCosts.seq (cost client x) (cost client y)) ↔
    x = n ∧ y = m ∧ 16 + 10*(n+m) ≤ time ∧ 4 ≤ space ∧ n + m + 2 ≤ cap := by
  intro call c
  have standard : c.requiresCost
        (CResource.seqCombine (⟨fun _ => exprTimeFn call x⟩ : StepCost) ⟨fun _ => exprTimeFn call y⟩)
        (CResource.seqCombine (⟨fun _ => exprMemFn call x⟩ : CellCost) ⟨fun _ => exprMemFn call y⟩) ↔
      16 + 10*(x+y) ≤ time ∧ 4 ≤ space := by
    change True ∧ exprTimeFn call x + exprTimeFn call y ≤ time ∧
      max (exprMemFn call x) (exprMemFn call y) ≤ space ↔ _
    rw [true_and,show exprTimeFn call x = _ from time_eq client x,time_eq client y,
      space_eq client x,space_eq client y,Nat.max_self]
    omega
  have additional : c.requiresResources (SourceCosts.seq (cost client x) (cost client y)) ↔
      x + y + 2 ≤ cap := seq_iff client x y cap
  rw [count_iff client n x na,count_iff client m y mb,standard,additional]
  constructor
  · rintro ⟨rfl,rfl,⟨t,k⟩,r⟩; exact ⟨rfl,rfl,t,k,r⟩
  · rintro ⟨rfl,rfl,t,k,r⟩; exact ⟨rfl,rfl,⟨t,k⟩,r⟩

/-- A flat quote that covers the second activation cannot meet the
tight combined allowance when the first length is smaller. -/
theorem flat_impossible {n m : Nat} (lt : n < m) (price : Nat) :
    let p := prices client price
    let c := (ScopedDraft.empty (callerScope client)).limiting p countLaw ⟨n+m+2⟩
    ¬ (c.coversCall (callerScope client) (site client) (body m) ∧
      c.requiresResources (SourceCosts.seq ((source client).operationCharges none)
        ((source client).operationCharges none))) := by
  intro p c
  rintro ⟨accounted,all⟩
  have h : m ≤ price := (LibcRegistry.covers_iff client m 0 0 price (n+m+2)).mp accounted
  have k : (price+1)+(price+1) ≤ n+m+2 := by
    have eq : ((source client).operationCharges none p).val = price + 1 := by
      change 0 + (0 + (0 + ((p.invoke (callerScope client) (site client)).val + 1))) = _
      simp [p,prices]
    rw [← eq]
    exact all.2
  omega

def paths (n : Nat) :=
  CExpr.operationPaths countLaw (SizedCall.quote (site client).slot body id n loads) (source client) none

/-- Check both source usages at their own argument sizes under one
bound. Access rights for the pointer arguments remain separate. -/
theorem repeated {a b : IntegerBindings} {n m : Nat}
    (first : count client a n) (second : count client b m) :
    (lengthTerm client).Evaluates a n ∧ (lengthTerm client).Evaluates b m ∧
    (((source client).usage n).seq ((source client).usage m)).Fits (16 + 10*(n+m)) 4 ∧
    (CResource.seqCombine (paths client n) (paths client m)).Fits ⟨n + m + 2⟩ := by
  have fit := SizedCall.seq_fits (ctx := ScopedDraft.empty (callerScope client))
    (a := source client) (b := source client) (site := site client) (site' := site client)
    (one := only_call client) (two := only_call client) (body := body) (body' := body)
    (needA := fun t m => t.val n ≤ 8 + n * 10 ∧ m.val n ≤ 4)
    (needB := fun t s => t.val m ≤ 8 + m * 10 ∧ s.val m ≤ 4)
    (limitA := ⟨n+1⟩) (limitB := ⟨m+1⟩)
    n m loads countLaw ⟨n+m+2⟩ (caller_paid client n) (caller_paid client m)
    ((seq_iff client n m _).mpr (Nat.le_refl _))
  refine ⟨first.2,second.2,fit.1.relax ?_ ?_,fit.2⟩
  · rw [((source client).standard n).1,((source client).standard m).1,time_eq,time_eq]
    omega
  · rw [((source client).standard n).2,((source client).standard m).2,space_eq,space_eq]
    decide

example : ¬ count client (env client 3) 2 := by
  rw [count_iff client 3 2 (by decide)]
  decide

open LibcRegister

def compareLength : IntegerTerm (ScopedDraft compareScope) (.fixed .u64) := .temp ⟨4,rfl⟩

/-- Substituting the two-load scan uses the same size and call-price rules. -/
theorem compare_iff (n m cap : Nat) (fits : InRange .u64 n) :
    let args : IntegerBindings := fun j => if j = 4 then some (.u64,n) else none
    let c := LibcRegister.limits compareScope compareSite LibcLimits.difference m (8+12*m) 5 cap
    CountAt compareParams compareArg ⟨2,by decide⟩ compareLength args m ∧
      CExpr.ResourceProof c compareCall ∧
      c.coversCall compareScope compareSite (SizedCall.activation LibcLimits.difference 3 m) ↔
    m = n ∧ n*2+1 ≤ cap := by
  intro args c
  have real : CountAt compareParams compareArg ⟨2,by decide⟩ compareLength args n :=
    ⟨HEq.rfl,.temp _ rfl fits⟩
  have rule := SizedCall.use_iff (ctx :=
      (ScopedDraft.empty compareScope).requiring (fun w s => w.val m ≤ 8+12*m ∧ s.val m ≤ 5))
    (a := compareCall) (site := compareSite) (one := selections.1)
    (probe := LibcLimits.difference) rfl 3 m loads countLaw ⟨cap⟩
  have price : (useCost compareCall compareSite selections.1
      (SizedCall.activation LibcLimits.difference 3) m loads).val = m * 2+1 := by
    change 0 + (0 + (0 + (((BoundedScan.charges LibcLimits.difference m loads).val + 0) + 1))) = _
    simp [two_buffers]
  constructor
  · rintro ⟨claim,paid⟩
    have eq := claim.unique real
    refine ⟨eq,?_⟩
    rw [← eq,← price]
    exact (rule.mp paid).2.2
  · rintro ⟨rfl,bound⟩
    refine ⟨real,rule.mpr ⟨.derive (comparePaid m).1.accepted trivial,trivial,?_⟩⟩
    rw [← price] at bound
    exact bound

end Tests.LibcPrice
