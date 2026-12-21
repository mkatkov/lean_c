import LeanC.Library
import Tests.TestRegisteredContract
import Tests.TestProgram

/-! Use a checked definition from an imported Lean module twice per
new caller. Count explicit call sites separately from charged work. -/
namespace TestLibraryReuse
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.CExpr.ComputesScalar
open TestProgram CProgram.ScalarRegistry

private def first :=
  let call := invokeAt (.base (body := .signed demoReady)) demoProg
    (ScopedDraft.empty _) 0 .s32 (fun _ : Unit => ())
  binary (z := fun _ => 0) (.ring .differenceOp rfl) call call
    (fun _ => by change ringAt .differenceOp .s32 3 3 = some 0; decide +kernel)

private theorem ready : first.Prepared := first.prepare

/-- At depth d + 1 above the imported definition there are d + 2
functions. Every new definition is its own module. The entry always
returns zero. Its cost includes both invocations and the return. -/
private theorem extend (d : Nat) :
    ∃ p : CProgram.{0}, p.ScalarRegistry ∧ p.requiresCost = demoProg.requiresCost ∧
      programFindFunc p 0 = some demoFunc ∧ p.mods.length = d + 2 ∧ p.main = d + 1 ∧
      (programFuncs p).length = d + 2 ∧ (programCallsComputed p).length = 2 * (d + 1) ∧
      ∃ (slots : List Type) (ctx : ScopedDraft slots)
        (e : CExpr (ScopedDraft slots) CInt32Type)
        (body : CExpr.ComputesScalar ctx (.integer (.fixed .s32)) (fun _ : Unit => (0 : Int)) e)
        (ok : body.Prepared),
        programFindFunc p p.main = some (.withComputed body ok) ∧
        (exprCalls e).map CallSite.slot = [d,d] ∧
        ∀ n, CFunc.returnWork e n + 4 = 12 * 2^d ∧ exprMemFn e n = 0 := by
  induction d with
  | zero =>
    have reg := (demoProg.prepareExpressions (.signed demoReady)).registry
    exact ⟨_,reg.appendComputed first ready,rfl,rfl,rfl,rfl,rfl,rfl,_,_,_,first,ready,rfl,rfl,
      fun _ => ⟨rfl,rfl⟩⟩
  | succ d ih =>
    obtain ⟨p,reg,limits,original,mods,main,funcs,sites,slots,ctx,e,body,ok,found,_,cost⟩ := ih
    let caller := ScopedDraft.empty ((programFuncs p).map CFunc.signature)
    let call := ok.invoke p caller p.main (fun _ : Unit => ()) found
    let next := binary (z := fun _ => 0) (.ring .sumOp rfl) call call
      (fun _ => by change ringAt .sumOp .s32 0 0 = some 0; decide +kernel)
    have paid : call.Accounted :=
      (ok.invoke_accounted_iff p caller p.main (fun _ : Unit => ()) found).mpr (by exact sourceCosts)
    have checked : next.Prepared := next.prepare (accounted := And.intro paid paid)
    let f := CFunc.withComputed next checked
    have work (n : Nat) : f.declaredTime n + 4 = 12 * 2^(d+1) ∧ f.declaredMem n = 0 := by
      change ((0 + CFunc.returnWork e n + 1) + (0 + CFunc.returnWork e n + 1) + 1 + 1) + 4 =
        12 * 2^(d+1) ∧ Nat.max (exprMemFn e n) (exprMemFn e n) = 0
      rw [Nat.pow_succ,(cost n).2]
      exact ⟨by have := (cost n).1; omega,rfl⟩
    have budget : p.requiresCost ⟨programWorstTime (p.addEntry f)⟩
        ⟨programWorstMem (p.addEntry f)⟩ := by
      apply (append_cost p f).mpr
      have old := reg.spec.cost
      rw [limits] at old ⊢
      exact ⟨BigO.max_bound old.1 (BigO.const_le_one _ (K := 12 * 2^(d+1))
        (fun n => by have := (work n).1; omega)),
        BigO.max_bound old.2 (BigO.const_le_one _ (K := 0) (fun n => Nat.le_of_eq (work n).2))⟩
    have link := ok.invoke_linked p caller p.main (fun _ : Unit => ()) found
    refine ⟨p.addEntry f,reg.appendComputed next checked (And.intro link link) budget,limits,
      preserved f original,?_,funcs,?_,?_,_,_,_,next,checked,installed p f,?_,work⟩
    · simp [CProgram.addEntry,mods]
    · rw [extended,List.length_append,funcs]; rfl
    · unfold programCallsComputed at sites ⊢
      rw [extended,List.flatMap_append,List.length_append,sites]
      change 2 * (d + 1) + 2 = _
      omega
    · change [p.main,p.main] = _
      rw [main]

/-- The caller can consume this summary without unpacking body evidence.
The depth counts new wrappers, independently of the input size n.
These counts describe source syntax and work, not elaboration time. -/
theorem reuse (depth : Nat) :
    ∃ p : CProgram.{0}, p.ScalarRegistry ∧ p.requiresCost = demoProg.requiresCost ∧
      programFindFunc p 0 = some demoFunc ∧ p.mods.length = depth + 1 ∧
      (programFuncs p).length = depth + 1 ∧ (programCallsComputed p).length = 2 * depth ∧
      ∃ entry, programFindFunc p p.main = some entry ∧
        ∀ n, entry.declaredTime n + 4 = 6 * 2^depth ∧ entry.declaredMem n = 0 := by
  cases depth with
  | zero =>
    exact ⟨demoProg,(demoProg.prepareExpressions (.signed demoReady)).registry,rfl,rfl,rfl,rfl,rfl,
      demoFunc,rfl,fun _ => ⟨rfl,rfl⟩⟩
  | succ d =>
    obtain ⟨p,reg,limits,original,mods,_,funcs,sites,_,_,_,_,_,found,_,cost⟩ := extend d
    refine ⟨p,reg,limits,original,mods,funcs,sites,_,found,fun n => ?_⟩
    rw [Nat.pow_succ]
    exact ⟨(cost n).1.trans (by omega),(cost n).2⟩

section Table
open TestRegisteredContract LeanC.Native.Static

/-- This is a lookup theorem. Prepending modules changes the position of
an export. It does not rebind calls inside other stored definitions or
establish initialization of a combined pool. -/
theorem shifted {lit : CheckedStaticLiteral} (p q : CProgram.{0}) (slot : Nat)
    (ctx : DraftCtx) (c : TestContractCore.Contract lit) :
    Publishes {p with mods := q.mods ++ p.mods} ((programFuncs q).length + slot) ctx c ↔
      Publishes p slot ctx c := by
  have eq : programFindFunc {p with mods := q.mods ++ p.mods}
      ((programFuncs q).length + slot) = programFindFunc p slot :=
    CProgram.library_lookup q p slot
  unfold Publishes
  rw [eq]

open TestRegisteredContract.Trial Examples.CopyIndex

/-- The client supplies only the published contract. The witness tying
the read to the actual writer is recovered inside the proof. The prefix
may be any list of program modules. This proves source admission of the
read, leaving combined program admission and linking separate. -/
theorem imported_read {p : CProgram.{0}} {slot : Nat} (q : CProgram.{0})
    (published : Publishes p slot (constantContext []) promised) :
    let combined := {p with mods := q.mods ++ p.mods}
    ∃ (f : TestContractCore.Function (constantContext []) promised)
      (found : programFindFunc combined ((programFuncs q).length + slot) =
        some (.withSteps f.body f.valid.admitted)),
      Copy.Prepared f.body (reference found) Input.state Input.index
        (constantContext (scopeOf combined)) ∧
      (∀ i : Input, Copy.result f.body Input.state Input.index i = i.state src) ∧
      ∀ n, exprTimeFn (Copy.read f.body f.valid.admitted (reference found)) n ≤ 17 ∧
        exprMemFn (Copy.read f.body f.valid.admitted (reference found)) n ≤ 3 := by
  intro combined
  obtain ⟨f,found⟩ := (shifted p q slot _ _).mpr published
  have read := client (b := f.body) (ok := f.valid.admitted) found ⟨f,found⟩
  exact ⟨f,found,read.1,fun i => (read.2.1 i).1,read.2.2⟩

/-- A definition with the same signature and price now occupies slot
zero. Its own source admission cannot authorize the original contract. -/
theorem stale_reference :
    let combined := {registry with mods := bad.mods ++ registry.mods}
    Publishes combined 1 (constantContext []) promised ∧
      ¬ Publishes combined 0 (constantContext []) promised := by
  intro combined
  refine ⟨(shifted registry bad 0 _ _).mpr original,?_⟩
  exact wrong_rejected

end Table
end TestLibraryReuse
