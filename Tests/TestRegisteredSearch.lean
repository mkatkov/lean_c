import LeanC.Contract.PointerBinding
import Tests.TestSizedBinding
import Tests.TestJointComplexity

/-! Store a parameterized client of the search traversal. Both consumers
keep the same provider and forwarded tuple. A source client supplies no
target identifiers, memory or lowering premises. -/
namespace Tests.LocalSearch
open LeanC LeanC.LocalBinding LeanC.Contracts LeanC.Native.Heap LeanC.LibcScan
open Tests.LibcRegister Tests.SearchBudget

def pointer (use : PointerUse) : Pointer where
  globals := globals
  ref := ⟨1,rfl⟩
  limits := LibcFunction.limitsAt
  ready := LibcFunction.ready
  use := use

def limits (use : PointerUse) (n : Nat) : ScopedDraft slots :=
  match use with
  | .readByte => ctx n (16+10*n) 8 (n+2)
  | .isNull => ctx n (11+10*n) 8 (n+1)

theorem prepared (use : PointerUse) : (pointer use).Prepared (limits use) := by
  constructor
  · intro n
    cases use with
    | readByte => exact read_paid.mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩
    | isNull => exact test_paid
  · intro n
    cases use <;> exact (searchPaid n).2

theorem bodies :
    (pointer .readByte).body = read ∧ (pointer .isNull).body = test := ⟨rfl,rfl⟩

variable {n : Nat} {h : CHeap scalarTarget} {count needle : Int}
    {w : Contents} {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {start : Nat} {xs : Bytes n}

/-- The complete guarded observation includes the relative probe visits
and the absolute load offsets of the consumer. -/
theorem readSame :
    (pointer .readByte).runs w ref start xs needle = GuardedRead.runs w ref start xs needle slot ∧
    (pointer .readByte).spec start xs needle =
      ((GuardedRead.spec start xs needle searchCall slot).keeping 1).activation Traversal.search.params :=
  ⟨rfl,rfl⟩

/-- The common history format extends the null test by an empty list
of consumer reads. The original visit history is preserved exactly. -/
theorem nullSame {s z t visits reads} :
    (pointer .isNull).runs w ref start xs needle ⟨(),s,z,t,visits,reads⟩ ↔
      nullRuns ref start xs needle ⟨(),s,z,t,visits⟩ ∧ reads = [] := by
  constructor
  · rintro ⟨same,r,run,answer,empty⟩
    exact ⟨⟨same,r,run,by cases r <;> exact answer⟩,empty⟩
  · rintro ⟨⟨same,r,run,answer⟩,empty⟩
    refine ⟨same,r,run,?_,empty⟩
    cases r <;> exact answer

def definition (use : PointerUse) : CFunc.{0} :=
  .withBinding (pointer use).body (.pointer (pointer use) (prepared use))

def program (use : PointerUse) := declarations.addFunction (definition use)

theorem found (use : PointerUse) : programFindFunc (program use) 2 = some (definition use) := rfl

theorem registered (use : PointerUse) : ProgramMeetsSpec (program use) :=
  CProgram.appendBinding LibcRegister.registered (.pointer (pointer use) (prepared use))
    ((CFunc.Binding.pointer_links _ _ _).mpr LibcRegister.searchFound)

/-- The selected slot still denotes the original search implementation. -/
theorem providerFound (use : PointerUse) :
    programFindFunc (program use) 1 = some searchDecl :=
  (CFunc.Binding.pointer_links (programFindFunc (program use)) _ (prepared use)).mp
    ((registered use).linked _ (List.mem_of_getElem? (found use)))

theorem inventory (use : PointerUse) :
    (definition use).parameters = Traversal.search.formals ∧
    (definition use).calls = [searchSite] ∧ (definition use).nested = [] := by
  cases use <;> exact ⟨rfl,rfl,rfl⟩

/-- Recover the behavioral contract on the live slice at the exact
bounds of the function returned by lookup. -/
theorem recover {use : PointerUse} {f : CFunc.{0}}
    (lookup : programFindFunc (program use) 2 = some f)
    (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (arg : Clight.IntegerModel.InRange .s32 needle) :
    CContext.Satisfies (limits use n) ((pointer use).spec start xs needle) (fun _ _ => False)
      ((pointer use).runs w ref start xs needle) ⟨f.declaredTime⟩ ⟨f.declaredMem⟩
      (pointer use).body.charges := by
  obtain rfl := programFindFunc_unique lookup (found use)
  exact (pointer use).source (prepared use) ok a arg

/-- Forgetting the provably empty consumer history recovers all clauses
of the original null test at the stored function's bounds. -/
theorem nullRecovered {f : CFunc.{0}} (lookup : programFindFunc (program .isNull) 2 = some f)
    (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (arg : Clight.IntegerModel.InRange .s32 needle) :
    CContext.Satisfies (limits .isNull n) (nullSpec xs needle) (fun _ _ => False)
      (nullRuns ref start xs needle) ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ test.charges := by
  obtain ⟨source,paid,extra⟩ := recover lookup ok a arg
  refine ⟨⟨?_,fun _ r => r.1,?_,fun _ _ _ h => h.elim,?_,source.bounds,by simp [nullSpec]⟩,paid,extra⟩
  · rintro ⟨⟩ s pre
    obtain ⟨⟨_,i,z,t,v,r⟩,run,_,eq⟩ := source.covers () s pre
    exact ⟨⟨(),i,z,t,v⟩,(nullSame.mp run).1,rfl,eq⟩
  · rintro ⟨_,i,z,t,v⟩ run
    exact source.ensures _ (nullSame.mpr ⟨run,rfl⟩)
  · rintro ⟨_,i,z,t,v⟩ run
    exact (source.history _ (nullSame.mpr ⟨run,rfl⟩)).1

/-- Lookup at the new slot prices the full activation in the supplied
model, including the nested search at the same measured length. -/
theorem callerPrice {R : Type} [CResourceType R] [CResource R] (use : PointerUse)
    (base : SourceCharges R) (n : Nat) (scope : List Type) :
    ((registered use).prices base n).invoke scope
      ⟨2,(definition use).signature,(definition use).declaredTime,(definition use).declaredMem⟩ =
      (pointer use).body.charges (SizedCall.quote searchSite.slot Traversal.search.price id n base) := by
  rw [(registered use).lookupPrice base n (found use) .binding]
  have single : (pointer use).body.calls = [searchSite] := (inventory use).2.1
  have provider := (pointer use).body.usingProvider_eq (registered use) base n
    (providerFound use) single (activation := Traversal.search.price) rfl
  exact ((registered use).bindingPrice base n (found use)).trans
    (provider.symm.trans ((pointer use).body.usingProvider_quote single Traversal.search.price n base))

open LeanC.LibcLimits in
theorem storedBounds (use : PointerUse) (n : Nat) :
    let f := definition use
    f.declaredTime n = (if use matches .readByte then 16 else 11) + 10*n ∧
    f.declaredMem n = 8 ∧
    (((registered use).prices loads n).invoke slots
      ⟨2,f.signature,f.declaredTime,f.declaredMem⟩).val = n + (if use matches .readByte then 2 else 1) := by
  intro f
  unfold f
  rw [callerPrice]
  obtain ⟨rTime,rMem,rLoads,tTime,tMem,tLoads⟩ := costs n
  cases use with
  | readByte => exact ⟨rTime,rMem,rLoads⟩
  | isNull => exact ⟨tTime,tMem,tLoads⟩

end Tests.LocalSearch

namespace Tests.JointComplexity
open LeanC LeanC.LocalBinding Tests.LocalSearch Tests.SearchBudget

/-- The registered functions include the nested invocation, result slot,
formal parameters, and return. Only the stored cost equations are used. -/
theorem classified (use : PointerUse) :
    linearConstant ⟨(definition use).declaredTime⟩ ⟨(definition use).declaredMem⟩ := by
  constructor
  · refine ⟨26,0,fun n _ => ?_⟩
    change (definition use).declaredTime n ≤ 26 * max n 1
    rw [(storedBounds use n).1]
    cases use <;> simp <;> omega
  · exact BigO.const_le_one _ (K := 8) (fun n => Nat.le_of_eq (storedBounds use n).2.1)

/-- Demand the joint growth proof during construction. Keep the original
concrete limits, load model and coverage of the provider at every size. -/
theorem admitted (use : PointerUse) :
    (pointer use).Prepared (fun n => (limits use n).requiring linearConstant) := by
  refine ⟨fun n => ?_,(prepared use).covered⟩
  have old := (prepared use).paid n
  refine (pointer use).body.paidOf ?_ old.first.additional (CExpr.ResourceProof.additional old.second) old.additional rfl
  intro w m bound
  refine ⟨?_,SourceRequirement.downward (classified use) bound⟩
  have cap := ((pointer use).body.accepted old).1
  cases use <;>
    exact ⟨trivial,Nat.le_trans (bound n).1 cap.2.1,Nat.le_trans (bound n).2 cap.2.2⟩

theorem shortMemory (n : Nat) (use : PointerUse) (time loads : Nat) :
    ¬ (pointer use).body.Paid ((ctx n time 7 loads).requiring linearConstant) := by
  intro paid
  have small : (definition use).declaredMem n ≤ 7 :=
    ((pointer use).body.accepted paid).1.1.2.2
  rw [(storedBounds use n).2.1] at small
  omega

theorem rejectsConstant (use : PointerUse) :
    ¬ (pointer use).Prepared (fun n =>
      (limits use n).requiring (SourceRequirement.complexity TimeComplexity_O1 MemoryComplexity_O1)) := by
  intro ok
  have growth : BigO (definition use).declaredTime (fun _ => 1) :=
    ((pointer use).body.accepted (ok.paid 0)).1.2.1
  obtain ⟨c,bound⟩ := growth.uniform
  have bad := bound c
  rw [(storedBounds use c).1] at bad
  cases use <;> simp at bad <;> omega

end Tests.JointComplexity
