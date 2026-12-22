import Tests.TestLibcActivation
import Tests.TestLibcBody

/-! How much evidence does a price lookup in an executable program carry? -/
namespace Tests.ExecutableAudit
open LeanC LeanC.LibcLimits Tests.LibcRegister Tests.LibcActivation

/-- Numerical pricing dispatches by slot. A false time declaration
receives the same price, but fails the ordinary resolution premise. -/
theorem lookup_alone :
    let wrong := { searchSite with declaredTime := fun _ => 0 }
    let prices := registered.prices loads 1
    prices.invoke compareScope wrong = prices.invoke compareScope searchSite ∧
      ¬ callResolves declarations wrong.slot wrong.signature wrong.declaredTime wrong.declaredMem := by
  intro wrong prices
  refine ⟨rfl,?_⟩
  rintro ⟨f,found,_,time,_⟩
  obtain rfl := programFindFunc_unique found searchFound
  have bad : 4 = (0 : Nat) := congrFun time 0
  contradiction

/-- A valid lookup and a valid quote at zero still do not check the
value of the count operand. The all-size fallback rejects the same quote. -/
theorem wrong_size :
    searchDecl.AccountedAt (searchBudget 0) searchSite.slot 0 ∧
      ¬ searchDecl.AccountedAt (searchBudget 0) searchSite.slot 1 ∧
      ¬ searchDecl.Accounted (searchBudget 0) searchSite.slot ∧
      ¬ LibcPrice.Search compareLib (LibcPrice.env compareLib 1) 0 8 4 1 := by
  have bad : ¬ searchDecl.AccountedAt (searchBudget 0) searchSite.slot 1 := by
    intro h
    exact (by decide : ¬ 1 ≤ 0) h.2
  refine ⟨(search_registered 0 (by decide)).1,bad,fun h => bad (h 1),?_⟩
  rw [LibcPrice.search_iff,LibcPrice.count_iff _ _ _ (by decide)]
  decide

open LeanC.Clight.IntegerModel CompCert4Lean.Cfrontend.Clight

/-- A register observation, the checked call and the stored price agree
even if the proposed budget names its own size. -/
theorem observed_price {le : temp_env} {b start needle} {n size cap : Nat}
    (fits : InRange .u64 n) (held : LibcRegistry.saved le (LibcRegistry.vars compareLib)
      (LibcFunction.arguments b start n needle))
    (use : LibcPrice.Search compareLib (observeLength le countSlot) size (8+10*size) 4 cap) :
    size = n ∧ ((registered.prices loads size).invoke
      (LibcRegistry.callerScope compareLib) searchSite).val = n ∧ n+1 ≤ cap := by
  obtain ⟨rfl,limit⟩ := (search_count_iff fits held size cap).mp use
  have price := (SizedCall.Checked.registered (site := searchSite)
    (op := .search) (ready := LibcFunction.ready) registered searchFound ⟨rfl,rfl,rfl⟩ use).2.1
  exact ⟨rfl,(congrArg ExactCount.val price).trans (LibcRegistry.body_loads _),limit⟩

/-- Even an integer result does not make a pointer-taking function a
scalar registry entry. The joint image needs its own linking proof. -/
theorem export_boundary : ProgramMeetsSpec declarations ∧ ¬ declarations.ScalarRegistry := by
  refine ⟨registered,fun h => ?_⟩
  exact h.bodies compareDecl (List.mem_of_getElem? compareFound)

/-- Replacing a provider in any checked program retains the operation
and its proof at the selected size. This inference depends on the current
closed family and the two distinct work functions. -/
theorem substitution {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    (op : Traversal) {slot : Nat}
    (use : callResolves p slot op.signature op.work.val op.cells.val) (n : Nat) :
    ∃ ctx, ∃ ready : op.Ready ctx,
      programFindFunc p slot = some (.withTraversal op ready) ∧ op.Correct ctx n ∧
      op.Implements (op.lower ready) := by
  obtain ⟨_,found,ctx,ready,rfl⟩ := LibcBody.resolved_traversal spec op use
  exact ⟨ctx,ready,found,op.correct ready n,registered_implementation spec found⟩

end Tests.ExecutableAudit
