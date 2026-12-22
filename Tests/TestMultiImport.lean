import LeanC.Contract.Imports
import Tests.TestLibraryContract

/-! Use a finite chain of published functions to build a signed entry. Resolve all
calls in the existing registry, with no implementation-specific premise. -/
namespace TestMultiImport
open LeanC LeanC.Clight LeanC.CExpr.ComputesScalar LeanC.Contracts LeanC.Contracts.Scalar
open TestContractRegistry.Narrowing

/-- The original nonzero promise alone cannot fix the exit value. -/
def identitySpec : Spec [byte] byte :=
  {TestLibraryContract.promise with ensures := fun xs _ z _ => z = (xs 0).val}

def requirements (_ : Bool) : Import := ⟨[byte],byte,identitySpec⟩

abbrev budget (p : CProgram.{0}) (bound : Nat) :=
  (ScopedDraft.empty ((programFuncs p).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ bound ∧ m.val n ≤ 1)

variable {p : CProgram.{0}} {slot : Bool → Nat}

private structure Operand (p : CProgram.{0}) (bound : Nat) (v : Int)
    (slots : List Nat) (work : Nat) where
  x : Unit → Int
  e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) byte.type
  tree : CExpr.ComputesInt (budget p bound) .u8 x e
  linked : tree.Linked p
  priced : tree.Accounted
  value : x () = v
  calls : (exprCalls e).map CallSite.slot = slots
  costs : ∀ n, exprTimeFn e n ≤ work ∧ exprMemFn e n ≤ 1

/-- Each use preserves the operand value and includes the callee and
dispatch in the operand cost, even when the argument is another call. -/
private def useByte {j bound : Nat} (provider : Binding p j identitySpec)
    {x : Unit → Int} {e} (arg : CExpr.ComputesInt (budget p bound) .u8 x e)
    (linked : arg.Linked p) (priced : arg.Accounted)
    {v : Int} (range : IntegerModel.InRange .u8 v) (valid : v ≠ 0) (same : x () = v)
    {k : Nat} (cost : ∀ n, exprTimeFn e n ≤ k ∧ exprMemFn e n ≤ 1)
    {slots : List Nat} (calls : (exprCalls e).map CallSite.slot = slots)
    (fits : k + 4 ≤ bound) :
    Operand p bound v (j :: slots) (k + 4) := by
  let args : (i : Fin [byte].length) → ScalarActual (budget p bound) Unit ([byte].get i)
    | ⟨0,_⟩ => arg.argument
  have value : ((scalarOperands (ds := [byte]) args ()) 0).val = v := by
    change IntegerModel.convertInt .u8 (x ()) = v
    rw [same,IntegerModel.convert_preserves range]
  have envelope (n : Nat) : invocationTime args identitySpec n ≤ k + 4 ∧
      invocationMemory args identitySpec n ≤ 1 := by
    change exprTimeFn e n + 0 + 3 + 1 ≤ k + 4 ∧ Nat.max (exprMemFn e n) 1 ≤ 1
    obtain ⟨time,mem⟩ := cost n
    exact ⟨by omega,Nat.max_le.mpr ⟨mem,Nat.le_refl _⟩⟩
  have ok : ∀ i, identitySpec.requires (scalarOperands args i) () := by
    intro i
    cases i
    exact fun h => valid (value.symm.trans h)
  have h := provider.verify args ok
    (by intro q h; obtain rfl := List.mem_singleton.mp h; exact stable)
    (fun | ⟨0,_⟩ => linked) (fun | ⟨0,_⟩ => priced)
    (fun _ _ bounds => ⟨trivial,fun n => ⟨Nat.le_trans (bounds n).1
      (Nat.le_trans (envelope n).1 fits),Nat.le_trans (bounds n).2 (envelope n).2⟩⟩)
    (by intro f found sign; exact ⟨by intro n; cases f <;> trivial,trivial⟩)
  let call := provider.call args ok
  refine ⟨_,_,call,h.linked,h.accounted,?_,?_,fun n => ?_⟩
  · exact Eq.trans (h.checked.ensures _ ⟨(),rfl⟩) value
  · change j :: (exprCalls e ++ []).map CallSite.slot = _
    rw [List.append_nil,calls]
  · exact ⟨Nat.le_trans (h.checked.bounds n).1 (envelope n).1,
      Nat.le_trans (h.checked.bounds n).2 (envelope n).2⟩

section
variable {K : Type} {binding : K → Nat}

/-- The outermost call is listed first, as in exprCalls. The argument
of each call is the already verified return value of the suffix. -/
private def nest (imports : ∀ i : K, Binding p (binding i) identitySpec)
    (z : Int) (fits : IntegerModel.InRange .s32 z) (uses : List K)
    (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0) {bound : Nat} (enough : 1 + 4 * uses.length ≤ bound) :
    Operand p bound (IntegerModel.convertInt .u8 z) (uses.map binding) (1 + 4 * uses.length) := by
  match uses with
  | [] =>
    let seed := convert .u8 (CExpr.ComputesScalar.pure (ctx := budget p bound) (I := Unit)
      (.literal .s32 z fits))
    exact ⟨_,_,seed,by trivial,by trivial,rfl,rfl,fun _ => ⟨Nat.le_refl 1,Nat.zero_le _⟩⟩
  | key :: tail =>
    have nonzero := valid (by simp)
    have limit : 1 + 4 * tail.length + 4 ≤ bound := by simp only [List.length_cons] at enough; omega
    let prior := nest imports z fits tail (fun _ => nonzero) (bound := bound) (by omega)
    exact useByte (imports key) prior.tree prior.linked prior.priced
      (IntegerModel.convert_range _ _) nonzero prior.value prior.costs prior.calls limit

/-- Each computed entry retains the actual tree and all source
obligations needed for the existing integer delivery rule. -/
structure Entry (p : CProgram.{0}) (slots : List Nat) (bound : Nat) (result : Int) where
  x : Unit → Int
  e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) CInt32Type
  tree : CExpr.ComputesInt (budget p bound) .s32 x e
  ready : tree.Prepared
  reg : (p.addEntry (.withComputed tree ready)).ScalarRegistry
  value : x () = result
  calls : (exprCalls e).map CallSite.slot = slots
  costs : ∀ n, CFunc.returnWork e n ≤ bound ∧ exprMemFn e n ≤ 1

/-- Any finite nesting of imported byte identities. One narrowing, one
widening and the entry return are charged in addition to the calls.
The host checks the full envelope without a monotonicity assumption. -/
def buildChain (reg : p.ScalarRegistry)
    (imports : ∀ i : K, Binding p (binding i) identitySpec)
    (z : Int) (fits : IntegerModel.InRange .s32 z) (uses : List K)
    (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0)
    (cap : ∀ (t : StepCost) (m : CellCost), (∀ n, t.val n ≤ 3 + 4 * uses.length ∧ m.val n ≤ 1) →
      p.requiresCost ⟨fun n => max (programWorstTime p n) (t.val n)⟩
        ⟨fun n => max (programWorstMem p n) (m.val n)⟩) :
    Entry p (uses.map binding) (3 + 4 * uses.length)
      (IntegerModel.convertInt .s32 (IntegerModel.convertInt .u8 z)) := by
  let bound := 3 + 4 * uses.length
  let chain := nest imports z fits uses valid (bound := bound) (by unfold bound; omega)
  let tree := convert .s32 chain.tree
  have full (n : Nat) : CFunc.returnWork tree.expression n ≤ bound ∧ exprMemFn tree.expression n ≤ 1 := by
    change exprTimeFn chain.e n + 1 + 1 ≤ bound ∧ exprMemFn chain.e n ≤ 1
    exact ⟨by have := (chain.costs n).1; unfold bound; omega,(chain.costs n).2⟩
  have ready : tree.Prepared := by
    refine ⟨inferInstance,.ofAdmission ((((budget p bound).forActivation 0).admits_iff _).mpr
      ⟨⟨⟨trivial,?_⟩,trivial,full⟩,trivial,trivial⟩),chain.priced⟩
    exact fun n => ⟨Nat.le_trans (Nat.le_succ _) (full n).1,(full n).2⟩
  have combined := cap ⟨CFunc.returnWork tree.expression⟩ ⟨exprMemFn tree.expression⟩ full
  exact ⟨_,_,tree,ready,reg.appendComputed tree ready chain.linked
    ((CProgram.ScalarRegistry.append_cost _ _).mpr combined),
    congrArg (IntegerModel.convertInt .s32) chain.value,chain.calls,full⟩

/-- Bare publication still suffices for the original existential result. -/
theorem installChain (reg : p.ScalarRegistry)
    (imports : Imports p (fun _ : K => ⟨[byte],byte,identitySpec⟩) binding)
    (z : Int) (fits : IntegerModel.InRange .s32 z) (uses : List K)
    (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0)
    (cap : ∀ (t : StepCost) (m : CellCost), (∀ n, t.val n ≤ 3 + 4 * uses.length ∧ m.val n ≤ 1) →
      p.requiresCost ⟨fun n => max (programWorstTime p n) (t.val n)⟩
        ⟨fun n => max (programWorstMem p n) (m.val n)⟩) :
    ∃ (x : Unit → Int) (e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) CInt32Type)
        (tree : CExpr.ComputesInt (budget p (3 + 4 * uses.length)) .s32 x e) (ready : tree.Prepared),
      (p.addEntry (.withComputed tree ready)).ScalarRegistry ∧
      x () = IntegerModel.convertInt .s32 (IntegerModel.convertInt .u8 z) ∧
      (exprCalls e).map CallSite.slot = uses.map binding ∧
      ∀ n, CFunc.returnWork e n ≤ 3 + 4 * uses.length ∧ exprMemFn e n ≤ 1 := by
  let out := buildChain reg (fun i => Classical.choice (imports i).hasBinding) z fits uses valid cap
  exact ⟨out.x,out.e,out.tree,out.ready,out.reg,out.value,out.calls,out.costs⟩

end

abbrev context (p : CProgram.{0}) := budget p 11

/-- Convert 257 to a byte, pass it through both imports, and widen the
result to a signed return. The source traversal lists the outer call
first, although its argument must be evaluated before dispatch. -/
theorem install (reg : p.ScalarRegistry) (imports : Imports p requirements slot)
    (cap : ∀ (t : StepCost) (m : CellCost), (∀ n, t.val n ≤ 11 ∧ m.val n ≤ 1) →
      p.requiresCost ⟨fun n => max (programWorstTime p n) (t.val n)⟩
        ⟨fun n => max (programWorstMem p n) (m.val n)⟩) :
    ∃ (x : Unit → Int) (e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) CInt32Type)
        (tree : CExpr.ComputesInt (context p) .s32 x e) (ready : tree.Prepared),
      (p.addEntry (.withComputed tree ready)).ScalarRegistry ∧ x () = 1 ∧
      (exprCalls e).map CallSite.slot = [slot true,slot false] ∧
      ∀ n, CFunc.returnWork e n ≤ 11 ∧ exprMemFn e n ≤ 1 :=
  installChain reg imports 257 (by decide) [true,false] (fun _ => by decide) cap

end TestMultiImport
