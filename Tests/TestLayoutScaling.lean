import LeanC.Contract.Scalar
import Tests.TestProgram

/-! A variable-arity client for the layout benchmark. Every argument
has one direct call. The callee ignores its arguments, so the result
does not depend on arity, but every occurrence still has to be paid. -/
namespace TestLayoutScaling
open LeanC LeanC.Clight LeanC.CExpr.ComputesScalar TestProgram

abbrev int : ScalarDecl := .integer (.fixed .s32)
abbrev decls (n : Nat) := List.replicate n int

private theorem kind (n : Nat) (j : Fin (decls n).length) : (decls n).get j = int := by
  simp [decls]

def body (n : Nat) : ScalarDecl.Body (decls n) int id (fun _ => (7 : Int)) :=
  (CheckedInteger.literal .s32 7).inFrame (ds := decls n) id

theorem admitted (n : Nat) :
    (body n).Prepared (CExpr.constantLimits ((decls n).map ScalarDecl.type)).forReturn := by
  have : Nonempty (ScalarDecl.Arguments (decls n)) :=
    ⟨fun j => by rw [kind]; exact ⟨0,by decide⟩⟩
  exact (body n).prepareReturnConstant

def registry (n : Nat) := demoProg.addFunction (.withParameters _ (admitted n))
abbrev context (n : Nat) := ScopedDraft.empty ((programFuncs (registry n)).map CFunc.signature)

def seed (n : Nat) :=
  invokeAt (.base (body := .signed demoReady)) (registry n)
    (context n) 0 .s32 (fun _ : Unit => ())

private def arg (n : Nat) (operand : ScalarActual (context n) Unit int)
    {d : ScalarDecl} (eq : d = int) : ScalarActual (context n) Unit d :=
  eq.symm ▸ operand

private theorem paid (n : Nat) {d : ScalarDecl} (eq : d = int) :
    (arg n (seed n).argument eq).2.2.Accounted := by
  subst d
  trivial

/-- Bind the typed operand once. Constructing it inside the indexed function
would rebuild the source registry for each lookup during lowering. -/
def wide (n : Nat) :=
  let operand := (seed n).argument
  applyTupleAt (caller := context n) (p := registry n)
    1 (body n) (admitted n) (fun j => arg n operand (kind n j))

theorem ready (n : Nat) : (wide n).Prepared :=
  (wide n).prepare (accounted := ⟨allArgs_iff.mpr (fun j => paid n (kind n j)),trivial⟩)

private theorem linked (n : Nat) {d : ScalarDecl} (eq : d = int) :
    (arg n (seed n).argument eq).2.2.Linked (registry n) := by
  subst d
  rfl

private theorem arg_cost (n k : Nat) {d : ScalarDecl} (eq : d = int) :
    exprTimeFn (arg n (seed n).argument eq).2.1 k = 3 ∧ exprMemFn (arg n (seed n).argument eq).2.1 k = 0 := by
  subst d
  exact ⟨rfl,rfl⟩

private theorem totals (n base : Nat) :
    (List.ofFn fun _ : Fin n => (3 : Nat)).sum = 3 * n ∧
    (List.ofFn fun _ : Fin n => (0 : Nat)).foldr Nat.max base = base := by
  induction n with
  | zero => simp
  | succ n ih =>
    simp only [List.ofFn_succ,List.foldr_cons,List.sum_cons,ih.1,ih.2,Nat.zero_max]
    simp [Nat.mul_succ, Nat.add_comm]

/-- n is arity, k is the independent input-size parameter. -/
theorem costs (n k : Nat) :
    CFunc.returnWork (wide n).expression k = 3 * n + 3 ∧
    exprMemFn (wide n).expression k = n := by
  let args := fun j : Fin (decls n).length => (arg n (seed n).argument (kind n j)).2.1
  change exprTimeFn (wide n).expression k + 1 = _ ∧ _
  simp only [exprTimeFn,exprMemFn]
  rw [Native.IntegerCall.parameterTerms_map (decl := id) (ks := decls n) args (fun t => exprTimeFn t k),
      Native.IntegerCall.parameterTerms_map (decl := id) (ks := decls n) args (fun t => exprMemFn t k)]
  simp only [args,(arg_cost _ _ _).1,(arg_cost _ _ _).2]
  rw [(totals (decls n).length n).1,(totals (decls n).length _).2]
  have prices := (body n).return_costs k
  rw [prices.1,prices.2.1]
  simp only [decls,List.length_map,List.length_replicate]
  exact ⟨rfl,trivial⟩

theorem checked (n : Nat) :
    ((registry n).addEntry (.withComputed _ (ready n))).ScalarRegistry := by
  have start := (demoProg.prepareExpressions (.signed demoReady)).registry
  have registered := start.appendParameters (body n) (admitted n)
  refine registered.appendComputed _ (ready n) ⟨allArgs_iff.mpr (fun j => linked n (kind n j)), rfl⟩ ?_
  apply (CProgram.ScalarRegistry.append_cost (registry n) _).mpr
  have prior := registered.spec.cost
  exact ⟨BigO.max_bound prior.1 (BigO.const_le_one _ (K := 3 * n + 3) (fun i => Nat.le_of_eq (costs n i).1)),
    BigO.max_bound prior.2 (BigO.const_le_one _ (K := n) (fun i => Nat.le_of_eq (costs n i).2))⟩

end TestLayoutScaling
