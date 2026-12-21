import LeanC.Program

/-! Function contracts over the existing typed parameter tuples. -/
namespace TestFunctionContracts
open LeanC LeanC.Clight LeanC.CExpr.ComputesScalar

variable {ds : List ScalarDecl} {I : Type}
  {globals : List Type} {ctx : ScopedDraft globals}

/-- Prepare the function over the entire subtype satisfying P. The witness
required by applyParametersAt then exists exactly when every converted
argument tuple satisfies P, including parameters the callee ignores. -/
theorem actual_iff (P : ScalarDecl.Arguments ds → Prop)
    (args : (j : Fin ds.length) → ScalarActual ctx I (ds.get j)) :
    (∃ input : I → Subtype P, ∀ i, (input i).val = scalarOperands args i) ↔
      ∀ i, P (scalarOperands args i) := by
  constructor
  · rintro ⟨input, actual⟩ i
    rw [← actual i]
    exact (input i).property
  · intro allowed
    exact ⟨fun i => ⟨_, allowed i⟩, fun _ => rfl⟩

/-- A caller uses the callee's proved postcondition without inspecting the
body. It still needs the registered definition, linked operands and admission
of the entire caller under its own resource requirements. -/
theorem call_contract {p : CProgram.{0}} {slot : Nat}
    {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {r : ScalarDecl} {limits : ScopedDraft (ds.map ScalarDecl.type)}
    (P : ScalarDecl.Arguments ds → Prop) (Q : ScalarDecl.Arguments ds → r.Value → Prop)
    {y : Subtype P → r.Value} (b : ScalarDecl.Body ds r Subtype.val y)
    (ready : b.Prepared limits.forReturn) (ensures : ∀ x, Q x.val (y x))
    (found : programFindFunc p slot = some (.withParameters b ready))
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))
    (linked : ∀ j, (args j).2.2.Linked p)
    (allowed : ∀ i, P (scalarOperands args i)) :
    let call := applyParametersAt (p := p) slot b ready args
      (fun i => ⟨_, allowed i⟩) (fun _ => rfl) found
    call.Linked p ∧ ∀ paid : call.Prepared, ∀ i,
      Q (scalarOperands args i) (call.result i) ∧
      let f := CFunc.withComputed call paid
      ∃ w m, ∀ n, call.pathCost i n = CExpr.Usage.exactCost w m ∧
        f.usage n (w+1) m ∧ w+1 ≤ f.declaredTime n ∧ m ≤ f.declaredMem n := by
  intro call
  exact ⟨⟨allArgs_iff.mpr linked, found⟩, fun paid i => ⟨ensures ⟨_, allowed i⟩, paid.activation i⟩⟩

private abbrev byte := ScalarDecl.integer (.fixed .u8)

private def nonzero (xs : ScalarDecl.Arguments [byte]) : Prop :=
  (xs 0).val ≠ 0

private def body := CheckedScalarExpr.parameter (ds := [byte])
  (fun xs : Subtype nonzero => xs.val) 0

private theorem ready : body.Prepared (CExpr.constantLimits [byte.type]).forReturn := by
  letI : Nonempty (Subtype nonzero) :=
    ⟨⟨(fun | ⟨0, _⟩ => ⟨1, by decide⟩), by change (1 : Int) ≠ 0; decide⟩⟩
  exact body.prepareReturnConstant

private def registry : CProgram.{0} :=
  { mods := [⟨[.withParameters body ready], []⟩], main := 0, pool := [] }

private abbrev caller := ScopedDraft.empty ((programFuncs registry).map CFunc.signature)

private def narrowed (v : Int) (fits : IntegerModel.InRange .s32 v) :
    (j : Fin [byte].length) → ScalarActual caller Unit ([byte].get j)
  | ⟨0,_⟩ => (convert .u8 (.pure (.literal .s32 v fits))).argument

/-- A nonzero argument before conversion can violate the precondition. -/
example : ¬ ∃ input : Unit → Subtype nonzero,
    ∀ i, (input i).val = scalarOperands (ds := [byte]) (narrowed 256 (by decide)) i := by
  intro h
  exact (actual_iff nonzero _).mp h () rfl

/-- The caller uses a weaker fact than the full equality proved by the body. -/
example :
    let args := narrowed 257 (by decide)
    let input := fun i : Unit => (⟨scalarOperands (ds := [byte]) args i,
      by change (1 : Int) ≠ 0; decide⟩ : Subtype nonzero)
    let call := applyParametersAt (p := registry) 0 body ready args input
    call.Linked registry ∧ call.Prepared ∧ call.result () ≠ (0 : Int) := by
  intro args input call
  have fact := call_contract (p := registry) (slot := 0) (r := byte)
    nonzero (fun _ z => z ≠ (0 : Int)) body ready (fun x => x.property) rfl args
    (fun | ⟨0, _⟩ => True.intro) (fun i => (input i).property)
  have paid : call.Prepared := call.prepare
  exact ⟨fact.1, paid, (fact.2 paid ()).1⟩

end TestFunctionContracts
