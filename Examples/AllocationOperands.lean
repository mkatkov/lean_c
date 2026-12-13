import LeanC.Program
import LeanC.ControlConstruction
import LeanC.OperationSequence
import LeanC.Clight.Scalar

namespace Examples.ClightAllocation
open LeanC LeanC.Clight

abbrev Scope := ScopedDraft [CInt32Type]
abbrev Input := { n : Nat // n ≤ 2147483647 }
def inputRef : CVarRef Scope CInt32Type := ⟨0, rfl⟩

private theorem fits (n : Input) (k : Nat) (h : k ≤ n.val) :
    intFits .I32 true (k : Int) = true := by
  have upper := n.property
  simp [intFits, intMinMax]
  omega

def bindings (n : Input) : I32Bindings Scope :=
  I32Bindings.empty.set inputRef n.val (fits n n.val (Nat.le_refl _))

def count : CheckedI32 bindings (fun n => (n.val : Int)) :=
  .temp inputRef (fun _ => rfl)

def payload : CheckedI32 bindings (fun n => ((n.val % 127 : Nat) : Int)) :=
  count.rem (.literal 127 rfl)
    (fun n => ⟨by decide, fits n _ (Nat.div_le_self n.val 127)⟩)

/-- The conversion at the byte store preserves this particular payload for
every input, by the same narrowing law as an explicit byte cast. -/
theorem payload_narrow_exact (n : Input) :
    Model.wordValue (bindings n).lookup (CheckedScalar.ofI32 payload).narrow.tree.word =
      some ((n.val % 127 : Nat) : Int) := by
  apply (CheckedScalar.ofI32 payload).narrow_preserves n
  have := Nat.mod_lt n.val (by decide : 0 < 127)
  dsimp
  omega

/-- Both operands meet the source limits before either compiler runs. -/
instance : Nonempty Input := ⟨⟨0,by decide⟩⟩

theorem count_resources :
    CExpr.ResourceProof (CExpr.constantLimits [CInt32Type]) (CheckedScalar.ofI32 count).expr :=
  sourceResources

theorem byte_resources :
    CExpr.ResourceProof (CExpr.constantLimits [CInt32Type]) (CheckedScalar.ofI32 payload).narrow.expr :=
  sourceResources

end Examples.ClightAllocation

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native

def quotient := I32.div count.term count.term

/-- No output function or resource context can certify this division
on the entire input domain. Zero belongs to that domain. -/
theorem unguarded_rejected (ctx : Scope) (f : Input → Int) :
    ¬ quotient.toExpr.DefinedI32 ctx bindings f := by
  intro h
  have impossible := (h.value ⟨0,by decide⟩).agrees
  change (none : Option Int) = some _ at impossible
  contradiction

/-- n && (n / n). Only a selected right operand needs a value. -/
def selectedCount := count.atInputs (fun n : {n : Input // (n.val : Int) ≠ 0} => n.val)
def selectedQuotient := selectedCount.div selectedCount
  (fun n => ⟨n.property,by rw [Int.tdiv_self n.property]; rfl⟩)
abbrev calculation := (Control.Computes.signed count).land (.signed selectedQuotient)
def guarded := calculation.control

def result (n : Input) : Int := if n.val = 0 then 0 else 1
def tests (n : Input) : Nat := if n.val = 0 then 1 else 2

theorem guarded_source :
    Control.Computes guarded (fun n => Control.signedBindings (bindings n)) result tests := by
  intro n
  have h := calculation n
  by_cases zero : (n.val : Int) = 0
  · simp only [dite_eq_left zero] at h
    simpa only [result,tests,ite_eq_left (show n.val = 0 by omega)] using! h
  · simp only [dite_eq_right zero, Int.tdiv_self zero, ite_eq_left (show (1 : Int) ≠ 0 by decide)] at h
    simpa only [result,tests,ite_eq_right (show n.val ≠ 0 by omega)] using! h

/-- The same input selects the value and determines the cost in LeanC. -/
theorem guarded_work (n : Input) (size t m : Nat) :
    guarded.pathCost (Control.signedBindings (bindings n)) size t m ↔
      t = (if n.val = 0 then 2 else 5) ∧ m = 0 := by
  have test := Control.Computes.signed count n
  change Control.pathCost _ size (.land (.ofI32 count.term) (.ofI32 quotient)) t m ↔ _
  erw [Control.pathCost,test.choice true]
  have div : Control.pathCost (Control.signedBindings (bindings n)) size (.ofI32 quotient) =
      CExpr.Usage.exactCost 3 0 :=
    (CExpr.ScalarCost.binary (.leaf 1) (.leaf 1)).exact size
  by_cases zero : (n.val : Int) = 0
  · erw [ite_eq_right (by simp [zero]),ite_eq_left (show n.val = 0 by omega)]
    change (CExpr.Usage.unit.seq (.exactCost 0 0) |>.seq .unit) t m ↔ _
    rw [CExpr.Usage.unit,CExpr.Usage.seq_exact,CExpr.Usage.seq_exact]
    rfl
  · erw [ite_eq_left (decide_eq_true zero),div,ite_eq_right (show n.val ≠ 0 by omega)]
    change (CExpr.Usage.unit.seq (.exactCost 3 0) |>.seq .unit) t m ↔ _
    rw [CExpr.Usage.unit,CExpr.Usage.seq_exact,CExpr.Usage.seq_exact]
    rfl

theorem divisionReady :
    Control.Prepared (CExpr.constantLimits [CInt32Type]) guarded
      (fun n => Control.signedBindings (bindings n)) result :=
  guarded_source.prepareConstant

/-- Keep the one-parameter scope and the same domain and result proof. -/
abbrev guardedBody := CFunc.Body.integer (guarded_source.prepare
  (CExpr.constantLimits [CInt32Type]).forReturn)
def guardedFunction := mkFuncWithBody
  (CFunctionType.mk : CFunctionType (CVarScope.cons CInt32Type .nil) false CInt32Type) guardedBody

theorem guarded_executable : guardedFunction.Executable := .defined

/-- The chosen path and its activation are fixed before code generation.
The declared bound covers both inputs. -/
theorem guarded_activation (i : Input) (n : Nat) :
    (∀ x, guardedBody.Evaluates (guardedBody.bindings i) x ↔ x = result i) ∧
    guardedFunction.usage n ((if i.val = 0 then 2 else 5)+1) 1 ∧
    guardedFunction.declaredTime n = 6 ∧ guardedFunction.declaredMem n = 1 := by
  obtain ⟨unique,w,charge⟩ := guardedBody.activation
    (params := CVarScope.cons CInt32Type .nil) .mk i
  have here : guardedBody.pathCost (guardedBody.bindings i) n w 0 := by
    rw [(charge n).1]
    exact ⟨rfl,rfl⟩
  have eq := ((guarded_work i n w 0).mp here).1
  rw [← eq]
  exact ⟨unique,(charge n).2.1,rfl,(charge n).2.2.2⟩

end Examples.NativeControl

namespace Examples.BodyAdmission
open LeanC LeanC.Clight LeanC.Native LeanC.Clight.IntegerModel
variable {scope : List Type} {α : Type} [IsCType α] {env : IntegerBindings} {x : Int}

/-- Observe a literal divisor only at the root. An unselected arm is allowed
to contain an undefined expression. This projection is used only in the proof. -/
private def integerLiteral {α : Type} [IsCType α] : CExpr (ScopedDraft scope) α → Option Int
  | .lit (.intLit _ _ z _) _ => some z
  | _ => none

def divisor {α : Type} [IsCType α] : CExpr (ScopedDraft scope) α → Option Int
  | @CExpr.binop _ _ _ _ _ _ _ _ _ op _ r =>
    match binaryOperation op with
    | .div | .mod => integerLiteral r
    | _ => none
  | _ => none

private theorem signed {a : CExpr (ScopedDraft scope) CInt32Type} {b}
    (h : I32EvaluatesIn b a x) : divisor a ≠ some 0 := by
  cases h with
  | div _ r ok | rem _ r ok _ =>
    intro eq
    apply ok.1
    cases r <;> first | exact Option.some.inj eq | contradiction
  | _ => exact nofun

private theorem literal {d} {a : IntegerTerm (ScopedDraft scope) d}
    (h : a.Evaluates env x) (eq : integerLiteral a.expr = some 0) : x = 0 := by
  cases h with
  | literal => exact Option.some.inj eq
  | @cast src _ _ _ _ => cases src <;> contradiction
  | @ring _ _ _ op k | @division _ _ op k | @bitwise _ _ op k | @unary _ _ op k =>
    cases k <;> cases op <;> contradiction
  | compare op => cases op <;> contradiction
  | @shift _ _ _ op k => cases k <;> cases op <;> contradiction
  | _ => contradiction

private theorem integer {d} {a : IntegerTerm (ScopedDraft scope) d}
    (h : a.Evaluates env x) : divisor a.expr ≠ some 0 := by
  intro eq
  cases h with
  | @division _ _ op k wide _ _ _ r ok =>
    apply ok.1
    apply literal r
    cases k <;> try contradiction
    all_goals cases op <;> exact eq
  | @cast src _ _ _ _ => cases src <;> contradiction
  | @ring _ _ _ op k | @bitwise _ _ op k | @unary _ _ op k =>
    cases k <;> cases op <;> contradiction
  | compare op => cases op <;> contradiction
  | @shift _ _ _ op k => cases k <;> cases op <;> contradiction
  | _ => contradiction

private theorem float_literal {fmt} (a : ScalarTerm (ScopedDraft scope) (.floating fmt)) :
    integerLiteral a.expr ≠ some 0 := by
  cases a with
  | floating t => cases t <;> exact nofun
  | floatRing op => cases op <;> exact nofun
  | _ => exact nofun

private theorem scalar {d obs} {a : ScalarTerm (ScopedDraft scope) d}
    (h : a.Evaluates .x86_64 env obs) : divisor a.expr ≠ some 0 := by
  cases h with
  | integer h => exact integer h
  | @floating _ _ t _ => cases t <;> exact nofun
  | @floatDivide _ _ _ _ r => exact float_literal r
  | floatRing op | floatCompare op => cases op <;> exact nofun
  | _ => exact nofun

private theorem control {sz sg} {e : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control e} {n} (h : Control.EvalIn env p x n) : divisor e ≠ some 0 := by
  cases h with
  | i32 h _ => exact signed h
  | integer h => exact integer h
  | scalar h => exact scalar h
  | _ => exact nofun

private theorem floating {fmt : BinaryFloatFormat} {e : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    {tree : FloatControl fmt e} {v} (h : tree.Evaluates env v) : divisor e ≠ some 0 := by
  cases h with
  | scalar h => exact scalar h
  | _ => exact nofun

theorem no_zero_divisor {e : CExpr (ScopedDraft scope) α} (b : CFunc.Body scope e) :
    divisor e ≠ some 0 := by
  cases b with
  | integer h =>
    obtain ⟨i⟩ := h.domain
    obtain ⟨_,run⟩ := h.defined i
    exact control run
  | floating h =>
    obtain ⟨i⟩ := h.domain
    exact floating (h.defined i)
  | @scalar _ _ _ _ _ a h =>
    obtain ⟨i⟩ := h.domain
    exact scalar (a.evaluates i)

def bad : CExpr DraftCtx CInt32Type :=
  .binop CDivOp.div (.lit (.intLit .I32 true 1 rfl) rfl)
                    (.lit (.intLit .I32 true 0 rfl) rfl)

theorem bad_rejected : ¬ Nonempty (CFunc.Body.{u} [] bad) :=
  fun ⟨b⟩ => no_zero_divisor b rfl

abbrev prototype := (CFunctionType.mk : CFunctionType .nil false CInt32Type)
abbrev limits := CExpr.constantLimits []

theorem cost_only : CExpr.ResourceProof limits bad := sourceResources

def measured := measureFunc prototype bad (fun _ => 1) (fun _ => 0)
  ⟨fun _ => Nat.le_refl _,fun _ => Nat.le_refl _⟩

def invalid : CProgram :=
  { mods := [{ funcs := [measured], pool := [] }], main := 0,
    pool := [], requiresCost := limits.requiresCost }

theorem no_program : ¬ ProgramMeetsSpec invalid :=
  measured_no_program (slot := 0) (show programFindFunc invalid 0 = some measured from rfl)

/-- The same expression is legal on an unreachable path. -/
def skipped := Control.land (Control.ofI32 (.literal 0 rfl : I32 DraftCtx))
  (.ofI32 (.div (.literal 1 rfl) (.literal 0 rfl)))

theorem ready : Control.Prepared limits skipped (fun _ : Unit => fun _ => none) (fun _ => 0) :=
  skipped.prepareConstant fun _ =>
    ⟨1,.andSkip (.i32 (src := I32Bindings.empty) (.literal rfl) (by intro _ _ h; cases h))⟩

abbrev safeBody := CFunc.Body.integer (skipped.prepare
  limits.forReturn ready.defined ready.resources.constantReturn)
def safeFunction := mkFuncWithBody prototype safeBody
def valid : CProgram :=
  { mods := [{ funcs := [safeFunction], pool := [] }], main := 0,
    pool := [], requiresCost := limits.requiresCost }

theorem closed : valid.ClosedExpressions safeBody :=
  valid.prepareExpressions safeBody

theorem program : ProgramMeetsSpec valid := closed.spec

namespace Registry

def answer : CheckedInteger DraftCtx (fun _ : Unit => fun _ => none) (.fixed .s32) (fun _ => 37) :=
  .literal .s32 37

abbrev scalar := answer.scalar .x86_64
abbrev entryBody := CFunc.Body.scalar (scalar.prepare limits.forReturn)
abbrev floating := FloatControl.Computes.scalar (scalar.toFloat .binary64)
abbrev floatBody := CFunc.Body.floating (floating.prepare limits.forReturn)
def entryFunction := mkFuncWithBody prototype entryBody
def floatFunction := mkFuncWithBody (params := .nil) .mk floatBody

/-- Same signature in the first and last slots. The middle slot has a
different result type. All three functions must fit the source budget. -/
def bundle (main work : Nat) : CProgram.{0} :=
  { mods := [⟨[safeFunction],[]⟩,⟨[floatFunction,entryFunction],[]⟩],
    main, pool := [], requiresCost := fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ 0 }

theorem fits_iff (work : Nat) :
    (bundle 2 work).ClosedExpressions entryBody ↔ 3 ≤ work := by
  constructor
  · exact fun h => (h.cost 0).1
  · intro fits
    exact (bundle 2 work).prepareExpressions entryBody (cost := fun _ => ⟨fits,Nat.le_refl _⟩)

theorem admitted : (bundle 2 3).ClosedExpressions entryBody :=
  (bundle 2 3).prepareExpressions entryBody

theorem first : (bundle 0 3).ClosedExpressions safeBody :=
  (bundle 0 3).prepareExpressions safeBody

theorem wrong_slot (work : Nat) : ¬ (bundle 0 work).ClosedExpressions entryBody := by
  intro h
  have bad : (3 : Nat) = 1 := congrArg (fun f => CFunc.declaredTime f 0)
    (Option.some.inj (show some safeFunction = some entryFunction from h.entry))
  contradiction

theorem denied : ¬ ProgramMeetsSpec (bundle 2 2) := by
  intro h
  exact (by decide : ¬ (3 : Nat) ≤ 2) (h.cost 0).1

theorem results : first.result () = 0 ∧ admitted.result () = 37 := ⟨rfl,rfl⟩

/-- A caller uses the registry's declaration order. Its own requirements
cover the chosen body plus dispatch, independently of the entry slot. -/
abbrev caller (work : Nat) :=
  (ScopedDraft.empty ((programFuncs (bundle 2 3)).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ 0)

theorem guarded_call : admitted.PreparedCall (caller 4) 0 safeBody :=
  admitted.prepareCall (caller 4) 0 safeBody

theorem float_call : admitted.PreparedCall (caller 3) 1 floatBody :=
  admitted.prepareCall (caller 3) 1 floatBody

theorem scalar_call : admitted.PreparedCall (caller 2) 2 entryBody :=
  admitted.prepareCall (caller 2) 2 entryBody

theorem call_fits (work : Nat) :
    admitted.PreparedCall (caller work) 0 safeBody ↔ 4 ≤ work :=
  ⟨fun c => (c.resources.accepted.2 0).1, fun fits =>
    admitted.prepareCall (caller work) 0 safeBody (found := rfl)
      (resources := .derive ⟨trivial,fun _ => ⟨fits,Nat.le_refl _⟩⟩)⟩

theorem wrong_callee (work : Nat) : ¬ admitted.PreparedCall (caller work) 0 entryBody := by
  intro c
  exact wrong_slot 3 { first with entry := c.found, signed := rfl }

private theorem selected (n : Nat) : safeBody.pathCost (safeBody.bindings ()) n 1 0 := by
    have test : Control.EvalIn (fun _ => none) (Control.ofI32 (.literal 0 rfl : I32 DraftCtx)) 0 0 :=
      .i32 (src := I32Bindings.empty) (.literal rfl) (by intro _ _ h; cases h)
    change Control.pathCost _ n (Control.land _ _) 1 0
    erw [Control.pathCost,test.choice true,ite_eq_right (by decide)]
    change (((CExpr.Usage.exactCost 0 0).seq (.exactCost 0 0)).seq .unit) 1 0
    rw [CExpr.Usage.unit,CExpr.Usage.seq_exact,CExpr.Usage.seq_exact]
    exact ⟨rfl,rfl⟩

/-- The skipped division costs nothing on the selected path. The caller
still needs the uniform four-unit bound established by call_fits. -/
theorem guarded_path (n : Nat) :
    let call := CProgram.ClosedExpressions.invocation guarded_call.found
    call.usage n 3 0 ∧ exprTimeFn call n = 4 ∧ exprMemFn call n = 0 := by
  obtain ⟨_,w,path⟩ := guarded_call.selectedPath ()
  have skip := selected n
  rw [(path n).1] at skip
  have one : 1 = w := skip.1
  subst w
  exact ⟨(path n).2.1,rfl,(path n).2.2.2⟩

namespace Stored

/-- The old entry and both other functions stay in place. The new
entry calls slot zero, whose control tree skips a division by zero. -/
theorem registry : (bundle 2 5).ClosedExpressions entryBody :=
  (bundle 2 5).prepareExpressions entryBody

theorem guardCall : registry.PreparedCall (caller 5) 0 safeBody :=
  registry.prepareCall (caller 5) 0 safeBody

theorem guardEntry : guardCall.Entry := guardCall.enter

theorem scalarCall : admitted.PreparedCall (caller 3) 2 entryBody :=
  admitted.prepareCall (caller 3) 2 entryBody

theorem scalarEntry : scalarCall.Entry := scalarCall.enter

theorem costs (n : Nat) :
    let fn := guardCall.store guardEntry.ready
    let src := guardCall.extend guardEntry.ready
    fn.parameters = [] ∧ fn.declaredTime n = 5 ∧ fn.declaredMem n = 0 ∧
    fn.usage n 4 0 ∧ src.main = 3 ∧ programWorstTime src n = 5 ∧ programWorstMem src n = 0 :=
  ⟨rfl,rfl,rfl,⟨_,(guarded_path n).1,rfl⟩,rfl,rfl,rfl⟩

/-- The standalone call fits. The return still needs its own unit. -/
theorem return_denied : ¬ guarded_call.Returning := by
  intro h
  exact (by decide : ¬ (5 : Nat) ≤ 4) (h.accepted.2.2 0).1

theorem tightProgram : admitted.PreparedCall (caller 5) 0 safeBody :=
  admitted.prepareCall (caller 5) 0 safeBody

theorem caller_fits : tightProgram.Returning := sourceResources

theorem program_denied : ¬ tightProgram.Entry := by
  intro h
  exact (by decide : ¬ (5 : Nat) ≤ 3) (h.cost 0).1

theorem floatCall : registry.PreparedCall (caller 4) 1 floatBody :=
  registry.prepareCall (caller 4) 1 floatBody

theorem float_storable : floatCall.Returning := sourceResources

theorem float_not_entry : ¬ floatCall.Entry := by
  intro h
  have impossible : ScalarDecl.floating .binary64 = .integer (.fixed .s32) := h.signed
  contradiction

/-- A replacement body with exactly the same type and standard costs.
Its return value is 42 instead of 37. -/
def replacement : CheckedInteger DraftCtx (fun _ : Unit => fun _ => none) (.fixed .s32) (fun _ => 42) :=
  .literal .s32 42

def other := mkFuncWithBody prototype
  (.scalar ((replacement.scalar .x86_64).prepare limits.forReturn))

def wrong : CProgram.{0} :=
  { (scalarCall.extend scalarEntry.ready) with
    mods := [⟨[safeFunction,floatFunction,other,scalarCall.store scalarEntry.ready],[]⟩] }

theorem prices_match : ProgramCallsResolve wrong := by
  intro site used
  have eq : site = ⟨2,entryFunction.signature,entryFunction.declaredTime,entryFunction.declaredMem⟩ :=
    List.mem_singleton.mp used
  subst site
  exact ⟨other,rfl,rfl,rfl,rfl⟩

theorem substitution_denied : ¬ ProgramMeetsSpec wrong := by
  intro spec
  have found : programFindFunc wrong 3 = some (scalarCall.store scalarEntry.ready) := rfl
  have eq : some other = some entryFunction := spec.linked _ (List.mem_of_getElem? found)
  cases eq

/-- Reuse the first checked caller, installing it with room for one
more call. The global slots stay at 0, 1, 2 and 3. -/
def middle := guardCall.route guardEntry.ready
def four := (bundle 2 7).addEntry middle.definition
theorem fourReady : four.ScalarRegistry :=
  ((bundle 2 7).prepareExpressions entryBody).registry.append middle

abbrev outerContext (limit : Nat) :=
  (ScopedDraft.empty ((programFuncs four).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ limit ∧ m.val n ≤ 0)

def outer := middle.call four (outerContext 7) 3
def five := four.addEntry outer.definition
theorem fiveReady : five.ScalarRegistry := fourReady.append outer

theorem nested_cost (size : Nat) :
    five.main = 4 ∧ programWorstTime five size = 7 ∧ programWorstMem five size = 0 ∧
    outer.definition.usage size 6 0 := by
  refine ⟨rfl,rfl,rfl,?_⟩
  exact outer.usage (w := 1) (safeBody.pathCost_subset (selected size))

theorem nested_denied :
    ¬ CExpr.ResourceProof ((outerContext 6).forActivation 0)
      (safeBody.callAt (middle.binding (p := four) (slot := 3) rfl).ref
        middle.definition.declaredTime middle.definition.declaredMem) := by
  intro h
  exact (by decide : ¬ (7 : Nat) ≤ 6) (h.accepted.2.2 0).1

namespace Arithmetic
open CExpr.ComputesInt

/-- Two uses of the same declaration surround a call to a guarded
function through slot 3. Promote the results before doing arithmetic. -/
def prior := (bundle 2 18).addEntry middle.definition
theorem installed : prior.ScalarRegistry :=
  ((bundle 2 18).prepareExpressions entryBody).registry.append middle

abbrev limits (work : Nat) :=
  (ScopedDraft.empty ((programFuncs prior).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ 0)

def f (work : Nat) :=
  invokeAt (.base (body := entryBody)) prior (limits work) 2 .s32 (fun _ : Unit => ())
def g (work : Nat) :=
  invokeAt middle prior (limits work) 3 .s32 (fun _ : Unit => ())

def difference {scope} {ctx : ScopedDraft scope} {a b}
    (first : CExpr.ComputesInt ctx .s32 (fun _ : Unit => 37) a)
    (second : CExpr.ComputesInt ctx .s32 (fun _ : Unit => 0) b) :=
  let left := convert .s64 first
  let neg := unary (z := fun _ => -37) .opposite rfl left (fun _ => by decide +kernel)
  let right := binary (z := fun _ => -37) (.ring .sumOp rfl) (convert .s64 second) neg
    (fun _ => by change ringAt .sumOp .s64 (convertInt .s64 0) (-37) = some (-37); decide +kernel)
  convert .s32 (binary (z := fun _ => 74) (.ring .differenceOp rfl) left right
    (fun _ => by change ringAt .differenceOp .s64 (convertInt .s64 37) (-37) = some 74; decide +kernel))

def total (work : Nat) := difference (f work) (g work)

theorem affordable (work : Nat) : (total work).Prepared ↔ 18 ≤ work := by
  refine ⟨fun h => (h.resources.accepted.2.2 0).1,fun ok => ?_⟩
  exact (total work).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 17 ≤ 18) ok,Nat.le_refl _⟩⟩,
      trivial,fun _ => ⟨ok,Nat.le_refl _⟩⟩ ⟨trivial,trivial⟩)

theorem ready : (total 18).Prepared := (total 18).prepare
def entry := CFunc.withInteger (total 18) ready
def program := prior.addEntry entry
theorem checked : program.ScalarRegistry := installed.appendInteger (total 18) ready

theorem costs (n : Nat) :
    (entry.calls.map CallSite.slot = [2,3,2]) ∧ programWorstTime program n = 18 ∧
      programWorstMem program n = 0 := ⟨rfl,rfl,rfl⟩

theorem selected_work (n : Nat) :
    (total 18).pathCost () n = CExpr.Usage.exactCost 16 0 ∧ entry.usage n 17 0 := by
  obtain ⟨_,w,path⟩ := middle.selectedPath ()
  have actual := selected n
  rw [(path n).1] at actual
  have one : 1 = w := actual.1
  subst w
  let a := ((entryBody.pathCost (entryBody.bindings ()) n).seq (.exactCost 1 0)).seq .unit
  let b := ((safeBody.pathCost (safeBody.bindings ()) n).seq (.exactCost 3 0)).seq .unit
  have chosen : (total 18).pathCost () n = CExpr.Usage.exactCost 16 0 := by
    change ((((a.seq .unit).seq (((b.seq .unit).seq ((a.seq .unit).seq .unit)).seq .unit)).seq
      .unit).seq .unit) = _
    have literal : entryBody.pathCost (entryBody.bindings ()) n = CExpr.Usage.exactCost 0 0 := rfl
    simp only [a,b,literal,(path n).1,CExpr.Usage.unit,CExpr.Usage.seq_exact]
    rfl
  obtain ⟨work,run⟩ := ready.activation ()
  have eq := (run n).1.symm.trans chosen
  have same : work = 16 := (show CExpr.Usage.exactCost 16 0 work 0 from
    eq ▸ (show CExpr.Usage.exactCost work 0 work 0 from ⟨rfl,rfl⟩)).1
  subst work
  exact ⟨chosen,(run n).2.1⟩

/-- Both signatures and costs still match after changing slot 2. The
new program fails because its result specification needs the original 37. -/
theorem replaced :
    let alternate := {program with mods :=
      [⟨[safeFunction,floatFunction,other,middle.definition,entry],[]⟩]}
    ¬ ProgramMeetsSpec alternate := by
  intro alt spec
  have found : programFindFunc alt 4 = some entry := rfl
  have links : (total 18).Linked alt := spec.linked _ (List.mem_of_getElem? found)
  have wrong : some other = some entryFunction := links.1
  cases wrong

/-- A well-typed call can return zero. A larger budget cannot establish
the operator's required division premise. -/
theorem no_quotient (z : Int) :
    ¬ (Resource.BinaryInteger.division (k := .s32) .quotient rfl).Apply
      (entryBody.intAt (k := .s32) rfl ()) (safeBody.intAt (k := .s32) rfl ()) z :=
  fun h => h.1.1 rfl

/-- Slot four is the previous compound return, in a registry with room
for the larger entry. Both invocations reuse the original declaration. -/
def five := ((bundle 2 40).addEntry middle.definition).addEntry entry

theorem fiveReady : five.ScalarRegistry :=
  (((bundle 2 40).prepareExpressions entryBody).registry.append middle).appendInteger (total 18) ready

abbrev budget (work : Nat) :=
  (ScopedDraft.empty ((programFuncs five).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ 0)

def twice (ctx : ScopedDraft ((programFuncs five).map CFunc.signature)) :=
  let t := ready.invoke five ctx 4 (fun _ : Unit => ())
  binary (z := fun _ => 148) (.ring .sumOp rfl) t t
    (fun _ => by change ringAt .sumOp .s32 74 74 = some 148; decide +kernel)

theorem twice_iff (work : Nat) : (twice (budget work)).Prepared ↔ 40 ≤ work := by
  refine ⟨fun h => (h.resources.accepted.2.2 0).1,fun ok => ?_⟩
  exact (twice (budget work)).prepare (resources := .derive
    ⟨⟨trivial,fun _ => ⟨Nat.le_trans (by decide : 39 ≤ 40) ok,Nat.le_refl _⟩⟩,
      trivial,fun _ => ⟨ok,Nat.le_refl _⟩⟩ ⟨trivial,trivial⟩)

theorem twiceReady : (twice (budget 40)).Prepared := (twice (budget 40)).prepare
def twiceEntry := CFunc.withInteger (twice (budget 40)) twiceReady
def six := five.addEntry twiceEntry
theorem sixReady : six.ScalarRegistry := fiveReady.appendInteger _ twiceReady

/-- The same five definitions fit a program limit of 18. Resolving
both calls cannot authorize a return costing 40 under that limit. -/
theorem stricter_program : ¬ (program.addEntry twiceEntry).ScalarRegistry := by
  intro checked
  exact (by decide : ¬ (40 : Nat) ≤ 18) (checked.spec.cost 0).1

theorem twice_costs (n : Nat) :
    twiceEntry.calls.map CallSite.slot = [4,4] ∧ programWorstTime six n = 40 ∧
    programWorstMem six n = 0 ∧ twiceEntry.usage n 38 0 := by
  refine ⟨rfl,rfl,rfl,?_⟩
  obtain ⟨work,run⟩ := twiceReady.activation ()
  have eq := (run n).1
  let each := (((total 18).pathCost () n).seq .unit).seq .unit
  change ((each.seq each).seq .unit) = _ at eq
  simp only [each,(selected_work n).1,CExpr.Usage.unit,CExpr.Usage.seq_exact] at eq
  have chosen : work = 37 := (show CExpr.Usage.exactCost 37 0 work 0 from
    eq.symm ▸ (show CExpr.Usage.exactCost work 0 work 0 from ⟨rfl,rfl⟩)).1
  subst work
  exact (run n).2.1

end Arithmetic

end Stored

end Registry

end Examples.BodyAdmission
