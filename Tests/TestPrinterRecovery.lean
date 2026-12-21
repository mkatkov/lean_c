import Tests.TestProgram
import LeanC.Native.StaticConstruction
import LeanC.Native.Construction
import LeanC.Printer.Execution

/-!
Check the typed CompCert C → Clight part of the proposed printer round trip.
This experiment assumes a typed expression and makes no claim that a C front
end has accepted any bytes. The signed addition is the delivered demo in
doc/clight.md. Its source admission and implementation proof remain intact.
-/

namespace TestPrinterRecovery
open LeanC TestProgram LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ce : Ctypes.composite_env}

/-- No preliminary statements or fresh temporaries. -/
def PureTranslation (ce : Ctypes.composite_env) (a : Csyntax.expr) (x : expr) : Prop :=
  SimplExpr.transl_expr ce .For_val a = SimplExpr.ret ([], x)

theorem literal (n : Int) :
    PureTranslation ce (.Eval (.Vint (word n)) (intType .s32)) (integerLiteral .s32 n) := by
  rfl

theorem add {a b : Csyntax.expr} {x y : expr}
    (left : PureTranslation ce a x) (right : PureTranslation ce b y) :
    PureTranslation ce (.Ebinop .Oadd a b (intType .s32)) (.Ebinop .Oadd x y (intType .s32)) := by
  unfold PureTranslation at *
  rw [SimplExpr.transl_expr, left, right]
  rfl

theorem return_shape {a : Csyntax.expr} {x : expr} (h : PureTranslation ce a x) :
    SimplExpr.transl_stmt ce (.Sreturn (some a)) =
      SimplExpr.ret (.Ssequence .Sskip (.Sreturn (some x))) := by
  unfold PureTranslation at h
  rw [SimplExpr.transl_stmt, SimplExpr.transl_expression, h]
  rfl

theorem closed : demoProg.ClosedExpressions (.signed demoReady) :=
  demoProg.prepareExpressions (.signed demoReady)

def delivered := closed.deliver

def sum := expr.Ebinop .Oadd (integerLiteral .s32 1) (integerLiteral .s32 2) (intType .s32)
def direct := statement.Sreturn (some sum)
def recovered := statement.Ssequence .Sskip direct

example : delivered.val.prog_defs =
    [(delivered.val.prog_main, .Gfun (.Internal (Main.functionOf [] direct)))] := rfl

def typed := Csyntax.expr.Ebinop .Oadd (.Eval (.Vint (word 1)) (intType .s32))
  (.Eval (.Vint (word 2)) (intType .s32)) (intType .s32)

theorem translated (ce : Ctypes.composite_env) :
    SimplExpr.transl_stmt ce (.Sreturn (some typed)) = SimplExpr.ret recovered :=
  return_shape (add (literal 1) (literal 2))

/-- For any closed, checked signed expression, the same evaluation theorem
justifies both returns. Neither execution allocates nor changes memory. -/
theorem return_runs {I : Type} {src : CExpr DraftCtx CInt32Type} {ctx : DraftCtx}
    {result : I → Int} {x : expr}
    (checked : I32Correct ctx src (fun _ => I32Bindings.empty) result x)
    (i : I) (xi : ExternalCalls) (ge : genv) (m : mem) :
    let body := statement.Sreturn (some x)
    let start := fun stmt => state.Callstate (.Internal (Main.functionOf [] stmt)) [] .Kstop m
    let finish := state.Returnstate (represent (result i)) .Kstop m
    Silent xi ge 2 (start body) finish ∧
    Silent xi ge 4 (start (.Ssequence .Sskip body)) finish := by
  intro body start finish
  have init : Matches (I32Bindings.empty : I32Bindings DraftCtx).lookup (create_undef_temps []) := by
    intro j z h
    cases h
  have read := (checked.evaluate i init ge empty_env m).2
  exact Printer.returns_exact checked.type_correct read xi

/-- With one fixed cap, what part of the exit contract survives the
typed return translation? The two executions can use different global
environments. Each preserves its own initial memory. -/
theorem common_cap_iff {I : Type} {src : CExpr DraftCtx CInt32Type} {ctx : DraftCtx}
    {result : I → Int} {x : expr} {a : Csyntax.expr}
    (checked : I32Correct ctx src (fun _ => I32Bindings.empty) result x)
    (translation : PureTranslation ce a x) (i : I) (xi : ExternalCalls)
    (before after : genv) (m m' : mem) (cap : Nat) :
    let body := statement.Sreturn (some x)
    let meets := fun ge memory stmt =>
      let s := state.Callstate (.Internal (Main.functionOf [] stmt)) [] .Kstop memory
      Total xi ge s (CProgram.ClosedExpressions.Exit ctx (result i) cap s)
    SimplExpr.transl_stmt ce (.Sreturn (some a)) = SimplExpr.ret (.Ssequence .Sskip body) ∧
      (meets before m body ∧ meets after m' (.Ssequence .Sskip body) ↔ 4 ≤ cap) := by
  intro body meets
  refine ⟨return_shape translation, ?_⟩
  have left := Printer.meets_exit_iff ctx cap (return_runs checked i xi before m).1
  have right := Printer.meets_exit_iff ctx cap (return_runs checked i xi after m').2
  exact ⟨fun ok => right.mp ok.2, fun ok => ⟨left.mpr (by omega),right.mpr ok⟩⟩

theorem four (xi : ExternalCalls) (ge : genv) (m : mem) :
    Silent xi ge 4 (.Callstate (.Internal (Main.functionOf [] recovered)) [] .Kstop m)
      (.Returnstate (represent 3) .Kstop m) :=
  (return_runs demoReady.correct () xi ge m).2

/-- Assume that the front end preserves the entry identifier and public names. -/
def candidate : Csyntax.program :=
  ⟨[(delivered.val.prog_main, .Gfun (.Internal
      ⟨intType .s32, CompCert4Lean.Common.AST.cc_default, [], [], .Sreturn (some typed)⟩))],
    delivered.val.prog_public, delivered.val.prog_main, [], CompCert4Lean.Lib.Maps.PTree.empty _, rfl⟩

def recoveredProgram : program :=
  { delivered.val with prog_defs :=
      [(delivered.val.prog_main, .Gfun (.Internal (Main.functionOf [] recovered)))] }

theorem translated_program (ctx : SimplExpr.FreshIdentContext) :
    SimplExpr.transl_program ctx candidate = .OK recoveredProgram := by rfl

theorem startup : ∃ m, initial_state recoveredProgram
    (.Callstate (.Internal (Main.functionOf [] recovered)) [] .Kstop m) := by
  obtain ⟨m,init⟩ := Static.init_exists recoveredProgram (by
    intro id v h
    cases List.mem_singleton.mp h)
  exact ⟨m,.intro .xH _ _ init rfl rfl rfl⟩

theorem original_budget (xi : ExternalCalls) (s : state) (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s (closed.Outcome () s) :=
  (delivered.property.runs () xi s start).2

/-- Keep one cap on both programs. The original budget remains binding.
A separate four-step claim is true for this candidate at every initial state. -/
theorem recovered_iff (xi : ExternalCalls) (cap : Nat) :
    (∀ s, initial_state recoveredProgram s →
      Total xi (globalenv recoveredProgram) s
        (CProgram.ClosedExpressions.Exit (CExpr.constantLimits []) 3 cap s)) ↔ 4 ≤ cap := by
  obtain ⟨m,start⟩ := startup
  have exactCap := Printer.meets_exit_iff (CExpr.constantLimits []) cap
    (four xi (globalenv recoveredProgram) m)
  constructor
  · exact fun h => exactCap.mp (h _ start)
  · intro enough s begins
    cases Main.initial_unique start begins
    exact exactCap.mpr enough

theorem budget_failure (xi : ExternalCalls) :
    ¬ ∀ s, initial_state recoveredProgram s →
      Total xi (globalenv recoveredProgram) s (closed.Outcome () s) :=
  fun h => (by decide : ¬ 4 ≤ 2) ((recovered_iff xi 2).mp h)

theorem no_exact_recovery (ctx : SimplExpr.FreshIdentContext) :
    SimplExpr.transl_program ctx candidate ≠ .OK delivered.val := by
  rw [translated_program]
  intro same
  apply budget_failure Main.noProviders
  rw [CompCert4Lean.Common.Errors.res.OK.inj same]
  exact original_budget Main.noProviders

end TestPrinterRecovery
