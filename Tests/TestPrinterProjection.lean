import Tests.TestPrinterLowerBound
import Tests.TestPrinterBytes

/-!
Can the initial sequence and skip account for the entire transition
discrepancy? This experiment leaves the pinned reader unchanged. It runs
a distinct Clight program obtained from the reader's output, and retains
the execution of that output at its actual cost.
-/
namespace TestPrinterProjection
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Printer
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Keep the entire program and the exact recovered expression. The only
change allowed here is dropping the empty prelude to a value return. -/
def project (code : program) : Option program := do
  let [(name, .Gfun (.Internal f))] := code.prog_defs | none
  let .Ssequence .Sskip (.Sreturn (some e)) := f.fn_body | none
  return {code with prog_defs :=
    [(name, .Gfun (.Internal {f with fn_body := .Sreturn (some e)}))]}

theorem project_recovered (e : expr) : project (recoveredEntry e) = some (entry e) := rfl

/-- A deterministic silent execution ending at a final state fixes the
length of every complete execution, including competitors of other lengths. -/
private theorem length_eq {xi : ExternalCalls} {ge : genv} {s t last z r tr n k}
    (run : Silent xi ge n s t) (done : final_state t z)
    (path : starN (step1 xi) ge k s tr last) (stop : final_state last r) :
    k = n := by
  induction run generalizing k tr with
  | done =>
    cases path with
    | refl => rfl
    | step _ _ _ _ _ _ _ first _ _ => exact (stopped done ⟨_,_,first⟩).elim
  | next step _ _ ih =>
    cases path with
    | refl => exact (stopped stop ⟨_,_,(step _ _).mpr ⟨rfl,rfl⟩⟩).elim
    | step _ _ _ _ _ _ _ first rest _ =>
      obtain ⟨rfl,rfl⟩ := (step _ _).mp first
      exact congrArg Nat.succ (ih done rest)

/-- Full observations from the actual global environment. Initial memory
is explicit so executions in different programs can be compared. -/
def Exact (code : program) (m : mem) (z : Int) (xi : ExternalCalls) (steps : Nat) :=
  (∃ s, initial_state code s ∧ memoryOf s = m) ∧
  (∀ ctx cap, Runs code ctx z xi cap ↔ steps ≤ cap) ∧
  ∀ n tr last r,
    (∃ s, initial_state code s ∧ starN (step1 xi) (globalenv code) n s tr last ∧
      final_state last r) ↔
    n = steps ∧ tr = E0 ∧ last = .Returnstate (represent z) .Kstop m ∧ r = word z

private theorem exact_of_silent {body : statement} {m : mem} {z : Int} {xi : ExternalCalls}
    {steps : Nat} (init : Genv.init_mem (Static.image (entryBody body)) = some m)
    (run : Silent xi (globalenv (entryBody body)) steps
      (.Callstate (.Internal (Main.functionOf [] body)) [] .Kstop m)
      (.Returnstate (represent z) .Kstop m)) :
    Exact (entryBody body) m z xi steps := by
  have start : initial_state (entryBody body)
      (.Callstate (.Internal (Main.functionOf [] body)) [] .Kstop m) :=
    .intro .xH _ _ init rfl rfl rfl
  refine ⟨⟨_,start,rfl⟩,?_,?_⟩
  · intro ctx cap
    have bound := meets_exit_iff ctx cap run
    constructor
    · exact fun h => bound.mp (h _ start)
    · intro fits s begins
      cases Main.initial_unique start begins
      exact bound.mpr fits
  intro n tr last r
  constructor
  · rintro ⟨_,begins,path,stop⟩
    cases Main.initial_unique start begins
    obtain rfl := length_eq run (.intro _ _) path stop
    obtain ⟨rfl,rfl⟩ := (run.exact _ _).mp path
    cases stop
    exact ⟨rfl,rfl,rfl,rfl⟩
  · rintro ⟨rfl,rfl,rfl,rfl⟩
    exact ⟨_,start,(run.exact _ _).mpr ⟨rfl,rfl⟩,.intro _ _⟩

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

/-- Keep the parsed expression and both Clight return expressions.
The call preservation proof needs their behavior on arbitrary memories. -/
theorem detailed (file : Printer.File h) :
    h.Implements file.delivered.val ∧ ∃ a z u b m,
      file.delivered.val = entry a ∧ Signed a z ∧ Rendered a u z ∧
      readTyped file.bytes = some (typedEntry u) ∧
      (∀ names, readC names file.bytes = some (recoveredEntry b)) ∧
      typeof b = intType .s32 ∧ (∀ ge e le m, ExactValue ge e le m b (represent z)) ∧
      ∀ i xi, Exact file.delivered.val m (h.result i) xi 2 ∧
        Exact (recoveredEntry b) m (h.result i) xi 4 ∧ Exact (entry b) m (h.result i) xi 2 := by
  obtain ⟨source,a,z,u,orig,valid,rendered,parsed⟩ := file.recovery
  obtain ⟨b,stmt,ty,read⟩ := rendered.return_shape
  have recovered (names) : readC names file.bytes = some (recoveredEntry b) := by
    unfold readC
    rw [parsed]
    simp only [Option.bind, Option.bind_eq_bind, SimplExpr.transl_program,typedEntry,
      Ctypes.program_of_program,CompCert4Lean.Common.AST.transform_partial_program,
      CompCert4Lean.Common.AST.transform_partial_program2,CompCert4Lean.Common.AST.transf_globdefs,
      SimplExpr.transl_fundef,SimplExpr.transl_function]
    erw [stmt]
    rfl
  obtain ⟨m,init⟩ := Static.init_exists (entry a) (by
    intro id v member
    cases List.mem_singleton.mp member)
  have start : initial_state (entry a)
      (.Callstate (.Internal (Main.functionOf [] (.Sreturn (some a)))) [] .Kstop m) :=
    .intro .xH _ _ init rfl rfl rfl
  refine ⟨source,a,z,u,b,m,orig,valid,rendered,parsed,recovered,ty,read,?_⟩
  intro i xi
  have run := (returns_exact valid.exact.1 (valid.exact.2 (globalenv (entry a)) _ _ m) xi).1
  have same : word z = word (h.result i) := by
    have agrees := source.returns_iff i xi E0 (word z)
    rw [orig] at agrees
    exact (agrees.mp ⟨_,_,_,start,(run.exact _ _).mpr ⟨rfl,rfl⟩,.intro _ _⟩).2
  have execution (ge) := returns_exact ty (read ge _ _ m) xi
  have first : Exact (entry a) m z xi 2 := exact_of_silent init run
  have second : Exact (recoveredEntry b) m z xi 4 :=
    exact_of_silent (body := .Ssequence .Sskip (.Sreturn (some b))) init (execution _).2
  have third : Exact (entry b) m z xi 2 :=
    exact_of_silent (body := .Sreturn (some b)) init (execution _).1
  rw [orig]
  have all := And.intro first (And.intro second third)
  unfold Exact Runs CProgram.ClosedExpressions.Exit CProgram.ClosedExpressions.ExitAt represent at all ⊢
  rw [same] at all
  exact all

/-- All three executions share the initial memory, return word and final
state. The four transitions of the pinned output are still required.
The projection runs the recovered expression, including any arithmetic
used to spell a negative literal. -/
theorem comparison (file : Printer.File h) :
    h.Implements file.delivered.val ∧ ∃ raw projected m,
      (∀ names, readC names file.bytes = some raw) ∧ project raw = some projected ∧
      ∀ i xi, Exact file.delivered.val m (h.result i) xi 2 ∧
        Exact raw m (h.result i) xi 4 ∧ Exact projected m (h.result i) xi 2 := by
  obtain ⟨source,_,_,_,b,m,_,_,_,_,raw,_,_,all⟩ := detailed file
  exact ⟨source,_,_,m,raw,project_recovered b,all⟩

/-- At the original cap, the exit predicate fails on the pinned output
and holds after the projection. The proof never weakens that cap. -/
theorem outcome (file : Printer.File h) :
    h.Implements file.delivered.val ∧ ∃ raw projected,
      (∀ names, readC names file.bytes = some raw) ∧ project raw = some projected ∧
      (∃ s, initial_state raw s) ∧ (∃ s, initial_state projected s) ∧
      ∀ i xi, (¬ ∀ s, initial_state raw s → Total xi (globalenv raw) s (h.Outcome i s)) ∧
        (∀ s, initial_state projected s → Total xi (globalenv projected) s (h.Outcome i s)) := by
  obtain ⟨source,raw,projected,m,got,drop,all⟩ := comparison file
  obtain ⟨i⟩ := body.admitted.1
  obtain ⟨_,rawRuns,projectedRuns⟩ := all i Main.noProviders
  refine ⟨source,raw,projected,got,drop,?_,?_,?_⟩
  · obtain ⟨s,start,_⟩ := rawRuns.1
    exact ⟨s,start⟩
  · obtain ⟨s,start,_⟩ := projectedRuns.1
    exact ⟨s,start⟩
  intro j xi
  obtain ⟨_,pinned,direct⟩ := all j xi
  have zero := TestPrinterLowerBound.original_tests file
  exact ⟨fun bad => (by omega : ¬ 4 ≤ body.tests + 2)
    ((pinned.2.1 body.context (body.tests + 2)).mp bad),
    (direct.2.1 body.context (body.tests + 2)).mpr (by omega)⟩

/-- Rendering a delivered expression determines the typed tree even
when its negative constants are spelled as arithmetic. -/
private theorem unique_rendering {e u z} (left : Rendered e u z) :
    ∀ {e' u' z'}, Rendered e' u' z' → e = e' → u = u' := by
  induction left with
  | @literal z fits =>
    intro e' u' z' right eq
    cases right with
    | literal fits' =>
      have w := (expr.Econst_int.inj eq).1
      have v := congrArg (fun n => CompCert4Lean.Foundation.Numbers.Rocq.Coq.intOfZ
        (CompCert4Lean.Lib.Integers.Int.signed n)) w
      rw [observe_word fits,observe_word fits'] at v
      rw [v]
    | add | cast => simp [integerLiteral] at eq
  | add _ _ _ l r =>
    intro e' u' z' right eq
    cases right with
    | add a b _ =>
      obtain ⟨_,x,y,_⟩ := expr.Ebinop.inj eq
      rw [l a x,r b y]
    | cast | literal => simp [integerLiteral] at eq
  | cast _ ih =>
    intro e' u' z' right eq
    cases right with
    | cast arg => rw [ih arg (expr.Ecast.inj eq).1]
    | add | literal => simp [integerLiteral] at eq

theorem entry_inj {a b : expr} (eq : entry a = entry b) : a = b := by
  have defs := congrArg Ctypes.program.prog_defs eq
  have funs := (Prod.mk.inj (List.cons.inj defs).1).2
  have fns := Ctypes.fundef.Internal.inj (CompCert4Lean.Common.AST.globdef.Gfun.inj funs)
  exact Option.some.inj (statement.Sreturn.inj (congrArg function.fn_body fns))

private theorem parsed_of_rendered (file : Printer.File h) {e u z}
    (shape : file.delivered.val = entry e) (rel : Rendered e u z) :
    readTyped file.bytes = some (typedEntry u) := by
  obtain ⟨_,a,_,v,eq,_,r,got⟩ := file.recovery
  have same := entry_inj (eq.symm.trans shape)
  rw [unique_rendering r rel same] at got
  exact got

open TestPrinterBytes

private theorem sum_rendered : Rendered sum
    (.Ebinop .Oadd (typedLiteral 1) (typedLiteral 2) (intType .s32)) 3 :=
  .add (.literal (z := 1) (by decide)) (.literal (z := 2) (by decide)) (by decide)


/-- With positive literals, the demo even recovers the exact delivered
program, including the operands and their addition. -/
theorem demo_exact (names : SimplExpr.FreshIdentContext) :
    (readC names demo.bytes).bind project = some demo.delivered.val := by
  unfold readC
  rw [parsed_of_rendered demo rfl sum_rendered]
  rfl

/-- The minimum signed literal is represented by a subtraction in the
recovered expression. Even after the empty prelude is gone, the exact
code field of the original implementation predicate cannot hold. -/
theorem minimum_differs (names : SimplExpr.FreshIdentContext) :
    ∃ code, (readC names edge.bytes).bind project = some code ∧ ¬ edgeClosed.Implements code := by
  let max := integerLiteral .s32 2147483647
  let min := expr.Ebinop .Osub (.Eunop .Oneg max (intType .s32)) (integerLiteral .s32 1) (intType .s32)
  let code := entry (.Ebinop .Oadd min sum (intType .s32))
  refine ⟨code,?_,?_⟩
  · unfold readC
    rw [parsed_of_rendered edge rfl (.add (.literal (z := -2147483648) (by decide)) sum_rendered (by decide))]
    rfl
  · intro bad
    have eq := bad.exactCode.trans edge.delivered.property.exactCode.symm
    have diff : min = integerLiteral .s32 (-2147483648) :=
      (expr.Ebinop.inj (entry_inj (a := .Ebinop .Oadd min sum (intType .s32))
        (b := .Ebinop .Oadd (integerLiteral .s32 (-2147483648)) sum (intType .s32)) eq)).2.1
    simp [min,integerLiteral] at diff

end TestPrinterProjection
