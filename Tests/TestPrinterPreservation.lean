import Tests.TestPrinterProjection
import Tests.TestPrinterCosts

/-!
Semantic preservation for the separate projected reader on the pinned
x86-64 Linux model. The reader accepts the canonical C11 fragment printed by
LeanC. This experiment retains the pinned reader and its actual step count.
-/
namespace TestPrinterPreservation
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.Static LeanC.Printer
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Flocq.IEEE754.Binary
open TestPrinterProjection
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def readProjected (names : SimplExpr.FreshIdentContext) (bytes : ByteArray) : Option program :=
  (readC names bytes).bind project

private abbrev direct (a : expr) := Main.functionOf [] (.Sreturn (some a))

private theorem invoke {x : expr} {z : Int} {ge : genv} {m : mem}
    (typed : typeof x = intType .s32)
    (read : ExactValue ge empty_env (create_undef_temps []) m x (represent z))
    (xi : ExternalCalls) (k : cont) :
    Silent xi ge 2 (.Callstate (.Internal (direct x)) [] k m)
      (.Returnstate (represent z) (call_cont k) m) :=
  .next (Main.enter ge [] _ m xi) rfl
    (.next (Main.return_value _ read (by rw [typed]; rfl) xi) rfl (.done _))

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

/-- Every registered slot resolves to the corresponding new function.
This compares actual internal calls, including arbitrary continuations,
independently of the initial memory chosen at program startup. -/
def Installed (p : CProgram.{u}) (original code : program) : Prop :=
  ∀ {slot : Nat} {α : Type} [IsCType α] {params : CVarScope []}
    {proto : CFunctionType params false α} {term : CExpr DraftCtx α}
    {b : CFunc.Body.{u} [] term},
    programFindFunc p slot = some (mkFuncWithBody proto b) →
    b.decl.type = α ∧ ∃ fn,
      Resolves (globalenv code) empty_env (poolId 0 slot) (.Internal fn) []
        (scalarExprType b.decl) ∧
      ∀ i xi k m, ∃ n, n ≤ b.tests ∧ ∃ v,
        ScalarResult b.decl (b.decl.observe (b.value i)) v ∧
        Silent xi (globalenv original) (n + 2) (.Callstate (.Internal b.closedFunction) [] k m)
          (.Returnstate v (call_cont k) m) ∧
        Silent xi (globalenv code) (n + 2) (.Callstate (.Internal fn) [] k m)
          (.Returnstate v (call_cont k) m)

private theorem install {a b : expr} {z : Int} (source : h.Implements (entry a))
    (orig : Signed a z) (typed : typeof b = intType .s32)
    (read : ∀ ge e le m, ExactValue ge e le m b (represent z)) :
    Installed p (entry a) (entry b) := by
  intro slot α inst params proto term target found
  obtain ⟨type,_,run⟩ := source.installed found
  have old : (poolId 0 slot,.Gfun (.Internal target.closedFunction)) ∈
      (image (entry a)).prog_defs := by
    rw [source.exactCode]
    exact h.atSlot found
  have pair := Prod.mk.inj (List.mem_singleton.mp old)
  have fn : target.closedFunction = direct a :=
    Ctypes.fundef.Internal.inj (CompCert4Lean.Common.AST.globdef.Gfun.inj pair.2)
  have sign := target.closedSignature
  rw [fn] at sign
  have distinct : ((image (entry b)).prog_defs.map Prod.fst).Nodup := source.unique
  have member : (poolId 0 slot,.Gfun (.Internal (direct b))) ∈ (image (entry b)).prog_defs := by
    rw [pair.1]
    exact .head _
  refine ⟨type,direct b,resolvesFunction distinct member sign,?_⟩
  intro i xi k m
  obtain ⟨n,limit,v,obs,path⟩ := run i xi k m
  have zero := TestPrinterLowerBound.direct_tests target a (congrArg function.fn_body fn)
  obtain rfl := Nat.eq_zero_of_le_zero (Nat.le_trans limit (Nat.le_of_eq zero))
  rw [fn] at path
  have original := invoke orig.exact.1 (orig.exact.2 (globalenv (entry a)) _ _ m) xi k
  have eq := ((original.exact _ _).mp ((path.exact _ _).mpr ⟨rfl,rfl⟩)).2
  obtain rfl := (state.Returnstate.inj eq).1
  exact ⟨0,limit,_,obs,by rw [fn]; exact path,invoke typed (read _ _ _ _) xi k⟩

/-- Both programs have exactly the single public definition with the
signature, symbol, empty layouts and entry of `entry`. Only the return
expression may change. Preserve the original delivery and verify the
distinct projected program under the original bounds. -/
structure Preserved (file : Printer.File h) (code : program) : Prop where
  delivery : h.Implements file.delivered.val
  unique : ((image code).prog_defs.map Prod.fst).Nodup
  installed : Installed p file.delivered.val code
  runs : ∀ i xi start, initial_state code start →
    LeanC.Clight.IntegerModel.InRange .s32 (h.result i) ∧
      Total xi (globalenv code) start (h.Outcome i start)
  recovery : ∃ a z u b m,
    file.delivered.val = entry a ∧ code = entry b ∧ Signed a z ∧ Rendered a u z ∧
    readTyped file.bytes = some (typedEntry u) ∧
    (∀ names, readC names file.bytes = some (recoveredEntry b)) ∧
    typeof a = typeof b ∧
    (∀ ge e le mem v, eval_expr ge e le mem a v ↔ eval_expr ge e le mem b v) ∧
    ∀ i xi, TestPrinterCosts.TypedExit (typedEntry u) (h.result i) xi
        (TestPrinterCosts.work a + TestPrinterCosts.spelling a + 3) ∧
      TestPrinterProjection.Exact file.delivered.val m (h.result i) xi 2 ∧
      TestPrinterProjection.Exact (recoveredEntry b) m (h.result i) xi 4 ∧
      TestPrinterProjection.Exact code m (h.result i) xi 2

/-- Total for every supported delivery, with no premise that parsing or
projection succeeded. Typed C and both Clight images concern the same bytes. -/
theorem preservation (file : Printer.File h) : ∃ code, Preserved file code := by
  obtain ⟨source,a,z,u,b,m,eq,valid,rendered,parsed,raw,typed,read,all⟩ := detailed file
  have old : h.Implements (entry a) := eq ▸ source
  refine ⟨entry b,source,old.unique,?_,?_,a,z,u,b,m,eq,rfl,valid,rendered,parsed,raw,
    valid.exact.1.trans typed.symm,?_,?_⟩
  · rw [eq]
    exact install old valid typed read
  · intro i xi s starts
    obtain ⟨_,init⟩ := source.entry
    exact ⟨(source.runs i xi _ init).1,
      ((all i xi).2.2.2.1 body.context (body.tests + 2)).mpr (by omega) s starts⟩
  · intro ge e le mem v
    exact (valid.exact.2 ge e le mem v).trans (read ge e le mem v).symm
  · obtain ⟨_,x,c,_,same,parsed',_,_,_,both⟩ := TestPrinterCosts.comparison file
    have equal : a = x := entry_inj (eq.symm.trans same)
    subst x
    have sameCode := Option.some.inj (parsed'.symm.trans parsed)
    subst c
    exact fun i xi => ⟨(both i xi).1,all i xi⟩

theorem Preserved.recovers {file : Printer.File h} {code : program}
    (ok : Preserved file code) (names : SimplExpr.FreshIdentContext) :
    readProjected names file.bytes = some code := by
  obtain ⟨_,_,_,b,_,_,rfl,_,_,_,raw,_⟩ := ok.recovery
  rw [readProjected,raw]
  exact project_recovered b

/-- Compute the output via the complete emitted bytes. -/
def recover (file : Printer.File h) (names : SimplExpr.FreshIdentContext) :
    {code : program // Preserved file code} := by
  let output := readProjected names file.bytes
  have found : output.isSome := by
    obtain ⟨code,proof⟩ := preservation file
    exact Option.isSome_iff_exists.mpr ⟨code,proof.recovers names⟩
  refine ⟨output.get found,?_⟩
  obtain ⟨code,proof⟩ := preservation file
  have eq := Option.some.inj ((Option.some_get found).trans (proof.recovers names))
  exact eq.symm ▸ proof

variable {file : Printer.File h} {code : program}

/-- The typed C and both Clight entries initialize exactly the same
memory as the original program. Their call states refer to the actual
functions found in their respective global environments. -/
theorem Preserved.startup (ok : Preserved file code) :
    ∃ typed raw m f g u, readTyped file.bytes = some typed ∧
      (∀ names, readC names file.bytes = some raw) ∧
      initial_state file.delivered.val (.Callstate (.Internal body.closedFunction) [] .Kstop m) ∧
      Csem.initial_state typed (.Callstate (.Internal u) [] .Kstop m) ∧
      initial_state raw (.Callstate (.Internal f) [] .Kstop m) ∧
      initial_state code (.Callstate (.Internal g) [] .Kstop m) := by
  obtain ⟨_,_,u,b,_,orig,rfl,_,_,parsed,raw,_⟩ := ok.recovery
  obtain ⟨m,init⟩ := ok.delivery.entry
  let fn : Csyntax.function := ⟨intType .s32,CompCert4Lean.Common.AST.cc_default,[],[],
    .Sreturn (some u)⟩
  refine ⟨_,_,m,Main.functionOf [] (.Ssequence .Sskip (.Sreturn (some b))),direct b,fn,
    parsed,raw,init,?_⟩
  rw [orig] at init
  cases init with
  | intro _ _ _ mem _ _ _ =>
    exact ⟨.intro (b := .xH) mem rfl rfl rfl,.intro .xH _ _ mem rfl rfl rfl,
      .intro .xH _ _ mem rfl rfl rfl⟩

/-- Every terminating execution gives the same observable exit. The
reverse direction supplies a real execution for the promised exit. -/
theorem Preserved.returns_iff (ok : Preserved file code)
    (i : body.inputs) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (h.result i) := by
  obtain ⟨_,_,_,_,m,_,_,_,_,_,_,_,_,runs⟩ := ok.recovery
  have exactRun := (runs i xi).2.2.2.2.2
  constructor
  · rintro ⟨s,n,last,start,path,stop⟩
    obtain ⟨_,quiet,_,value⟩ := (exactRun n tr last r).mp ⟨s,start,path,stop⟩
    exact ⟨quiet,value⟩
  rintro ⟨rfl,rfl⟩
  obtain ⟨s,start,path,stop⟩ :=
    (exactRun 2 E0 (.Returnstate (represent (h.result i)) .Kstop m) (word (h.result i))).mpr
      ⟨rfl,rfl,rfl,rfl⟩
  exact ⟨_,_,_,start,path,stop⟩

/-- Direct correspondence with the typed C program accepted from the
same complete file. Csem and Clight retain separate step counts. -/
theorem Preserved.typed_iff (ok : Preserved file code)
    {typed : Csyntax.program} (parsed : readTyped file.bytes = some typed)
    (xi : ExternalCalls) (tr r) :
    (∃ s n last, Csem.initial_state typed s ∧
      starN (Csem.step xi) (Csem.globalenv typed) n s tr last ∧ Csem.final_state last r) ↔
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) := by
  obtain ⟨i⟩ := body.admitted.1
  obtain ⟨a,_,_,_,_,_,_,_,_,got,_,_,_,runs⟩ := ok.recovery
  obtain rfl := Option.some.inj (parsed.symm.trans got)
  have typedRuns := (runs i xi).1
  rw [ok.returns_iff i]
  constructor
  · rintro ⟨s,n,last,start,path,stop⟩
    exact ((typedRuns.iff n tr r).mp ⟨s,last,start,path,stop⟩).2
  rintro ⟨rfl,rfl⟩
  obtain ⟨s,last,start,path,stop⟩ :=
    (typedRuns.iff (TestPrinterCosts.work a + TestPrinterCosts.spelling a + 3) E0
      (word (h.result i))).mpr ⟨rfl,rfl,rfl⟩
  exact ⟨_,_,_,start,path,stop⟩

open TestPrinterBytes

#guard (recover demo ⟨.canonical⟩).val.prog_defs.length == 1
#guard (readProjected ⟨.canonical⟩ (demo.bytes ++ "extra".toUTF8)).isNone

theorem minimum (names : SimplExpr.FreshIdentContext) :
    Preserved edge (recover edge names).val ∧ ¬ edgeClosed.Implements (recover edge names).val := by
  obtain ⟨_,read,bad⟩ := minimum_differs names
  have ok := (recover edge names).property
  exact ⟨ok,fun exactCode => bad (Option.some.inj ((ok.recovers names).symm.trans read) ▸ exactCode)⟩

/-- The projected reader still uses the executable text. A replacement
file that returns zero fails the demo's original semantic obligation. -/
theorem wrong_return (names : SimplExpr.FreshIdentContext) :
    ∃ altered, readProjected names "int main(void) {\n  return (0);\n}\n".toUTF8 = some altered ∧
      ∀ xi cap, ¬ Runs altered (CExpr.constantLimits []) 3 xi cap := by
  have zero : Signed (integerLiteral .s32 0) 0 := .literal (by decide)
  obtain ⟨⟨s,start⟩,runs⟩ := zero.direct
  refine ⟨entry (integerLiteral .s32 0),?_,?_⟩
  · unfold readProjected readC
    rw [show readTyped "int main(void) {\n  return (0);\n}\n".toUTF8 = some (typedEntry (typedLiteral 0))
      from read_literal (z := 0) (by decide)]
    rfl
  intro xi cap bad
  obtain ⟨_,_,path,done,_⟩ :=
    ((runs (CExpr.constantLimits []) xi 2).mpr (by decide) s start).execution
  obtain ⟨_,_,_,_,other,_⟩ := (bad s start).all_returns (fun _ _ post => ⟨_,post.1⟩) path done
  have eq : word 0 = word 3 := by cases done; cases other
  exact (by decide : word 0 ≠ word 3) eq

end TestPrinterPreservation
