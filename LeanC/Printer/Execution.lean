import LeanC.Printer.Translation

/-! Execute the original and translated parameterless main under the same
Clight exit predicate. The additional sequence requires two transitions. -/
namespace LeanC.Printer
open LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem returns_exact {x : expr} {z : Int} {ge : genv} {m : mem}
    (typed : typeof x = intType .s32)
    (read : ExactValue ge empty_env (create_undef_temps []) m x (represent z))
    (xi : ExternalCalls) :
    let body := statement.Sreturn (some x)
    let start := fun stmt => state.Callstate (.Internal (Main.functionOf [] stmt)) [] .Kstop m
    let finish := state.Returnstate (represent z) .Kstop m
    Silent xi ge 2 (start body) finish ∧
    Silent xi ge 4 (start (.Ssequence .Sskip body)) finish := by
  intro body start finish
  have returns (stmt : statement) :
      Silent xi ge 1 (.State (Main.functionOf [] stmt) body .Kstop empty_env
        (create_undef_temps []) m) finish := by
    exact .next (Main.return_value _ read (by rw [typed]; rfl) xi) rfl (.done _)
  refine ⟨.next (Main.enter ge [] body m xi) rfl (returns _), ?_⟩
  refine .next (Main.enter ge [] _ m xi) rfl ?_
  refine .next (Main.begin_sequence xi ge _ _ _ _ _ _ _) rfl ?_
  exact .next (Main.resume_sequence xi ge _ _ _ _ _ _) rfl (returns _)

/-- The exact criterion for preserving a given transition cap. The result,
trace, intermediate memory, peak and retained bytes, and all supported
pure target requirements are fixed by the original Exit predicate. -/
theorem meets_exit_iff {xi : ExternalCalls} {ge : genv} {n : Nat} {m : mem}
    {fn : function} {z : Int} (ctx : DraftCtx) (cap : Nat)
    (run : Silent xi ge n (.Callstate (.Internal fn) [] .Kstop m)
      (.Returnstate (represent z) .Kstop m)) :
    let start := state.Callstate (.Internal fn) [] .Kstop m
    Total xi ge start (CProgram.ClosedExpressions.Exit ctx z cap start) ↔ n ≤ cap := by
  intro start
  constructor
  · intro all
    have path := (run.exact E0 _).mpr ⟨rfl,rfl⟩
    obtain ⟨xs,_,len,_,post⟩ := all.all_returns (fun _ _ h => ⟨_,h.1⟩) path (.intro _ _)
    exact len ▸ post.2.2.2.2.1.time
  · intro enough
    apply Total.weaken (pure_steps run).record
    rintro xs last ⟨path,pure⟩
    refine ⟨by rw [pure.result]; exact .intro _ _,pure.silent,by rw [pure.result]; rfl,
      pure.unchanged,pure.budget.relax enough (Nat.le_refl _) (Nat.le_refl _),?_⟩
    intro size extras supports
    exact supports.sound size path ⟨_,_,pure⟩

def Runs (code : program) (ctx : DraftCtx) (z : Int) (xi : ExternalCalls) (cap : Nat) :=
  ∀ s, initial_state code s →
    Total xi (globalenv code) s (CProgram.ClosedExpressions.Exit ctx z cap s)

def recoveredEntry (b : expr) : program :=
  entryBody (.Ssequence .Sskip (.Sreturn (some b)))

private theorem translated {u : Csyntax.expr} {b : expr}
    (tr : ∀ ce, SimplExpr.transl_stmt ce (.Sreturn (some u)) =
      SimplExpr.ret (.Ssequence .Sskip (.Sreturn (some b))))
    (names : SimplExpr.FreshIdentContext) :
    SimplExpr.transl_program names (typedEntry u) = .OK (recoveredEntry b) := by
  simp only [SimplExpr.transl_program,typedEntry,Ctypes.program_of_program,
    CompCert4Lean.Common.AST.transform_partial_program,
    CompCert4Lean.Common.AST.transform_partial_program2,CompCert4Lean.Common.AST.transf_globdefs,
    SimplExpr.transl_fundef,SimplExpr.transl_function]
  erw [tr]
  rfl

private theorem startup (body : statement) {z : Int} {n : Nat}
    (run : ∀ xi ge m,
      Silent xi ge n (.Callstate (.Internal (Main.functionOf [] body)) [] .Kstop m)
        (.Returnstate (represent z) .Kstop m)) :
    (∃ s, initial_state (entryBody body) s) ∧ ∀ ctx xi cap,
      Runs (entryBody body) ctx z xi cap ↔ n ≤ cap := by
  obtain ⟨m,init⟩ := Static.init_exists (entryBody body) (by
    intro id v h
    cases List.mem_singleton.mp h)
  have start : initial_state (entryBody body)
      (.Callstate (.Internal (Main.functionOf [] body)) [] .Kstop m) :=
    .intro .xH _ _ init rfl rfl rfl
  refine ⟨⟨_,start⟩,?_⟩
  intro ctx xi cap
  have bound := meets_exit_iff ctx cap (run xi (globalenv (entryBody body)) m)
  constructor
  · exact fun h => bound.mp (h _ start)
  · intro enough s begins
    cases Main.initial_unique start begins
    exact bound.mpr enough

variable {a : expr} {u : Csyntax.expr} {z : Int}

/-- The delivered direct-return form has a two-transition execution. -/
theorem Signed.direct (h : Signed a z) :
    (∃ s, initial_state (entry a) s) ∧
      ∀ ctx xi cap, Runs (entry a) ctx z xi cap ↔ 2 ≤ cap :=
  startup (.Sreturn (some a)) fun xi ge m =>
    (returns_exact h.exact.1 (h.exact.2 ge _ _ m) xi).1

/-- The singleton typed program translates for every choice of fresh
identifiers. Its exit guarantee is achievable exactly from four steps. -/
theorem Rendered.program (h : Rendered a u z) :
    ∃ b, (∀ names, SimplExpr.transl_program names (typedEntry u) = .OK (recoveredEntry b)) ∧
      (∃ s, initial_state (recoveredEntry b) s) ∧
      ∀ ctx xi cap, Runs (recoveredEntry b) ctx z xi cap ↔ 4 ≤ cap := by
  obtain ⟨b,tr,typed,read⟩ := h.return_shape
  exact ⟨b,translated tr,startup (.Ssequence .Sskip (.Sreturn (some b))) fun xi ge m =>
    (returns_exact typed (read ge _ _ m) xi).2⟩

end LeanC.Printer
