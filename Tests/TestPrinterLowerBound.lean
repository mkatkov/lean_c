import LeanC.Printer.Closed

/-! Can a different typed C body avoid the extra steps? Inspect the
actual output of SimplExpr for arbitrary internal functions, including
translations allocating temporaries and effectful expressions. -/
namespace TestPrinterLowerBound
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Any successful result, forgetting only the temporary supply. -/
private def Can {A : Type} (m : SimplExpr.mon A) (a : A) :=
  ∃ g g' h, m g = .Res a g' h

private theorem can_bind {A B : Type} {m : SimplExpr.mon A} {k : A → SimplExpr.mon B} {b : B}
    (ok : Can (SimplExpr.bind m k) b) : ∃ a, Can m a ∧ Can (k a) b := by
  obtain ⟨g,g',h,ok⟩ := ok
  unfold SimplExpr.bind at ok
  split at ok
  · contradiction
  next a j _ eq =>
    split at ok
    · contradiction
    next _ _ _ eq' =>
      cases ok
      exact ⟨a,⟨_,_,_,eq⟩,⟨_,_,_,eq'⟩⟩

private theorem can_ret {A : Type} {a b : A} (ok : Can (SimplExpr.ret a) b) : b = a := by
  obtain ⟨_,_,_,ok⟩ := ok
  cases ok
  rfl

private def Indirect (s : statement) := ∀ a, s ≠ .Sreturn (some a)

/-- At function entry these shapes cannot reach a value return in
one step. A sole goto has no target within the same body. -/
private def Delayed : statement → Prop
  | .Ssequence a _ | .Sloop a _ | .Slabel _ a => Indirect a
  | .Sskip | .Sbreak | .Scontinue | .Sreturn none | .Sgoto _ => True
  | _ => False

private theorem indirect {s : statement} (safe : Delayed s) : Indirect s := by
  rintro a rfl
  exact safe

private theorem delayed_seq (ss : List statement) : Delayed (SimplExpr.makeseq ss) := by
  suffices ∀ s, Delayed s → Delayed (SimplExpr.makeseq_rec s ss) from this .Sskip trivial
  induction ss with
  | nil => exact fun _ h => h
  | cons a tail ih =>
    intro s h
    exact ih (.Ssequence s a) (indirect h)

private theorem prelude {ce : Ctypes.composite_env} {x : Csyntax.expr} {s : statement} {a : expr}
    (ok : Can (SimplExpr.transl_expression ce x) (s,a)) : Indirect s := by
  rw [SimplExpr.transl_expression] at ok
  obtain ⟨⟨ss,_⟩,_,out⟩ := can_bind ok
  cases can_ret out
  exact indirect (delayed_seq ss)

open SimplExpr in
private theorem translated (ce : Ctypes.composite_env) (s : Csyntax.statement) :
    ∀ t, Can (transl_stmt ce s) t → Delayed t := by
  induction s using Csyntax.statement.rec (motive_2 := fun _ => True) with
  | LSnil | LScons => trivial
  | Sskip | Sbreak | Scontinue | Sgoto =>
    intro t ok
    rw [transl_stmt] at ok
    rw [can_ret ok]
    trivial
  | Sdo =>
    intro t ok
    rw [transl_stmt,transl_expr_stmt] at ok
    obtain ⟨⟨ss,_⟩,_,done⟩ := can_bind ok
    rw [can_ret done]
    exact delayed_seq ss
  | Ssequence _ _ left _ =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨a,ha,rest⟩ := can_bind ok
    obtain ⟨_,_,done⟩ := can_bind rest
    rw [can_ret done]
    exact indirect (left _ ha)
  | Sifthenelse =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨_,_,rest⟩ := can_bind ok
    obtain ⟨_,_,rest⟩ := can_bind rest
    obtain ⟨⟨p,_⟩,head,done⟩ := can_bind rest
    dsimp only at done
    split at done <;> rw [can_ret done] <;> exact prelude head
  | Swhile =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨_,_,rest⟩ := can_bind ok
    obtain ⟨_,_,done⟩ := can_bind rest
    rw [can_ret done]
    exact fun _ h => nomatch h
  | Sdowhile _ _ body =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨_,_,rest⟩ := can_bind ok
    obtain ⟨a,ha,done⟩ := can_bind rest
    rw [can_ret done]
    exact indirect (body _ ha)
  | Sfor _ _ _ _ init _ _ =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨a,ha,rest⟩ := can_bind ok
    obtain ⟨_,_,rest⟩ := can_bind rest
    obtain ⟨_,_,rest⟩ := can_bind rest
    obtain ⟨_,_,done⟩ := can_bind rest
    split at done <;> rw [can_ret done]
    · exact fun _ h => nomatch h
    · exact indirect (init _ ha)
  | Sreturn e =>
    intro t ok
    cases e with
    | none =>
      rw [transl_stmt] at ok
      rw [can_ret ok]
      trivial
    | some e =>
      rw [transl_stmt] at ok
      obtain ⟨⟨p,_⟩,head,done⟩ := can_bind ok
      rw [can_ret done]
      exact prelude head
  | Sswitch =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨⟨p,_⟩,head,rest⟩ := can_bind ok
    obtain ⟨_,_,done⟩ := can_bind rest
    rw [can_ret done]
    exact prelude head
  | Slabel _ _ body =>
    intro t ok
    rw [transl_stmt] at ok
    obtain ⟨a,ha,done⟩ := can_bind ok
    rw [can_ret done]
    exact indirect (body _ ha)

/-- An integer result in one step requires a direct return with a value. -/
private theorem at_least_two {xi : ExternalCalls} {ge : genv} {n f s k e le m tr last z}
    (safe : Indirect s) (run : starN (step1 xi) ge n (.State f s k e le m) tr last)
    (done : final_state last z) : 2 ≤ n := by
  cases run with
  | refl => cases done
  | step _ _ _ _ _ _ _ first rest _ =>
    cases rest with
    | step => omega
    | refl =>
      cases first with
      | step_return_1 => exact False.elim (safe _ rfl)
      | _ => cases done

private theorem body_steps {xi : ExternalCalls} {ge : genv} {n f s e le m tr last z}
    (root : s = function.fn_body f) (safe : Delayed s)
    (run : starN (step1 xi) ge n (.State f s .Kstop e le m) tr last)
    (done : final_state last z) : 3 ≤ n := by
  cases run with
  | refl => cases done
  | step _ _ _ _ _ _ _ first rest _ =>
    cases first with
    | step_seq | step_loop | step_label =>
      exact Nat.succ_le_succ (at_least_two safe rest done)
    | step_goto _ _ _ _ _ _ _ _ found =>
      simp [← root,find_label] at found
    | step_skip_call | step_return_0 =>
      cases rest with
      | refl => cases done
      | step _ _ _ _ _ _ _ impossible => cases impossible
    | _ => contradiction

theorem internal_steps {names : SimplExpr.FreshIdentContext} {ce : Ctypes.composite_env}
    {src : Csyntax.function} {f : function} {xi : ExternalCalls} {ge : genv} {n m tr last z}
    (ok : SimplExpr.transl_function names ce src = .OK f)
    (run : starN (step1 xi) ge n (.Callstate (.Internal f) [] .Kstop m) tr last)
    (done : final_state last z) : 4 ≤ n := by
  have safe : Delayed f.fn_body := by
    unfold SimplExpr.transl_function at ok
    split at ok
    · contradiction
    next t g h eq =>
      cases ok
      exact translated ce src.fn_body t ⟨_,_,_,eq⟩
  cases run with
  | refl => cases done
  | step _ _ _ _ _ _ _ first rest _ =>
    cases first
    exact Nat.succ_le_succ (body_steps rfl safe rest done)

open CompCert4Lean.Common.AST (ident globdef transf_globdefs)
open CompCert4Lean.Common.Errors (res)

/-- Invert the partial program transformation at a function definition.
This direction does not require unique names or a successful source lookup. -/
private theorem translated_member {A B V W : Type} {tf : ident → A → res B} {tv : ident → V → res W}
    {defs out} {id : ident} {f : B} (ok : transf_globdefs tf tv defs = .OK out)
    (member : (id, .Gfun f) ∈ out) : ∃ a, tf id a = .OK f := by
  induction defs generalizing out with
  | nil =>
    cases ok
    contradiction
  | cons head tail ih =>
    obtain ⟨name,fn | data⟩ := head
    · rw [transf_globdefs] at ok
      split at ok
      · contradiction
      next _ good =>
        split at ok
        · contradiction
        next _ rest =>
          cases ok
          rcases List.mem_cons.mp member with same | later
          · cases same
            exact ⟨fn,good⟩
          exact ih rest later
    · rw [transf_globdefs] at ok
      split at ok
      · contradiction
      split at ok
      · contradiction
      next _ rest =>
        cases ok
        rcases List.mem_cons.mp member with same | later
        · cases same
        exact ih rest later

private theorem internal_origin {names : SimplExpr.FreshIdentContext}
    {src : Csyntax.program} {code : program} {f : function} {id : ident}
    (ok : SimplExpr.transl_program names src = .OK code)
    (member : (id, .Gfun (.Internal f)) ∈ code.prog_defs) :
    ∃ a, SimplExpr.transl_function names src.prog_comp_env a = .OK f := by
  unfold SimplExpr.transl_program CompCert4Lean.Common.AST.transform_partial_program
    CompCert4Lean.Common.AST.transform_partial_program2 at ok
  split at ok
  · contradiction
  next _ defs =>
    cases ok
    split at defs
    · contradiction
    rename_i xs trans
    cases defs
    obtain ⟨a,good⟩ := translated_member trans member
    cases a with
    | External => cases good
    | Internal a =>
      dsimp [SimplExpr.transl_fundef] at good
      split at good
      · next _ eq => cases good; exact ⟨a,eq⟩
      · contradiction

/-- Every terminating integer exit from a translated internal entry
takes at least four steps, regardless of the input C syntax, temporary
supply, globals, external calls during execution or result. -/
theorem program_steps {names : SimplExpr.FreshIdentContext}
    {src : Csyntax.program} {code : program} {f : function} {xi : ExternalCalls} {n m tr last z}
    (ok : SimplExpr.transl_program names src = .OK code)
    (start : initial_state code (.Callstate (.Internal f) [] .Kstop m))
    (run : starN (step1 xi) (globalenv code) n (.Callstate (.Internal f) [] .Kstop m) tr last)
    (done : final_state last z) : 4 ≤ n := by
  cases start with
  | intro _ _ _ _ _ found _ =>
    obtain ⟨id,member⟩ := Genv.find_funct_ptr_inversion _ _ _ _ _ found
    obtain ⟨_,tr⟩ := internal_origin ok member
    exact internal_steps tr run done

open LeanC LeanC.Native LeanC.Native.Resource LeanC.Printer

/-- A root return rules out any test, including tests below casts. -/
private theorem direct_control {sz sg} {a : CExpr DraftCtx (CIntType sz sg)}
    (p : Control a) (use : expr → statement) (x : expr)
    (eq : p.emit use = .Sreturn (some x)) :
    maxTests p = 0 ∧ ∃ y, use y = .Sreturn (some x) := by
  induction p generalizing use with
  | leaf | integer | scalar =>
    rw [Control.emit] at eq
    exact ⟨rfl,_,eq⟩
  | cast _ _ ih =>
    rw [Control.emit] at eq
    obtain ⟨zero,_,same⟩ := ih _ eq
    exact ⟨zero,_,same⟩
  | tern _ _ _ _ ih _ _ | land _ _ ih _ | lor _ _ ih _ =>
    rw [Control.emit] at eq
    obtain ⟨_,_,bad⟩ := ih _ eq
    cases bad

theorem direct_tests {α : Type} [IsCType α] {src : CExpr DraftCtx α}
    (b : CFunc.Body [] src) (x : expr) (eq : b.closedFunction.fn_body = .Sreturn (some x)) :
    b.tests = 0 := by
  change b.consume (fun y => .Sreturn (some y)) = _ at eq
  cases b with
  | scalar => rfl
  | @integer _ _ _ _ _ _ _ tree _ =>
    exact (direct_control tree _ _ eq).1
  | @floating _ _ _ _ _ _ tree _ =>
    cases tree with
    | scalar => rfl
    | tern g _ _ =>
      rw [CFunc.Body.consume, FloatControl.emit,branchCode] at eq
      obtain ⟨_,_,bad⟩ := direct_control g _ _ eq
      cases bad

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

/-- Recover the actual bound from membership, even if the caller
supplies an arbitrary source construction and implementation proof. -/
theorem original_tests (file : Printer.File h) : body.tests = 0 := by
  obtain ⟨x,_,eq,_⟩ := file.supported
  obtain ⟨_,start⟩ := file.delivered.property.entry
  rw [eq] at start
  cases start with
  | intro _ _ _ _ _ found _ =>
    obtain ⟨id,member⟩ := Genv.find_funct_ptr_inversion _ _ _ _ _ found
    change (id, .Gfun (.Internal body.closedFunction)) ∈ (entry x).prog_defs at member
    have same : body.closedFunction = Main.functionOf [] (.Sreturn (some x)) := by
      exact Ctypes.fundef.Internal.inj (globdef.Gfun.inj (Prod.mk.inj (List.mem_singleton.mp member)).2)
    exact direct_tests body x (congrArg function.fn_body same)

/-- Seek *any* successful typed program with an internal entry satisfying
the given exit guarantee. No constraint on its expression or body. -/
def Feasible (names : SimplExpr.FreshIdentContext) (ctx : DraftCtx) (z : Int)
    (xi : ExternalCalls) (cap : Nat) :=
  ∃ typed code, SimplExpr.transl_program names typed = .OK code ∧
    (∃ fn m, initial_state code (.Callstate (.Internal fn) [] .Kstop m)) ∧
    Runs code ctx z xi cap

/-- Exact optimum across the entire typed language. The witness is the
actual emitted file, so the lower bound already holds with equality. -/
theorem optimal (file : Printer.File h) (names : SimplExpr.FreshIdentContext)
    (i : body.inputs) (xi : ExternalCalls) (cap : Nat) :
    Feasible names body.context (h.result i) xi cap ↔ 4 ≤ cap := by
  constructor
  · rintro ⟨typed,code,ok,⟨fn,m,start⟩,all⟩
    obtain ⟨xs,last,path,post⟩ := (all _ start).execution
    exact Nat.le_trans (program_steps ok start path post.1) post.2.2.2.2.1.time
  intro enough
  obtain ⟨_,_,_,u,_,_,rendered,parsed⟩ := file.recovery
  obtain ⟨b,tr,⟨s,init⟩,_⟩ := rendered.program
  obtain ⟨_,code,read,_,both⟩ := file.execution
  have eq : code = recoveredEntry b := by
    have got := read names
    unfold readC at got
    rw [parsed] at got
    simpa [tr names] using got.symm
  subst code
  refine ⟨_,_,tr names,?_,(both i xi cap).2.mpr enough⟩
  cases init with
  | intro block f m mem symbol found ty =>
    obtain ⟨id,member⟩ := Genv.find_funct_ptr_inversion _ _ _ _ _ found
    have same : f = .Internal (Main.functionOf [] (.Ssequence .Sskip (.Sreturn (some b)))) :=
      globdef.Gfun.inj (Prod.mk.inj (List.mem_singleton.mp member)).2
    subst f
    exact ⟨_,_,.intro block _ m mem symbol found ty⟩

/-- Even a different file and a different parser producing arbitrary
typed C cannot meet the original contract via this simplifier. -/
theorem no_replacement (file : Printer.File h) (names : SimplExpr.FreshIdentContext)
    (i : body.inputs) (xi : ExternalCalls) :
    ¬ ∃ typed code, SimplExpr.transl_program names typed = .OK code ∧
      (∃ fn m, initial_state code (.Callstate (.Internal fn) [] .Kstop m)) ∧
      ∀ s, initial_state code s → Total xi (globalenv code) s (h.Outcome i s) := by
  intro candidate
  have impossible := (optimal file names i xi (body.tests + 2)).mp candidate
  rw [original_tests file] at impossible
  contradiction

end TestPrinterLowerBound
