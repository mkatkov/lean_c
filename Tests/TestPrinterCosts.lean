import Tests.TestCostTransport
import Tests.TestPrinterBytes
import CompCert4Lean.Cfrontend.Csem

/-! Compare LeanC work, typed C execution and the two Clight programs.
Count transitions in the pinned Csem, allowing either operand to step.
The output remains experimental. No admission or exit bound changes. -/
namespace TestPrinterCosts
open LeanC LeanC.Native LeanC.Printer
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Csem
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

private abbrev ty := intType .s32
private abbrev lit (v : val) := Csyntax.expr.Eval v ty

/-- Count the operations still to reduce in the typed expression. -/
def ops : Csyntax.expr → Nat
  | .Eunop _ a _ | .Ecast a _ => ops a + 1
  | .Ebinop _ a b _ => ops a + ops b + 1
  | _ => 0

/-- The actual C operators are defined at the eventual operand values. -/
private inductive Ready (ge : genv) (m : mem) : Csyntax.expr → val → Prop
  | value (v : val) : Ready ge m (lit v) v
  | unary {op a x y} (arg : Ready ge m a x)
      (ok : Cop.sem_unary_operation op x ty m = some y) :
      Ready ge m (.Eunop op a ty) y
  | binary {op a b x y z} (left : Ready ge m a x) (right : Ready ge m b y)
      (ok : Cop.sem_binary_operation ge.genv_cenv op x ty y ty m = some z) :
      Ready ge m (.Ebinop op a b ty) z
  | cast {a x y} (arg : Ready ge m a x) (ok : Cop.sem_cast x ty ty m = some y) :
      Ready ge m (.Ecast a ty) y

variable {xi : ExternalCalls} {ge : genv} {m : mem} {v : val} {a : Csyntax.expr}

private theorem Ready.progress (r : Ready ge m a v) (xi : ExternalCalls) :
    a = lit v ∨ ∃ C x y, context .RV .RV C ∧ a = C x ∧ rred xi ge x m E0 y m := by
  induction r with
  | value => exact .inl rfl
  | unary _ ok ih =>
    right
    rcases ih with rfl | ⟨C,x,y,ctx,rfl,step⟩
    · exact ⟨_,_,_,.ctx_top _,rfl,.unop ok⟩
    exact ⟨_,x,y,.unop ctx,rfl,step⟩
  | cast _ ok ih =>
    right
    rcases ih with rfl | ⟨C,x,y,ctx,rfl,step⟩
    · exact ⟨_,_,_,.ctx_top _,rfl,.cast ok⟩
    exact ⟨_,x,y,.cast ctx,rfl,step⟩
  | binary _ _ ok l r =>
    right
    rcases l with rfl | ⟨C,x,y,ctx,rfl,step⟩
    · rcases r with rfl | ⟨C,x,y,ctx,rfl,step⟩
      · exact ⟨_,_,_,.ctx_top _,rfl,.binop ok⟩
      exact ⟨_,x,y,.binopRight ctx,rfl,step⟩
    exact ⟨_,x,y,.binopLeft ctx,rfl,step⟩

private theorem Ready.focus {k to_ C} (ctx : context k to_ C) (rv : to_ = .RV)
    (r : Ready ge m (C a) v) :
    k = .RV ∧ ∃ w, Ready ge m a w ∧ ∀ b, Ready ge m b w → ops a = ops b + 1 →
      Ready ge m (C b) v ∧ ops (C a) = ops (C b) + 1 := by
  induction ctx using context.rec (motive_2 := fun _ _ => True) generalizing v with
  | ctx_top => exact ⟨rv,_,r,fun _ h eq => ⟨h,eq⟩⟩
  | ctx_list_head | ctx_list_tail => trivial
  | unop _ ih =>
    cases r with
    | unary arg ok =>
      obtain ⟨eq,w,part,put⟩ := ih rfl arg
      refine ⟨eq,w,part,fun b h sub => ?_⟩
      obtain ⟨next,len⟩ := put b h sub
      exact ⟨.unary next ok,by simp only [ops,len]⟩
  | cast _ ih =>
    cases r with
    | cast arg ok =>
      obtain ⟨eq,w,part,put⟩ := ih rfl arg
      refine ⟨eq,w,part,fun b h sub => ?_⟩
      obtain ⟨next,len⟩ := put b h sub
      exact ⟨.cast next ok,by simp only [ops,len]⟩
  | binopLeft _ ih =>
    cases r with
    | binary left right ok =>
      obtain ⟨eq,w,part,put⟩ := ih rfl left
      refine ⟨eq,w,part,fun b h sub => ?_⟩
      obtain ⟨next,len⟩ := put b h sub
      exact ⟨.binary next right ok,by simp only [ops]; omega⟩
  | binopRight _ ih =>
    cases r with
    | binary left right ok =>
      obtain ⟨eq,w,part,put⟩ := ih rfl right
      refine ⟨eq,w,part,fun b h sub => ?_⟩
      obtain ⟨next,len⟩ := put b h sub
      exact ⟨.binary left next ok,by simp only [ops]; omega⟩
  | _ => cases r

private theorem Ready.reduce {b t m'} (r : Ready ge m a v) (step : rred xi ge a m t b m') :
    t = E0 ∧ m' = m ∧ Ready ge m b v ∧ ops a = ops b + 1 := by
  cases step <;> cases r
  case unop.unary actual _ arg ok =>
    cases arg
    cases Option.some.inj (actual.symm.trans ok)
    exact ⟨rfl,rfl,.value _,rfl⟩
  case cast.cast arg actual ok =>
    cases arg
    cases Option.some.inj (actual.symm.trans ok)
    exact ⟨rfl,rfl,.value _,rfl⟩
  case binop.binary actual _ _ left right ok =>
    cases left
    cases right
    cases Option.some.inj (actual.symm.trans ok)
    exact ⟨rfl,rfl,.value _,rfl⟩

private theorem Ready.preserved {f k e t s} (r : Ready ge m a v)
    (edge : estep xi ge (.ExprState f a k e m) t s) :
    t = E0 ∧ ∃ b, s = .ExprState f b k e m ∧ Ready ge m b v ∧ ops a = ops b + 1 := by
  cases edge with
  | step_lred _ ctx => cases (focus ctx rfl r).1
  | step_rred step ctx =>
    obtain ⟨_,w,part,put⟩ := focus ctx rfl r
    obtain ⟨rfl,rfl,next,len⟩ := part.reduce step
    exact ⟨rfl,_,rfl,put _ next len⟩
  | step_call call ctx =>
    obtain ⟨_,w,part,_⟩ := focus ctx rfl r
    cases call
    cases part
  | step_stuck ctx bad =>
    obtain ⟨rfl,w,part,_⟩ := focus ctx rfl r
    apply False.elim ∘ bad
    rcases part.progress xi with rfl | ⟨C,x,y,ctx,rfl,step⟩
    · exact .value _ _ _
    exact .rvalRed step ctx

/-- Every choice makes progress silently, retains the initial memory
and terminates after exactly n transitions at the specified state. -/
def Exact (xi : ExternalCalls) (ge : genv) (m : mem) (last : state) : Nat → state → Prop
  | 0, s => s = last ∧ ∀ t next, ¬ step xi ge s t next
  | n+1, s =>
    (match s with
     | .Callstate _ _ _ u | .State _ _ _ _ u | .ExprState _ _ _ _ u | .Returnstate _ _ u => u = m
     | .Stuckstate => False) ∧
    (∃ t next, step xi ge s t next) ∧
    ∀ t next, step xi ge s t next → t = E0 ∧ Exact xi ge m last n next

theorem Exact.execution {n s last} (all : Exact xi ge m last n s) :
    starN (step xi) ge n s E0 last := by
  induction n generalizing s with
  | zero =>
    obtain ⟨rfl,_⟩ := all
    exact .refl _
  | succ n ih =>
    obtain ⟨_,⟨t,next,edge⟩,more⟩ := all
    obtain ⟨rfl,tail⟩ := more t next edge
    exact .step _ _ _ _ _ _ _ edge (ih tail) rfl

private def mainFn (u : Csyntax.expr) : Csyntax.function :=
  ⟨ty,CompCert4Lean.Common.AST.cc_default,[],[],.Sreturn (some u)⟩

private theorem expression {a : Csyntax.expr} {z : Int} (u : Csyntax.expr) (r : Ready ge m a (represent z)) :
    Exact xi ge m (.Returnstate (represent z) .Kstop m) (ops a + 1)
      (.ExprState (mainFn u) a (.Kreturn .Kstop) empty_env m) := by
  refine ⟨rfl,?_,?_⟩
  · rcases r.progress xi with rfl | ⟨C,x,y,ctx,rfl,red⟩
    · exact ⟨_,_,.inr (.returnValue rfl rfl)⟩
    exact ⟨_,_,.inl (.step_rred red ctx)⟩
  intro t next edge
  rcases edge with red | finish
  · obtain ⟨rfl,b,rfl,still,less⟩ := r.preserved red
    rw [less]
    exact ⟨rfl,expression u still⟩
  cases finish with
  | returnValue cast free =>
    cases r
    have same : some (represent z) = _ := cast
    cases same
    cases free
    refine ⟨rfl,rfl,?_⟩
    rintro t next (bad | bad) <;> cases bad
termination_by ops a
decreasing_by omega

/-- A run starts at the public entry and ends with the result word.
All possible steps are included, in particular either binary operand
may reduce first. -/
def TypedExit (code : Csyntax.program) (z : Int) (xi : ExternalCalls) (n : Nat) :=
  (∃ s, initial_state code s) ∧ ∀ s, initial_state code s →
    ∃ m, Exact xi (globalenv code) m (.Returnstate (represent z) .Kstop m) n s

private theorem typed_exit {z : Int} {u : Csyntax.expr}
    (valid : ∀ ge m, Ready ge m u (represent z)) (xi : ExternalCalls) :
    TypedExit (typedEntry u) z xi (ops u + 3) := by
  obtain ⟨m,init⟩ : ∃ m, Genv.init_mem (Ctypes.program_of_program (typedEntry u)) = some m := by
    apply Genv.init_mem_exists
    intro id v member
    cases List.mem_singleton.mp member
  have startup : initial_state (typedEntry u) (.Callstate (.Internal (mainFn u)) [] .Kstop m) :=
    .intro (b := .xH) init rfl rfl rfl
  refine ⟨⟨_,startup⟩,?_⟩
  rintro _ ⟨mem',sym,found,_⟩
  cases Option.some.inj (init.symm.trans mem')
  have block : some CompCert4Lean.Foundation.Numbers.Rocq.Coq.xH = _ := sym
  cases block
  have fn : some (Ctypes.fundef.Internal (mainFn u)) = _ := found
  cases fn
  refine ⟨m,rfl,⟨_,_,.inr (.internalFunction (.nil _) (.nil _ _) (.nil _))⟩,?_⟩
  rintro _ _ (bad | enter)
  · cases bad
  cases enter with
  | internalFunction _ alloc bind =>
    cases alloc
    cases bind
    refine ⟨rfl,rfl,⟨_,_,.inr .returnSome⟩,?_⟩
    rintro _ _ (bad | ret)
    · cases bad
    cases ret
    exact ⟨rfl,expression u (valid _ _)⟩

open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ)
open CompCert4Lean.Lib.Integers.Int (signed)

/-- Operator count on the delivered expression, counting a slot read
as one unit when relating the count to the original I32 syntax. -/
def work : Clight.expr → Nat
  | .Etempvar .. => 1
  | .Ecast x _ | .Eunop _ x _ => work x + 1
  | .Ebinop _ x y _ => work x + work y + 1
  | _ => 0

/-- Extra operations introduced by C's spelling of signed constants. -/
def spelling : Clight.expr → Nat
  | .Econst_int w _ =>
    let z := intOfZ (signed w)
    if z = -2147483648 then 2 else if z < 0 then 1 else 0
  | .Ecast x _ => spelling x
  | .Ebinop _ x y _ => spelling x + spelling y
  | _ => 0

private theorem rendered {e u z} (h : Rendered e u z) :
    Fits z ∧ (∀ ge m, Ready ge m u (represent z)) ∧ ops u = work e + spelling e := by
  induction h with
  | @literal z fits =>
    refine ⟨fits,?_,?_⟩
    · intro ge m
      unfold typedLiteral
      split
      · subst z
        have ok := (binary_correct (x := -2147483647) (y := 1) (z := -2147483648)
          ge.genv_cenv m .minusOp .signedInt .signedInt (by decide) (by decide) rfl).2
        exact .binary (.unary (.value _) (unary_correct .signedInt 2147483647 m)) (.value _) ok
      split
      · have neg := unary_correct .signedInt (-z) m
        rw [Int.neg_neg] at neg
        exact .unary (.value _) neg
      exact .value _
    · simp only [typedLiteral,integerLiteral,spelling,work,observe_word fits]
      split <;> try rfl
      split <;> rfl
  | @add a b u v x y _ _ fits l r =>
    refine ⟨fits,fun ge m => ?_,?_⟩
    · have add : LeanC.Clight.Model.applyOp .plusOp x y = some (x+y) := by
        change LeanC.Clight.Model.checked (x+y) = some (x+y)
        rw [LeanC.Clight.Model.checked_eq]
        exact ite_eq_left (decide_eq_true fits)
      exact .binary (l.2.1 ge m) (r.2.1 ge m)
        (binary_correct ge.genv_cenv m .plusOp .signedInt .signedInt l.1 r.1 add).2
    simp only [ops,work,spelling,l.2.2,r.2.2]
    omega
  | cast _ ih =>
    refine ⟨ih.1,fun ge m => .cast (ih.2.1 ge m) rfl,?_⟩
    simp only [ops,work,spelling,ih.2.2]
    omega

/-- A single structural proof for all admitted signed I32 expression
trees. Membership ties the tally to the existing source charge. -/
theorem source_work {src : CExpr DraftCtx CInt32Type} (admitted : LeanC.Clight.I32.Admitted src)
    (size : Nat) :
    work (lower (LeanC.Clight.I32.reify src admitted)) = exprTimeFn src size := by
  obtain ⟨t,rfl⟩ := admitted
  erw [LeanC.Clight.I32.reify_exact t ⟨_,rfl⟩]
  induction t with
  | temp | literal => rfl
  | neg _ ih =>
    rw [LeanC.Clight.I32.tree,lower_neg,work,ih]
    rfl
  | add _ _ l r | sub _ _ l r | mul _ _ l r | div _ _ l r | rem _ _ l r =>
    rw [LeanC.Clight.I32.tree,lower_binary,work,l,r]
    rfl

def extra (z : Int) : Nat :=
  if z = -2147483648 then 2 else if z < 0 then 1 else 0

/-- Two minimum literals cannot be summed directly. In fact the result
sign bounds how much literal work can survive a defined addition. -/
private theorem spelling_budget {e z} (ok : Signed e z) :
    Fits z ∧ spelling e ≤ work e + extra z := by
  induction ok with
  | literal fits =>
    exact ⟨fits,by simp [spelling,integerLiteral,work,observe_word fits,extra]⟩
  | cast _ ih =>
    rw [spelling,work]
    exact ⟨ih.1,by omega⟩
  | @add a b x y _ _ fits l r =>
    rw [spelling,work]
    have bound : extra x + extra y ≤ 1 + extra (x+y) := by
      unfold extra
      unfold Fits at fits
      repeat' first | omega | split
    exact ⟨fits,by omega⟩

variable {p : CProgram.{u}} {src : CExpr DraftCtx CInt32Type}
    {body : CFunc.Body.{u} [] src} {h : p.ClosedExpressions body}

/-- The complete bytes, before and after SimplExpr. Both Clight caps
remain observable, independent of the length of the typed C execution. -/
theorem comparison (file : Printer.File h) :
    h.Implements file.delivered.val ∧ ∃ e typed code,
      file.delivered.val = entry e ∧ readTyped file.bytes = some typed ∧
      (∀ names, readC names file.bytes = some code) ∧
      (∃ s, Clight.initial_state code s) ∧ spelling e ≤ work e + 2 ∧
      ∀ i xi, TypedExit typed (h.result i) xi (work e + spelling e + 3) ∧
        ∀ cap, (Runs file.delivered.val body.context (h.result i) xi cap ↔ 2 ≤ cap) ∧
          (Runs code body.context (h.result i) xi cap ↔ 4 ≤ cap) := by
  obtain ⟨source,e,z,u,eq,valid,rel,parsed⟩ := file.recovery
  obtain ⟨_,code,read,start,both⟩ := file.execution
  obtain ⟨_,ok,count⟩ := rendered rel
  refine ⟨source,e,_,code,eq,parsed,read,start,?_,fun i xi => ⟨?_,both i xi⟩⟩
  · have bound := (spelling_budget valid).2
    have small : extra z ≤ 2 := by unfold extra; repeat' first | decide | split
    omega
  have direct := valid.direct
  rw [← eq] at direct
  obtain ⟨s,init⟩ := direct.1
  obtain ⟨xs,last,path,done,_⟩ :=
    ((direct.2 body.context xi 2).mpr (Nat.le_refl _) s init).execution
  have same := ((source.returns_iff i xi _ _).mp ⟨s,_,last,init,path,done⟩).2
  have out := typed_exit ok xi
  unfold TypedExit represent at out ⊢
  rw [same,count] at out
  exact out

variable {I : Type u} {ctx : DraftCtx} {bindings : I → I32Bindings DraftCtx} {result : I → Int}
    {ready : src.DefinedI32 ctx.forReturn bindings result}
    {signedFile : p.ClosedExpressions (.signed ready)}

/-- For source bodies constructed by DefinedI32, the time charge W
includes the return. The typed execution takes W + 2 + the extra
literal operations, hence at most 2W + 3 steps. -/
theorem signed_cost (file : Printer.File signedFile) (size : Nat) :
    let W := CFunc.returnWork src size
    let e := lower (LeanC.Clight.I32.reify src ready.admitted)
    file.delivered.val = entry e ∧ CFunc.returnCells src size = 0 ∧
    W + 2 + spelling e ≤ 2 * W + 3 ∧
    ∃ typed, readTyped file.bytes = some typed ∧
      ∀ i xi, TypedExit typed (signedFile.result i) xi (W + 2 + spelling e) := by
  intro W e
  obtain ⟨source,x,typed,code,delivered,parsed,_,_,extra,both⟩ := comparison file
  have same : e = x := by
    obtain ⟨_,init⟩ := source.entry
    rw [delivered] at init
    cases init with
    | intro _ _ _ _ _ found _ =>
      obtain ⟨id,mem⟩ := Genv.find_funct_ptr_inversion _ _ _ _ _ found
      have fn : (CFunc.Body.signed ready).closedFunction =
          Main.functionOf [] (.Sreturn (some x)) :=
        Ctypes.fundef.Internal.inj
          (CompCert4Lean.Common.AST.globdef.Gfun.inj (Prod.mk.inj (List.mem_singleton.mp mem)).2)
      exact Option.some.inj (Clight.statement.Sreturn.inj (congrArg Clight.function.fn_body fn))
  subst x
  have charge : W = work e + 1 :=
    congrArg Nat.succ (source_work ready.admitted size).symm
  refine ⟨delivered,((CFunc.Body.signed ready).constant size).2,by omega,
    typed,parsed,fun i xi => ?_⟩
  rw [show W + 2 + spelling e = work e + spelling e + 3 by omega]
  exact (both i xi).1

private theorem complete {n count s t last z ret}
    (all : Exact xi ge m (.Returnstate (.Vint ret) .Kstop m) n s)
    (path : starN (step xi) ge count s t last) (done : final_state last z) :
    count = n ∧ t = E0 ∧ z = ret := by
  induction n generalizing count s t with
  | zero =>
    obtain ⟨rfl,stopped⟩ := all
    cases path with
    | refl => cases done; exact ⟨rfl,rfl,rfl⟩
    | step _ _ _ _ _ _ _ edge => exact False.elim (stopped _ _ edge)
  | succ n ih =>
    obtain ⟨_,⟨_,_,progress⟩,every⟩ := all
    cases path with
    | refl =>
      cases done
      rcases progress with bad | bad <;> cases bad
    | step _ _ _ _ _ _ _ edge tail trace =>
      obtain ⟨rfl,more⟩ := every _ _ edge
      obtain ⟨rfl,rfl,rfl⟩ := ih more tail
      exact ⟨rfl,trace,rfl⟩

/-- Exact observable behavior, including the number of Csem steps.
Existence follows from progress, and the other direction covers every
terminating execution, including arbitrary operand interleavings. -/
theorem TypedExit.iff {code z n} (ok : TypedExit code z xi n) (count t ret) :
    (∃ s last, initial_state code s ∧ starN (step xi) (globalenv code) count s t last ∧
      final_state last ret) ↔ count = n ∧ t = E0 ∧ ret = word z := by
  constructor
  · rintro ⟨s,last,init,path,done⟩
    obtain ⟨_,all⟩ := ok.2 s init
    exact complete all path done
  rintro ⟨rfl,rfl,rfl⟩
  obtain ⟨s,init⟩ := ok.1
  obtain ⟨m,all⟩ := ok.2 s init
  exact ⟨_,_,init,all.execution,.intro _ _⟩

open TestProgram TestPrinterBytes

def mixedBody : CExpr DraftCtx CInt32Type :=
  CExpr.binop CAddOp.add
    (CExpr.lit (α := CInt32Type) (.intLit .I32 true (-1) rfl) rfl)
    (CExpr.lit (α := CInt32Type) (.intLit .I32 true 4 rfl) rfl)

theorem mixedReady : mixedBody.DefinedI32 (CExpr.constantLimits []).forReturn
    (fun _ : Unit => I32Bindings.empty) (fun _ => 3) :=
  mixedBody.constructI32 (CExpr.constantLimits []).forReturn fun _ =>
    .add (.literal (v := -1) rfl) (.literal (v := 4) rfl) rfl

def mixedProg : CProgram :=
  {demoProg with mods := [{ funcs := [mkFuncWithBody
    (CFunctionType.mk : CFunctionType .nil false CInt32Type) (.signed mixedReady)], pool := [] }]}

theorem mixedClosed : mixedProg.ClosedExpressions (.signed mixedReady) :=
  mixedProg.prepareExpressions (.signed mixedReady)

def mixed : Printer.File mixedClosed :=
  ⟨mixedClosed.deliver,_,_,rfl,.add (.literal (z := -1) (by decide))
    (.literal (z := 4) (by decide)) (by decide)⟩

theorem mixed_bytes : mixed.bytes = "int main(void) {\n  return ((-1) + (4));\n}\n".toUTF8 := rfl

/-- Same declared time and memory, same exit result. Neither source
charge determines the exact length of the Csem execution. -/
theorem equal_work (size : Nat) :
    programWorstTime demoProg size = 2 ∧ programWorstTime mixedProg size = 2 ∧
    programWorstMem demoProg size = 0 ∧ programWorstMem mixedProg size = 0 ∧
    ∃ a b, readTyped demo.bytes = some a ∧ readTyped mixed.bytes = some b ∧
      ∀ xi, TypedExit a 3 xi 4 ∧ TypedExit b 3 xi 5 ∧ ¬ TypedExit b 3 xi 4 := by
  obtain ⟨_,_,_,a,pa,left⟩ := signed_cost demo size
  obtain ⟨_,_,_,b,pb,right⟩ := signed_cost mixed size
  refine ⟨rfl,rfl,rfl,rfl,a,b,pa,pb,fun xi => ⟨left () xi,right () xi,?_⟩⟩
  intro bad
  have five : TypedExit b 3 xi 5 := right () xi
  have impossible := (five.iff 4 E0 (word 3)).mp ((bad.iff _ _ _).mpr ⟨rfl,rfl,rfl⟩)
  cases impossible.1

/-- The signed minimum contributes a negation and a subtraction. -/
theorem minimum (size : Nat) :
    programWorstTime edgeProg size = 3 ∧
    ∃ typed, readTyped edge.bytes = some typed ∧ ∀ xi, TypedExit typed (-2147483645) xi 7 := by
  obtain ⟨_,_,_,typed,parsed,all⟩ := signed_cost edge size
  exact ⟨rfl,typed,parsed,all ()⟩

/-- Both endpoints of W+2 ≤ steps ≤ 2W+3 occur at W = 1. Use the
existing admission path even at the lower signed endpoint. -/
theorem literal_steps (z : Int) (fits : Fits z) (size : Nat) :
    ∃ (p : CProgram.{0}) (a : CExpr DraftCtx CInt32Type)
      (ok : a.DefinedI32 (CExpr.constantLimits []).forReturn
        (fun _ : Unit => I32Bindings.empty) (fun _ => z))
      (closed : p.ClosedExpressions (.signed ok)) (file : Printer.File closed) (typed : Csyntax.program),
      programWorstTime p size = 1 ∧ readTyped file.bytes = some typed ∧
      ∀ xi, TypedExit typed z xi (3 + extra z) := by
  have valid : intFits .I32 true z = true := decide_eq_true fits
  let a := CExpr.lit (Γ := DraftCtx) (α := CInt32Type) (.intLit .I32 true z rfl) valid
  have ok : a.DefinedI32 (CExpr.constantLimits []).forReturn
      (fun _ : Unit => I32Bindings.empty) (fun _ => z) :=
    a.constructI32 (CExpr.constantLimits []).forReturn fun _ => .literal valid
  let p : CProgram := {demoProg with mods := [{ funcs := [mkFuncWithBody
    (CFunctionType.mk : CFunctionType .nil false CInt32Type) (.signed ok)], pool := [] }]}
  have closed : p.ClosedExpressions (.signed ok) := p.prepareExpressions (.signed ok)
  have lowered : lower (LeanC.Clight.I32.reify a ok.admitted) = integerLiteral .s32 z := by
    erw [LeanC.Clight.I32.reify_exact (.literal z valid : LeanC.Clight.I32 DraftCtx) ok.admitted]
    rfl
  have eq : closed.deliver.val = entry (lower (LeanC.Clight.I32.reify a ok.admitted)) := by
    change closed.linked = _
    unfold CProgram.ClosedExpressions.linked CProgram.ScalarRegistry.linked CProgram.ScalarRegistry.definitions
    simp only [p,programFuncs,List.ofFn_succ,List.ofFn_zero,List.map_cons,List.map_nil]
    rfl
  let file : Printer.File closed := ⟨closed.deliver,_,_,eq.trans (congrArg entry lowered),.literal fits⟩
  obtain ⟨_,_,_,typed,parsed,all⟩ := signed_cost file size
  refine ⟨p,a,ok,closed,file,typed,rfl,parsed,fun xi => ?_⟩
  have proof : TypedExit typed z xi (3 + spelling (lower (LeanC.Clight.I32.reify a ok.admitted))) := all () xi
  rw [lowered] at proof
  simpa only [spelling,integerLiteral,observe_word fits,extra] using proof

/-- A family may choose a different signed expression at each size.
The growth proof uses the work of those exact source returns. -/
theorem signed_growth {C : Type} [HasQuantRep .time C]
    {programs : Nat → CProgram.{u}} {terms : Nat → CExpr DraftCtx CInt32Type}
    {results : Nat → I → Int}
    {ok : ∀ n, (terms n).DefinedI32 ctx.forReturn bindings (results n)}
    {closed : ∀ n, (programs n).ClosedExpressions (.signed (ok n))}
    (files : ∀ n, Printer.File (closed n))
    (growth : costInClass (axis := .time) StepCost C
      ⟨fun n => CFunc.returnWork (terms n) n⟩) :
    ∃ steps : Nat → Nat, costInClass (axis := .time) StepCost C ⟨steps⟩ ∧
      ∀ n, ∃ typed, readTyped (files n).bytes = some typed ∧
        ∀ i xi, TypedExit typed ((closed n).result i) xi (steps n) := by
  let steps := fun n => CFunc.returnWork (terms n) n + 2 +
    spelling (lower (LeanC.Clight.I32.reify (terms n) (ok n).admitted))
  exact ⟨steps,TestCostTransport.transport (a := 2) (b := 3)
    (fun n => (signed_cost (files n) n).2.2.1) growth,
    fun n => (signed_cost (files n) n).2.2.2⟩

/-- For two independent executions, charging the fixed overhead only
once fails even on two copies of the same printable literal. -/
theorem repeated_minimum (size : Nat) :
    ∃ (p : CProgram.{0}) (a : CExpr DraftCtx CInt32Type)
      (body : CFunc.Body.{0} [] a) (closed : p.ClosedExpressions body)
      (file : Printer.File closed) (typed : Csyntax.program),
      programWorstTime p size = 1 ∧ readTyped file.bytes = some typed ∧
      (∀ xi, TypedExit typed (-2147483648) xi 5) ∧
      let W := programWorstTime p size
      2 * (W + W) + 3 < 5 + 5 ∧ 5 + 5 = 2 * (W + W) + (3 + 3) := by
  obtain ⟨p,_,_,_,file,typed,one,parsed,run⟩ :=
    literal_steps (-2147483648) (by decide +kernel) size
  exact ⟨p,_,_,_,file,typed,one,parsed,run,by simp [one]⟩

end TestPrinterCosts
