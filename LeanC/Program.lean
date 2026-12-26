import LeanC.Context
import LeanC.Func
import LeanC.Modules
import LeanC.Construction
import LeanC.CallUsage
import LeanC.IntegerCall

/-!
The flat function list is a positional registry. Traversal follows typed
arguments and reads the reference slot from every call. The program checks
entry, executable definitions, body and callee bounds and source requirements.
-/

namespace LeanC

structure CProgram where
  (mods : List CModule.{u})
  (main : Nat)
  (pool : List LiteralPoolEntry)
  (requiresCost : SourceRequirement := fun _ _ => True)

/-- All funcs in all modules (flat registry for call resolution). -/
def programFuncs (p : CProgram) : List CFunc :=
  p.mods.flatMap (fun m => m.funcs)

/-- A lookup has at most one result, regardless of equal function bodies. -/
def programFindFunc (p : CProgram) (slot : Nat) : Option CFunc :=
  (programFuncs p)[slot]?

theorem programFindFunc_unique {p : CProgram} {slot : Nat} {f g : CFunc}
    (a : programFindFunc p slot = some f) (b : programFindFunc p slot = some g) : f = g :=
  Option.some.inj (a.symm.trans b)

/-- Worst declared time across the whole program (N1 parametric:
pointwise `max` at input size `n`). -/
def programWorstTime (p : CProgram) : Nat → Nat :=
  fun n => (programFuncs p).foldl (fun acc f => Nat.max acc (f.declaredTime n)) 0

/-- Worst declared mem across the whole program (N1 parametric). -/
def programWorstMem (p : CProgram) : Nat → Nat :=
  fun n => (programFuncs p).foldl (fun acc f => Nat.max acc (f.declaredMem n)) 0

/-- Static pool footprint (`sum cells`, see Fix 2 `poolCells`). -/
def programPoolCells (p : CProgram) : Nat :=
  (p.pool.map (fun e => e.cells)).sum

/-- Only the function at the referenced position can discharge this obligation. -/
def callResolves (p : CProgram) (slot : Nat) (signature : Type) (dt dm : Nat → Nat) : Prop :=
  ∃ f, programFindFunc p slot = some f ∧ funcMatchesCall f signature dt dm

/-- Program resolution reconstructs the same typed reference in the
global declaration list, even if the caller also has local entries. -/
def callResolves.ref {p : CProgram} {slot : Nat} {α : Type} [IsPointedCType α]
    {dt dm : Nat → Nat} (h : callResolves p slot α dt dm) :
    CVarRef (ScopedDraft ((programFuncs p).map CFunc.signature)) α := by
  refine ⟨slot,?_⟩
  obtain ⟨f,lookup,same,_⟩ := h
  change ((programFuncs p).map CFunc.signature)[slot]? = some α
  unfold programFindFunc at lookup
  rw [List.getElem?_map,lookup,← same]
  rfl

theorem callResolves.signature_eq {p : CProgram} {slot : Nat} {α : Type}
    {dt dm : Nat → Nat} {f : CFunc} (h : callResolves p slot α dt dm)
    (found : programFindFunc p slot = some f) : f.signature = α := by
  obtain ⟨g,lookup,same,_⟩ := h
  exact (congrArg CFunc.signature (programFindFunc_unique found lookup)).trans same

/-- Collect the explicit call nodes in every stored function body. This
also visits a callee's body when it appears elsewhere in the registry. -/
def programCallsComputed (p : CProgram) : List CallSite :=
  (programFuncs p).flatMap (fun f => f.calls)

/-- P1-A3 nested obligations computed (D12 existence-only): `flatMap`
over stored `CFunc.nested` (`exprNested` traversal). -/
def programNestedComputed (p : CProgram) : List Nat :=
  (programFuncs p).flatMap (fun f => f.nested)

def ProgramCallsResolve (p : CProgram) : Prop :=
  ∀ s ∈ programCallsComputed p, callResolves p s.slot s.signature s.declaredTime s.declaredMem

def ProgramNestedResolve (p : CProgram) : Prop :=
  ∀ slot ∈ programNestedComputed p, ∃ f, programFindFunc p slot = some f

open Clight Clight.IntegerModel

namespace CExpr.ComputesScalar
variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}

/-- Every occurrence must denote its original executable body. A second
use of one slot in either operand must therefore refer to the same body. -/
def Linked (proof : ComputesScalar ctx d x e) (p : CProgram.{v}) : Prop := by
  induction proof with
  | scalar => exact True
  | call path _ _ ref _ => exact programFindFunc p ref.toNat = some path.definition
  | stored callee _ _ ref _ =>
    exact ∃ ready : callee.Prepared, programFindFunc p ref.toNat = some (.withComputed callee ready)
  | apply _ callee _ _ ref ih =>
    exact allArgs ih ∧ programFindFunc p ref.toNat = some callee.definition
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih | unary _ _ _ _ ih => exact ih
  | binary _ _ _ _ l r | floatBinary _ _ _ l r | land _ _ l r | lor _ _ l r => exact l ∧ r
  | tern _ _ _ _ g t f => exact g ∧ t ∧ f

theorem linked_of_no_calls (proof : ComputesScalar ctx d x e) {p : CProgram.{v}}
    (none : exprCalls e = []) : proof.Linked p := by
  induction proof with
  | scalar => exact True.intro
  | call | stored | apply => contradiction
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih none
  | unary op wide _ _ ih => exact ih ((unary_parts op wide _).1.symm.trans none)
  | floatBinary op _ _ l r =>
    erw [(float_parts op _ _).1,List.append_eq_nil_iff] at none
    exact ⟨l none.1,r none.2⟩
  | binary op _ _ _ l r =>
    erw [(binary_parts op _ _).1,List.append_eq_nil_iff] at none
    exact ⟨l none.1,r none.2⟩
  | tern _ _ _ _ g t f =>
    simp only [exprCalls,List.append_eq_nil_iff] at none
    exact ⟨g none.1.1,t none.1.2,f none.2⟩
  | land _ _ l r | lor _ _ l r =>
    simp only [exprCalls,List.append_eq_nil_iff] at none
    exact ⟨l none.1,r none.2⟩

theorem intSignature {k : IntKind} {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {body : CFunc.Body.{v} [] term} {n dt dm} {cost : SourceCosts}
    (path : body.Chain n dt dm (@cost)) (kind : body.decl = .integer (.fixed k)) :
    path.definition.signature =
      CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (IntegerDecl.fixed k).type := by
  rw [path.signature,kind]
  rfl

theorem Linked.resolves {proof : ComputesScalar ctx d x e} {p : CProgram.{v}}
    (ok : proof.Linked p) {s : CallSite} (called : s ∈ exprCalls e) :
    callResolves p s.slot s.signature s.declaredTime s.declaredMem := by
  induction proof with
  | scalar a => erw [a.term.no_calls] at called; contradiction
  | @call _ _ _ _ _ _ _ _ t m _ path j kind _ ref _ =>
    have eq : s = ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
        false (IntegerDecl.fixed j).type,t,m⟩ := List.mem_singleton.mp called
    subst s
    exact ⟨_,ok,intSignature path kind,path.contract.1,path.contract.2.1⟩
  | @stored _ _ _ _ _ _ j _ term callee _ _ ref _ =>
    obtain ⟨ready,found⟩ := ok
    have eq : s = ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
        false j.type,CFunc.returnWork term,exprMemFn term⟩ :=
      List.mem_singleton.mp called
    subst s
    exact ⟨_,found,rfl,rfl,rfl⟩
  | @apply _ _ _ _ _ decl ks r _ a _ _ _ _ callee _ _ ref ih =>
    rw [exprCalls,Native.IntegerCall.parameterTerms_map (decl := decl) (ks := ks) a (fun e => exprCalls e),List.mem_cons] at called
    rcases called with rfl | inner
    · exact ⟨_,ok.2,callee.contract.1,callee.contract.2.1,callee.contract.2.2.1⟩
    · obtain ⟨l,present,here⟩ := List.mem_flatten.mp inner
      obtain ⟨j,rfl⟩ := List.mem_ofFn.mp present
      exact ih j (allArgs_iff.mp ok.1 j) here
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih ok called
  | unary op wide _ _ ih => erw [(unary_parts op wide _).1] at called; exact ih ok called
  | floatBinary op _ _ l r =>
    erw [(float_parts op _ _).1,List.mem_append] at called
    exact called.elim (l ok.1) (r ok.2)
  | binary op _ _ _ l r =>
    erw [(binary_parts op _ _).1,List.mem_append] at called
    exact called.elim (l ok.1) (r ok.2)
  | tern _ _ _ _ g t f =>
    simp only [exprCalls,List.mem_append] at called
    exact called.elim (fun h => h.elim (g ok.1) (t ok.2.1)) (f ok.2.2)
  | land _ _ l r | lor _ _ l r =>
    simp only [exprCalls,List.mem_append] at called
    exact called.elim (l ok.1) (r ok.2)

/-- Reusing a checked expression in another registry requires agreement
only at the call sites actually present, including those in arguments. -/
theorem Linked.iff_on_calls {proof : ComputesScalar ctx d x e} {p q : CProgram.{v}}
    (ok : proof.Linked p) :
    proof.Linked q ↔ ∀ s ∈ exprCalls e, programFindFunc q s.slot = programFindFunc p s.slot := by
  induction proof with
  | scalar a =>
    erw [a.term.no_calls]
    exact iff_of_true True.intro (by simp)
  | call path _ _ ref _ =>
    simp [exprCalls]
    rw [ok]
    rfl
  | stored callee _ _ ref _ =>
    obtain ⟨ready,found⟩ := ok
    simp [exprCalls]
    rw [found]
    exact ⟨fun ⟨_,eq⟩ => eq,fun eq => ⟨ready,eq⟩⟩
  | @apply _ _ _ _ _ decl ks r _ a _ _ _ _ callee _ _ ref ih =>
    rw [exprCalls,Native.IntegerCall.parameterTerms_map (decl := decl) (ks := ks) a
      (fun t => exprCalls t),List.forall_mem_cons]
    constructor
    · rintro ⟨args,found⟩
      refine ⟨found.trans ok.2.symm,fun s inside => ?_⟩
      obtain ⟨l,present,here⟩ := List.mem_flatten.mp inside
      obtain ⟨j,rfl⟩ := List.mem_ofFn.mp present
      exact (ih j (allArgs_iff.mp ok.1 j)).mp (allArgs_iff.mp args j) s here
    · rintro ⟨found,args⟩
      refine ⟨allArgs_iff.mpr (fun j => (ih j (allArgs_iff.mp ok.1 j)).mpr ?_),found.trans ok.2⟩
      intro s here
      exact args s (List.mem_flatten.mpr ⟨_,List.mem_ofFn.mpr ⟨j,rfl⟩,here⟩)
  | toFloat _ _ ih | fromFloat _ _ _ ih | floatCast _ _ ih | floatNeg _ ih | floatNot _ ih
  | convert _ _ ih => exact ih ok
  | unary op wide _ _ ih => erw [(unary_parts op wide _).1]; exact ih ok
  | floatBinary op _ _ l r =>
    erw [(float_parts op _ _).1,List.forall_mem_append]
    exact and_congr (l ok.1) (r ok.2)
  | binary op _ _ _ l r =>
    erw [(binary_parts op _ _).1,List.forall_mem_append]
    exact and_congr (l ok.1) (r ok.2)
  | tern _ _ _ _ g t f =>
    simp only [exprCalls,List.forall_mem_append,and_assoc]
    exact and_congr (g ok.1) (and_congr (t ok.2.1) (f ok.2.2))
  | land _ _ l r | lor _ _ l r =>
    simp only [exprCalls,List.forall_mem_append]
    exact and_congr (l ok.1) (r ok.2)

theorem Linked.onSlots {proof : ComputesScalar ctx d x e} {p q : CProgram.{v}}
    (ok : proof.Linked p)
    (keep : ∀ {j f}, j < globals.length → programFindFunc p j = some f → programFindFunc q j = some f) :
    proof.Linked q := by
  apply ok.iff_on_calls.mpr
  intro s used
  obtain ⟨f,found,_⟩ := ok.resolves used
  have bound : s.slot < globals.length := (List.getElem?_eq_some_iff.mp (exprCalls_declared e used)).choose
  exact (keep bound found).trans found.symm

theorem Linked.mono {proof : ComputesScalar ctx d x e} {p q : CProgram.{v}}
    (ok : proof.Linked p)
    (keep : ∀ {j f}, programFindFunc p j = some f → programFindFunc q j = some f) :
    proof.Linked q :=
  ok.onSlots (fun _ found => keep found)

end CExpr.ComputesScalar

/-- A stored call returns the value of a particular checked definition.
Equal signatures and equal costs alone cannot identify that value. -/
def CFunc.Body.Chain.linkedIn {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {body : CFunc.Body.{u} [] term} {n dt dm} {cost : SourceCosts}
    (p : CProgram.{u}) (path : body.Chain (n+1) dt dm (@cost)) : Prop := by
  cases path with
  | push prior _ ref _ _ => exact programFindFunc p ref.toNat = some prior.definition

def CFunc.linkedIn (p : CProgram.{u}) : CFunc.{u} → Prop
  | .withProcedure _ proof => proof.Links (programFindFunc p)
  | @CFunc.withBinding _ _ _ _ _ proof => proof.Links (programFindFunc p)
  | @CFunc.withCall _ _ _ _ _ _ _ _ path => path.linkedIn p
  | @CFunc.withComputed _ _ _ _ _ _ proof _ => proof.Linked p
  | _ => True

theorem CFunc.linkedIn_of_no_calls {p : CProgram.{u}} {f : CFunc.{u}}
    (none : f.calls = []) : f.linkedIn p := by
  cases f with
  | withProcedure b proof =>
    change b.calls = [] at none
    rw [← proof.inventory.{u},List.map_eq_nil_iff] at none
    exact fun dep used => False.elim (List.not_mem_nil (none ▸ used))
  | withBinding b proof =>
    change b.calls = [] at none
    exact fun s used => False.elim (by change s ∈ b.calls at used; simp [none] at used)
  | withCall _ path => cases path; contradiction
  | withComputed proof _ => exact proof.linked_of_no_calls none
  | _ => trivial

theorem programLinksOfNoCalls {p : CProgram} (none : programCallsComputed p = []) :
    ∀ f ∈ programFuncs p, f.linkedIn p := by
  intro f member
  apply CFunc.linkedIn_of_no_calls
  apply List.eq_nil_iff_forall_not_mem.mpr
  intro site used
  have present : site ∈ programCallsComputed p := List.mem_flatMap.mpr ⟨f,member,used⟩
  rw [none] at present
  contradiction

/-- Every position carries a source definition. A registry used only for
cost analysis cannot become an executable program by resolving its calls. -/
structure ProgramMeetsSpec (p : CProgram) : Prop where
  layout : p.pool = p.mods.flatMap CModule.pool
  defined : ∀ f ∈ programFuncs p, f.Executable
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩
  mainExists : ∃ f, programFindFunc p p.main = some f
  allBodiesFit : ∀ f ∈ programFuncs p,
    (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧ (∀ n, f.bodyMem n ≤ f.declaredMem n)
  linked : ∀ f ∈ programFuncs p, f.linkedIn p
  callsResolve : ProgramCallsResolve p
  nestedResolve : ProgramNestedResolve p
  worstCovers : ∀ f ∈ programFuncs p, ∀ n,
    f.declaredTime n ≤ programWorstTime p n ∧ f.declaredMem n ≤ programWorstMem p n

/-- `foldl max` only grows: starting `acc` is below the fold
(N1 parametric at input size `n`). -/
theorem foldl_max_ge_acc_time (l : List CFunc) (acc n : Nat) :
    acc ≤ l.foldl (fun a g => Nat.max a (g.declaredTime n)) acc := by
  induction l generalizing acc with
  | nil => exact Nat.le_refl _
  | cons g gs ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (Nat.le_max_left _ _) (ih _)

/-- Every member is below the `foldl max` envelope (pointwise at `n`). -/
theorem mem_le_foldl_max_time {f : CFunc} {l : List CFunc} {acc n : Nat}
    (h : f ∈ l) : f.declaredTime n ≤ l.foldl (fun a g => Nat.max a (g.declaredTime n)) acc := by
  induction l generalizing acc with
  | nil => simp at h
  | cons g gs ih =>
    simp only [List.mem_cons] at h
    simp only [List.foldl_cons]
    cases h with
    | inl heq =>
      subst heq
      exact Nat.le_trans (Nat.le_max_right _ _) (foldl_max_ge_acc_time _ _ _)
    | inr hmem => exact ih hmem

theorem foldl_max_ge_acc_mem (l : List CFunc) (acc n : Nat) :
    acc ≤ l.foldl (fun a g => Nat.max a (g.declaredMem n)) acc := by
  induction l generalizing acc with
  | nil => exact Nat.le_refl _
  | cons g gs ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (Nat.le_max_left _ _) (ih _)

theorem mem_le_foldl_max_mem {f : CFunc} {l : List CFunc} {acc n : Nat}
    (h : f ∈ l) : f.declaredMem n ≤ l.foldl (fun a g => Nat.max a (g.declaredMem n)) acc := by
  induction l generalizing acc with
  | nil => simp at h
  | cons g gs ih =>
    simp only [List.mem_cons] at h
    simp only [List.foldl_cons]
    cases h with
    | inl heq =>
      subst heq
      exact Nat.le_trans (Nat.le_max_right _ _) (foldl_max_ge_acc_mem _ _ _)
    | inr hmem => exact ih hmem

/-- Worst envelope covers every func by construction (`foldl max`,
pointwise at `n`). -/
theorem programWorstCovers (p : CProgram) :
    ∀ f ∈ programFuncs p, ∀ n,
      f.declaredTime n ≤ programWorstTime p n ∧ f.declaredMem n ≤ programWorstMem p n := by
  intro f hf n
  constructor
  · show f.declaredTime n ≤ (programFuncs p).foldl _ 0
    exact mem_le_foldl_max_time hf
  · show f.declaredMem n ≤ (programFuncs p).foldl _ 0
    exact mem_le_foldl_max_mem hf

/-- Numerical screening only. Reject inconsistent footprints even on raw
programs. Full agreement of the ordered entries requires `ProgramMeetsSpec`.
The caller still supplies stack usage and the interpretation of the units. -/
def programFitsDevice (p : CProgram) (d : DeviceSpec) (n stackCells : Nat) : Bool :=
  decide (programPoolCells p = poolCells (p.mods.flatMap CModule.pool)) &&
    fitsBudget d (programWorstTime p n) (programWorstMem p n) (programPoolCells p) stackCells

theorem ProgramMeetsSpec.device_query {p : CProgram} (h : ProgramMeetsSpec p)
    (d : DeviceSpec) (n stackCells : Nat) :
    programFitsDevice p d n stackCells =
      fitsBudget d (programWorstTime p n) (programWorstMem p n)
        (poolCells (p.mods.flatMap CModule.pool)) stackCells := by
  have eq : programPoolCells p = poolCells (p.mods.flatMap CModule.pool) :=
    congrArg poolCells h.layout
  simp [programFitsDevice,eq]

theorem programFitsDevice_true {p : CProgram} {d : DeviceSpec} {n sc : Nat}
    (h : programFitsDevice p d n sc = true) :
    programWorstTime p n ≤ d.maxCycles ∧ programWorstMem p n ≤ d.sram ∧
      programPoolCells p ≤ d.flash ∧ sc ≤ d.stack := by
  simp only [programFitsDevice,Bool.and_eq_true] at h
  exact fitsBudget_true h.2

/-- Charges are derived once from the stored body. -/
theorem mkProgramMeetsSpec (p : CProgram)
    (hmain : ∃ f, programFindFunc p p.main = some f)
    (definitions : ∀ f ∈ programFuncs p, f.Executable)
    (hcalls : ProgramCallsResolve p)
    (hnested : ProgramNestedResolve p)
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts)
    (linked : ∀ f ∈ programFuncs p, f.linkedIn p := by exact programLinksOfNoCalls rfl)
    (layout : p.pool = p.mods.flatMap CModule.pool := by rfl) :
    ProgramMeetsSpec p :=
  { layout := layout, defined := definitions, cost := cost, mainExists := hmain, linked := linked,
    allBodiesFit := fun f _ => f.bodyLeDeclared, callsResolve := hcalls,
    nestedResolve := hnested, worstCovers := programWorstCovers p }

/-- This holds for any registered position, including unreachable functions. -/
theorem ProgramMeetsSpec.definition {p : CProgram} (h : ProgramMeetsSpec p)
    {slot : Nat} {f : CFunc} (found : programFindFunc p slot = some f) : f.Executable :=
  h.defined _ (List.mem_of_getElem? found)

/-- A cost-only entry rules out a program proof even if its declared costs
cover the expression and all its calls resolve. -/
theorem measured_no_program {p : CProgram} {slot : Nat}
    {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    {prototype : CFunctionType params false α} {body : CExpr Γ α} {dt dm hle}
    (found : programFindFunc p slot = some (measureFunc prototype body dt dm hle)) :
    ¬ ProgramMeetsSpec p := by
  intro h
  cases h.definition found

/-- Both source bounds cover each registered body. -/
theorem ProgramMeetsSpec.usage {p : CProgram} (h : ProgramMeetsSpec p)
    {f : CFunc} (member : f ∈ programFuncs p) (n : Nat) :
    (f.usage n).Fits (programWorstTime p n) (programWorstMem p n) :=
  (f.usage_fits n).relax (h.worstCovers f member n).1 (h.worstCovers f member n).2

/-- Resolution gives a unique registry entry for every
represented call, with the original slot type and both resource obligations. -/
theorem ProgramCallsResolve.call_binding {p : CProgram} (valid : ProgramCallsResolve p)
    {caller : CFunc} (member : caller ∈ programFuncs p) {site : CallSite}
    (used : site ∈ caller.calls) :
    ∃ f, programFindFunc p site.slot = some f ∧
      funcMatchesCall f site.signature site.declaredTime site.declaredMem ∧
      ∀ g, programFindFunc p site.slot = some g → g = f := by
  obtain ⟨f,found,agrees⟩ := valid site
    (List.mem_flatMap.mpr ⟨caller,member,used⟩)
  exact ⟨f,found,agrees,fun _ lookup => programFindFunc_unique lookup found⟩

/-- Two calls at the same position must carry the same prototype and
declared bounds, even when they occur in different bodies or arguments. -/
theorem ProgramCallsResolve.same_slot {p : CProgram} (valid : ProgramCallsResolve p)
    {a b : CallSite} (ha : a ∈ programCallsComputed p) (hb : b ∈ programCallsComputed p)
    (same : a.slot = b.slot) : a = b := by
  obtain ⟨f,fa,sa,ta,ma⟩ := valid a ha
  obtain ⟨g,gb,sb,tb,mb⟩ := valid b hb
  rw [same] at fa
  obtain rfl := programFindFunc_unique fa gb
  cases a
  cases b
  congr 1
  · exact sa.symm.trans sb
  · exact ta.symm.trans tb
  · exact ma.symm.trans mb

theorem ProgramMeetsSpec.call_binding {p : CProgram} (valid : ProgramMeetsSpec p)
    {caller : CFunc} (member : caller ∈ programFuncs p) {site : CallSite}
    (used : site ∈ caller.calls) :
    ∃ f, programFindFunc p site.slot = some f ∧
      funcMatchesCall f site.signature site.declaredTime site.declaredMem ∧
      ∀ g, programFindFunc p site.slot = some g → g = f :=
  valid.callsResolve.call_binding member used

theorem ProgramMeetsSpec.same_slot {p : CProgram} (valid : ProgramMeetsSpec p)
    {a b : CallSite} (ha : a ∈ programCallsComputed p) (hb : b ∈ programCallsComputed p)
    (same : a.slot = b.slot) : a = b :=
  valid.callsResolve.same_slot ha hb same

/-- A nonempty parameter scope needs an actual function construction
whose bindings are the declared parameters. The equality fixes the
prototype, source expression, input family and result together. -/
def CFunc.ParameterBody (f : CFunc.{u}) : Prop :=
  ∃ (ks : List IntKind) (I : Type u) (vs : I → Native.IntegerCall.ParamValues ks)
    (d : ScalarDecl) (out : I → d.Value) (limits : ScopedDraft (Native.IntegerCall.parameterTypes ks))
    (b : Native.IntegerCall.ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn),
    f = Native.IntegerCall.scalarDefinition b ready

/-- Scalar returns with no data globals. Closed bodies can also use
conditional control. A nonempty frame requires the parameter proof. -/
def CFunc.ReturnsScalar : CFunc.{u} → Prop
  | @CFunc.withBinding _ _ _ _ _ (.scalar ..) | .withParameters _ _ | @CFunc.withCall _ _ _ _ _ _ _ _ _ | @CFunc.withComputed _ _ _ _ _ _ _ _ => True
  | f@(@CFunc.withBody _ _ (_ :: _) _ _ _ _) => f.ParameterBody
  | f => f.ClosedExpression

theorem CFunc.ClosedExpression.scalar {f : CFunc} (h : f.ClosedExpression) :
    f.ReturnsScalar := by
  cases f with
  | @withBody _ _ ts _ _ _ _ =>
    change ts = [] at h
    subst ts
    rfl
  | _ => contradiction

open Native.IntegerCall in
theorem CFunc.scalarParameters {I : Type u} {ks} {vs : I → ParamValues ks}
    {d : ScalarDecl} {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}
    (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn) :
    (scalarDefinition b ready).ReturnsScalar := by
  cases ks with
  | nil => rfl
  | cons k ks => exact ⟨_,_,vs,d,out,limits,b,ready,rfl⟩

/-- A certified registry can provide prices for another caller, even if
some of its functions call other registered functions. -/
def ProgramMeetsSpec.prices {p : CProgram} (h : ProgramMeetsSpec p)
    {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat) : SourceCharges R :=
  {base with invoke := fun scope site =>
    match found : programFindFunc p site.slot with
    | some f => f.price (h.definition found) size base
    | none => base.invoke scope site}

theorem ProgramMeetsSpec.lookupPrice {p : CProgram.{u}} (h : ProgramMeetsSpec p)
    {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat)
    {f : CFunc.{u}} {slot : Nat} (found : programFindFunc p slot = some f) (ok : f.Executable)
    (scope : List Type) :
    (h.prices base size).invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ = f.price ok size base := by
  unfold prices
  dsimp only
  split
  · next eq => cases programFindFunc_unique found eq; rfl
  · next eq => rw [found] at eq; contradiction

/-- A call-free definition has the same activation charge before and
after the registry supplies the prices of other functions. This includes
the model's cost for returning with its entire parameter frame. -/
theorem ProgramMeetsSpec.bodyPrice {p : CProgram.{u}} (h : ProgramMeetsSpec p)
    {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat)
    {ts} {ps : CVarScope ts} {α : Type} [IsCType α] {term : CExpr (ScopedDraft ts) α}
    {proto : CFunctionType ps false α} {body : CFunc.Body.{u} ts term} {slot : Nat}
    (found : programFindFunc p slot = some (mkFuncWithBody proto body))
    (none : exprCalls term = []) (scope : List Type) :
    let f := mkFuncWithBody proto body
    (h.prices base size).invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ =
      f.price .defined size (h.prices base size) := by
  intro f
  rw [h.lookupPrice base size found .defined]
  exact congrArg (fun x => CResource.seqCombine x (base.returning ts.length))
    (term.resource_no_calls base (h.prices base size).invoke none).symm

open Native.IntegerCall in
/-- Registry pricing discharges coverage of the callee for every added
model. The caller still has to meet the new bound on the whole invocation. -/
theorem ProgramMeetsSpec.scalarAccounted {p : CProgram.{u}} (h : ProgramMeetsSpec p)
    {I : Type u} {ks} {vs : I → ParamValues ks} {d : ScalarDecl}
    {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}
    (b : ScalarBodyFor ks d vs out) (ready : b.Prepared limits.forReturn)
    {slot : Nat} (found : programFindFunc p slot = some (scalarDefinition b ready))
    {scope} (ctx : ScopedDraft scope)
    {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat) (law : SourceLaw R) (limit : R) :
    let f := scalarDefinition b ready
    f.Accounted (ctx.limiting (h.prices base size) law limit) slot ↔ f.Accounted ctx slot := by
  intro f
  refine ⟨fun paid n => (paid n).1,fun old n => ⟨old n,?_⟩⟩
  have eq := h.bodyPrice base size (proto := (CFunctionType.mk : CFunctionType (parameters ks) false d.type))
    (body := .scalar ready) found b.term.no_calls scope
  exact eq.symm ▸ law.refl _

namespace CExpr.ComputesScalar
variable {globals : List Type} {ctx : ScopedDraft globals} {I : Type v} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}
    {p : CProgram.{v}}

/-- The expression cost obtained by following the actual bodies agrees
with the original CExpr traversal using the linked registry prices. -/
theorem charges_eq (proof : ComputesScalar ctx d x e) (spec : ProgramMeetsSpec p)
    (linked : proof.Linked p) {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat) :
    proof.charges base = e.operationCharges none (spec.prices base size) := by
  induction proof with
  | scalar a =>
    exact (a.term.expr.resource_no_calls base (spec.prices base size).invoke a.term.no_calls).symm
  | @call scope _ _ _ _ _ _ _ t m cost path j kind _ ref _ =>
    have eq := spec.lookupPrice base size (f := path.definition) (slot := ref.toNat) linked path.executable scope
    rw [intSignature path kind,path.contract.1,path.contract.2.1,
      CFunc.price_exact _ path.executable size base path.contract.2.2.1] at eq
    exact congrArg (fun x => CResource.seqCombine x base.dispatch) eq.symm
  | @stored scope _ _ _ _ _ _ _ _ callee _ _ ref _ =>
    obtain ⟨ready,found⟩ := linked
    have eq := spec.lookupPrice base size (f := .withComputed callee ready) (slot := ref.toNat)
      found .computed scope
    exact congrArg (fun x => CResource.seqCombine x base.dispatch) eq.symm
  | @apply scope _ _ _ _ decl ks r _ a _ _ _ args callee _ _ ref ih =>
    have price := spec.lookupPrice base size (f := callee.definition)
      (slot := ref.toNat) linked.2 callee.executable scope
    rw [callee.contract.1,callee.contract.2.1,callee.contract.2.2.1,
      CFunc.price_exact _ callee.executable size base callee.contract.2.2.2] at price
    have left : (List.ofFn fun j => (args j).charges base) =
        (List.ofFn fun j => (a j).operationCharges none (spec.prices base size)) :=
      congrArg List.ofFn (funext fun j => ih j (allArgs_iff.mp linked.1 j))
    have right := congrArg (fun c => CResource.seqCombine c base.dispatch) price.symm
    rw [charges,left,← Native.IntegerCall.parameterTerms_map (decl := decl) (ks := ks) a
      (fun e => e.operationCharges none (spec.prices base size))]
    exact congrArg (fun c => List.foldr CResource.seqCombine c _) right
  | @toFloat _ _ _ k _ a dst _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.cast a (FloatTerm.castWitness k dst)))) (ih linked)
  | @fromFloat _ _ _ fmt _ a dst _ _ _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.cast a (.floatToInteger fmt dst.size dst.signed)))) (ih linked)
  | @floatCast _ _ _ fmt _ a dst _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.cast a (.floatFormat fmt dst)))) (ih linked)
  | @floatNeg _ _ _ fmt _ a _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.unop (In := CFloatType fmt.size) (Out := CFloatType fmt.size) CNegOp.neg a))) (ih linked)
  | @floatNot _ _ _ fmt _ a _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.unop (In := CFloatType fmt.size) (Out := CIntType .I32 true) CNotOp.not a))) (ih linked)
  | @convert _ _ _ _ _ a dst _ ih =>
    exact congrArg (fun x => CResource.seqCombine x
      (localCharge base (.cast a (.integer dst.size dst.signed)))) (ih linked)
  | @unary _ _ _ _ _ _ a op wide _ _ ih =>
    refine Eq.trans (congrArg (fun x => CResource.seqCombine x
      (localCharge base (IntegerTerm.unaryExpr op _ wide a))) (ih linked)) ?_
    exact ((unary_parts op wide a).2.2.2 base (spec.prices base size).invoke).symm
  | @floatBinary _ _ _ _ _ _ _ a b op _ _ l r =>
    refine Eq.trans (congrArg (fun x => CResource.seqCombine x (localCharge base (op.source a b)))
      (congr (congrArg CResource.seqCombine (l linked.1)) (r linked.2))) ?_
    exact ((float_parts op a b).2.2 base (spec.prices base size).invoke).symm
  | @binary _ _ _ _ _ _ _ _ _ a b op _ _ _ l r =>
    refine Eq.trans (congrArg (fun x => CResource.seqCombine x (localCharge base (op.source a b)))
      (congr (congrArg CResource.seqCombine (l linked.1)) (r linked.2))) ?_
    exact ((binary_parts op a b).2.2 base (spec.prices base size).invoke).symm
  | tern _ _ _ _ g t f =>
    rw [charges,g linked.1,t linked.2.1,f linked.2.2]
    rfl
  | land _ _ l r | lor _ _ l r =>
    rw [charges,l linked.1,r linked.2]
    rfl

/-- Obtain the typed slot and all contractual costs from a registered
definition. Only source obligations can be required of a client. -/
def invokeAt {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {body : CFunc.Body.{v} [] term} {n dt dm} {cost : SourceCosts}
    (path : body.Chain n dt dm (@cost)) (p : CProgram.{v})
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature))
    (slot : Nat) (k : IntKind) (input : I → body.inputs)
    (found : programFindFunc p slot = some path.definition := by rfl)
    (kind : body.decl = .integer (.fixed k) := by rfl)
    (accounted : ctx.coversCall ((programFuncs p).map CFunc.signature)
      ⟨slot,CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (IntegerDecl.fixed k).type,dt,dm⟩ cost :=
      by exact sourceCosts) :=
  let binding : callResolves p slot
      (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (IntegerDecl.fixed k).type) dt dm :=
    ⟨_,found,intSignature path kind,path.contract.1,path.contract.2.1⟩
  ComputesScalar.call (ctx := ctx) path kind input binding.ref accounted

open FloatModel in
/-- The result is inferred from the float observation. The domain must
exclude undefined conversions before this operand can be constructed. -/
def toInteger {fmt : BinaryFloatFormat} {y : I → FloatObservation} {a} (dst : IntKind)
    (arg : ComputesScalar ctx (.floating fmt) y a)
    (defined : ∀ i, (floatToInt fmt dst (y i)).isSome := by intro; decide) :=
  fromFloat dst arg (z := fun i => (floatToInt fmt dst (y i)).get (defined i))
    (fun i => (Option.some_get (defined i)).symm)

open FloatModel in
/-- A proof at the destination width also fixes the mathematical result
without relying on any narrowing in the target's conversion register. -/
def toIntegerExact {fmt : BinaryFloatFormat} {y : I → FloatObservation} {a} (dst : IntKind)
    (arg : ComputesScalar ctx (.floating fmt) y a) (z : I → Int)
    (truncated : ∀ i, truncateFloat fmt (y i) = some (z i)) (fits : ∀ i, InRange dst (z i)) :=
  fromFloat dst arg (z := z) (fun i => floatToInt_exact (truncated i) (fits i))

/-- Extract the result function fixed by the source derivation. -/
abbrev result (_proof : ComputesScalar ctx d x e) := x

open Native.IntegerCall

/-- A position in a prototype determines the type of its argument. The
source derivation supplies both the computation and its in-range value. -/
abbrev Actual (caller : ScopedDraft globals) (I : Type v) (j : IntKind) :=
  Σ x : I → {z : Int // InRange j z}, Σ a : CExpr (ScopedDraft globals) (IntegerDecl.fixed j).type,
    ComputesInt caller j (fun i => (x i).val) a

def asArgument {k : IntKind} {x : I → Int} {e} (j : IntKind) (a : ComputesInt ctx k x e) : Actual ctx I j :=
  ⟨fun i => ⟨convertInt j (x i),convert_range j (x i)⟩,_,.convert j a⟩

def operands {ks : List IntKind} (args : (j : Fin ks.length) → Actual ctx I (ks.get j))
    (i : I) : ParamValues ks := fun j => (args j).1 i

/-- A computed operand at its declared parameter type. Any required
conversion is itself a source operation and contributes its own charge. -/
abbrev ScalarActual (caller : ScopedDraft globals) (I : Type v) (j : ScalarDecl) :=
  Σ x : I → j.Value, Σ a : CExpr (ScopedDraft globals) j.type, ComputesScalar caller j x a

def argument (a : ComputesScalar ctx d x e) : ScalarActual ctx I d := ⟨x,e,a⟩

def scalarOperands {ds : List ScalarDecl} (args : (j : Fin ds.length) → ScalarActual ctx I (ds.get j))
    (i : I) : ScalarDecl.Arguments ds := fun j => (ds.get j).asInput ((args j).1 i)

/-- The callee's own prototype indexes the computations. Their stored
values must belong to the very input family used to prepare the body. -/
def applyParametersAt {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {J : Type v} {ds : List ScalarDecl} {r : ScalarDecl} {vs : J → ScalarDecl.Arguments ds}
    {y : J → r.Value} {limits : ScopedDraft (ds.map ScalarDecl.type)}
    (slot : Nat) (b : ScalarDecl.Body ds r vs y) (ready : b.Prepared limits.forReturn)
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))
    (input : I → J) (actual : ∀ i, vs (input i) = scalarOperands (ds := ds) args i := by intro; rfl)
    (found : programFindFunc p slot = some (.withParameters b ready) := by rfl) :=
  let binding : callResolves p slot (CFunctionType (ScalarDecl.parameters ds) false r.type)
      (CFunc.returnWork b.term.expr) (CFunc.returnCells b.term.expr) := ⟨_,found,rfl,rfl,rfl⟩
  ComputesScalar.apply (decl := id) (ks := ds) (xs := fun i j => (args j).1 i)
    (a := fun j => (args j).2.1) (fun j => (args j).2.2) (.scalar b ready) input actual binding.ref

/-- On the full parameter domain, the operand tuple itself is the input. -/
def applyTupleAt {p : CProgram.{0}} {I : Type} {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {ds : List ScalarDecl} {r : ScalarDecl} {y : ScalarDecl.Arguments ds → r.Value}
    {limits : ScopedDraft (ds.map ScalarDecl.type)}
    (slot : Nat) (b : ScalarDecl.Body ds r id y) (ready : b.Prepared limits.forReturn)
    (args : (j : Fin ds.length) → ScalarActual caller I (ds.get j))
    (found : programFindFunc p slot = some (.withParameters b ready) := by rfl) :=
  applyParametersAt (p := p) slot b ready args (scalarOperands (ds := ds) args) (fun _ => rfl) found

/-- The caller supplies the operands in prototype order. The input of the
stored proof must give the same values, including each conversion. -/
def applyArgsAt {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {J : Type v} {ks : List IntKind} {r : ScalarDecl} {vs : J → ParamValues ks} {y : J → r.Value}
    {limits : ScopedDraft (parameterTypes ks)}
    (slot : Nat) (b : ScalarBodyFor ks r vs y) (ready : b.Prepared limits.forReturn)
    (args : (j : Fin ks.length) → Actual caller I (ks.get j))
    (input : I → J) (actual : ∀ i, vs (input i) = operands args i := by intro; rfl)
    (found : programFindFunc p slot = some (scalarDefinition b ready) := by rfl) :=
  let binding : callResolves p slot (CFunctionType (parameters ks) false r.type)
      (CFunc.returnWork b.term.expr) (CFunc.returnCells b.term.expr) := ⟨_,found,rfl,rfl,rfl⟩
  ComputesScalar.apply (decl := fixedDecl) (ks := ks) (xs := fun i j => (operands args i j).val)
    (a := fun j => (args j).2.1) (fun j => (args j).2.2) (.integer b ready) input
    (fun i => (actual i).trans (funext fun j => Subtype.ext
      (convert_preserves (operands args i j).property).symm)) binding.ref

/-- The one-argument convenience form uses the same derivation. -/
def applyAt {src : IntKind} {caller : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {J : Type v} {j : IntKind} {r : ScalarDecl} {x : I → Int} {a} {vs : J → ParamValues [j]} {y : J → r.Value}
    {limits : ScopedDraft (parameterTypes [j])}
    (arg : ComputesInt caller src x a)
    (slot : Nat) (b : ScalarBodyFor [j] r vs y) (ready : b.Prepared limits.forReturn)
    (input : I → J) (actual : ∀ i, vs (input i) = singleton j (x i) := by intro; rfl)
    (found : programFindFunc p slot = some (scalarDefinition b ready) := by rfl) :=
  let binding : callResolves p slot (CFunctionType (parameters [j]) false r.type)
      (CFunc.returnWork b.term.expr) (CFunc.returnCells b.term.expr) := ⟨_,found,rfl,rfl,rfl⟩
  ComputesScalar.apply (decl := fixedDecl) (ks := [j]) (xs := fun i t => (singleton j (x i) t).val) (a := fun i => match i with
    | ⟨0,_⟩ => .cast a (.integer j.size j.signed))
    (fun i => match i with | ⟨0,_⟩ => .convert j arg) (.integer b ready) input
    (fun i => (actual i).trans (funext fun t => Subtype.ext
      (convert_preserves (singleton j (x i) t).property).symm)) binding.ref

/-- The next caller gets its result, work, storage and typed reference from
the admitted return at this position. The callee retains its own scope. -/
def Prepared.invoke {proof : ComputesScalar ctx d x e} (ready : proof.Prepared)
    (p : CProgram.{v}) (caller : ScopedDraft ((programFuncs p).map CFunc.signature))
    (slot : Nat) {A : Type v} (input : A → I)
    (found : programFindFunc p slot = some (.withComputed proof ready) := by rfl) :=
  let binding : callResolves p slot
      (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false d.type)
      (CFunc.returnWork e) (exprMemFn e) := ⟨_,found,rfl,rfl,rfl⟩
  stored (ctx := caller) proof ready.resources input binding.ref

/-- Select the admission already present in the registry. -/
theorem registered {proof : ComputesScalar ctx d x e} {ready : proof.Prepared}
    {slot : Nat} (found : programFindFunc p slot = some (.withComputed proof ready)) :
    ∃ admitted : proof.Prepared, programFindFunc p slot = some (.withComputed proof admitted) :=
  ⟨ready,found⟩

theorem Prepared.invoke_linked {proof : ComputesScalar ctx d x e} (ready : proof.Prepared)
    (p : CProgram.{v}) (caller : ScopedDraft ((programFuncs p).map CFunc.signature))
    (slot : Nat) {A : Type v} (input : A → I)
    (found : programFindFunc p slot = some (.withComputed proof ready)) :
    (ready.invoke p caller slot input found).Linked p := registered found

theorem Prepared.invoke_accounted_iff {proof : ComputesScalar ctx d x e} (ready : proof.Prepared)
    (p : CProgram.{v}) (caller : ScopedDraft ((programFuncs p).map CFunc.signature))
    (slot : Nat) {A : Type v} (input : A → I)
    (found : programFindFunc p slot = some (.withComputed proof ready)) :
    (ready.invoke p caller slot input found).Accounted ↔
      (CFunc.withComputed proof ready).Accounted caller slot :=
  ⟨fun h => (fun _ => h.2),fun h => ⟨ready.accounted,h 0⟩⟩

end CExpr.ComputesScalar

namespace CFunc.Body.Chain
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    {n : Nat} {dt dm : Nat → Nat} {cost : SourceCosts}
    {p : CProgram.{u}} {slot : Nat}

theorem binding (path : body.Chain n dt dm (@cost))
    (found : programFindFunc p slot = some path.definition) :
    callResolves p slot (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type)
      dt dm :=
  ⟨_,found,path.signature,path.contract.1,path.contract.2.1⟩

/-- Build the next return by lookup. No client parameters for any prices
or for the signature of the target. -/
def call (path : body.Chain n dt dm (@cost)) (p : CProgram.{u})
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature)) (slot : Nat)
    (found : programFindFunc p slot = some path.definition := by rfl)
    (resources : CExpr.ResourceProof (ctx.forActivation 0)
      (body.callAt (path.binding found).ref dt dm) := by exact sourceResources)
    (accounted : ctx.coversCall ((programFuncs p).map CFunc.signature)
      ⟨slot,CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false α,dt,dm⟩ cost :=
      by exact sourceCosts) :=
  path.push ctx (path.binding found).ref resources accounted

/-- Depth is fixed by the constructed program. Varying the size input
does not change the number of direct returns in this family. -/
theorem constant (path : body.Chain n dt dm (@cost)) :
    SourceRequirement.time TimeComplexity_O1 ⟨path.definition.declaredTime⟩ ⟨path.definition.declaredMem⟩ ∧
    SourceRequirement.memory MemoryComplexity_O1 ⟨path.definition.declaredTime⟩ ⟨path.definition.declaredMem⟩ := by
  constructor
  · apply constant_work
    intro size
    change path.definition.declaredTime size ≤ path.definition.declaredTime 0
    rw [(path.costs size).1,(path.costs 0).1]
    exact Nat.le_of_eq (congrArg (· + 2*n) (body.constant size).1)
  · apply constant_cells
    intro size
    change path.definition.declaredMem size ≤ path.definition.declaredMem 0
    rw [(path.costs size).2,(path.costs 0).2]
    exact Nat.le_of_eq ((body.constant size).2.trans (body.constant 0).2.symm)

end CFunc.Body.Chain

namespace CProgram
open Clight

/-- The registry form shared by pure expressions and stored calls.
A separate entry proof must identify a signed result before startup. -/
structure FunctionRegistry (p : CProgram.{u}) (supported : CFunc.{u} → Prop) : Prop where
  spec : ProgramMeetsSpec p
  bodies : ∀ f ∈ programFuncs p, supported f
  pool : p.pool = []
  modules : ∀ m ∈ p.mods, m.pool = []

abbrev ScalarRegistry (p : CProgram.{u}) := p.FunctionRegistry CFunc.ReturnsScalar

/-- Independent functions and direct calls with no global data. The
scalar fragment remains the admissible domain for scalar-only exports. -/
def LibraryBody : CFunc.{u} → Prop
  | .withWriter _ | .withProcedure .. | .withTraversal .. | @CFunc.withBinding _ _ _ _ _ _ => True
  | f => f.ReturnsScalar

abbrev LibraryRegistry (p : CProgram.{u}) := p.FunctionRegistry LibraryBody

def addEntry (p : CProgram.{u}) (f : CFunc.{u}) : CProgram.{u} :=
  { p with mods := p.mods ++ [⟨[f],[]⟩], main := (programFuncs p).length }

/-- Add a definition without changing the program entry. -/
def addFunction (p : CProgram.{u}) (f : CFunc.{u}) : CProgram.{u} :=
  {p.addEntry f with main := p.main}

namespace ScalarRegistry
variable {p : CProgram.{u}} {f : CFunc.{u}}

theorem extended (p : CProgram.{u}) (f : CFunc.{u}) :
    programFuncs (p.addEntry f) = programFuncs p ++ [f] := by
  simp [programFuncs,addEntry]

theorem preserved (f : CFunc.{u}) {j : Nat} {g : CFunc.{u}}
    (found : programFindFunc p j = some g) :
    programFindFunc (p.addEntry f) j = some g := by
  unfold programFindFunc at *
  rw [extended,List.getElem?_append_left (List.getElem?_eq_some_iff.mp found).choose]
  exact found

theorem installed (p : CProgram.{u}) (f : CFunc.{u}) :
    programFindFunc (p.addEntry f) (p.addEntry f).main = some f := by
  unfold programFindFunc
  rw [extended]
  change (programFuncs p ++ _)[(programFuncs p).length]? = _
  rw [List.getElem?_append_right (Nat.le_refl _),Nat.sub_self]
  rfl

private theorem linked_mono {q : CProgram.{u}} {g : CFunc.{u}} (link : g.linkedIn p)
    (keep : ∀ {j f}, programFindFunc p j = some f → programFindFunc q j = some f) :
    g.linkedIn q := by
  cases g with
  | withProcedure _ _ | withBinding _ _ => exact fun s used => keep (link s used)
  | withCall _ path => cases path; exact keep link
  | withComputed proof _ =>
    exact CExpr.ComputesScalar.Linked.mono (proof := proof) (p := p) (q := q) link keep
  | _ => trivial

private theorem keepLink (f : CFunc.{u}) {g : CFunc.{u}} (link : g.linkedIn p) :
    g.linkedIn (p.addEntry f) :=
  linked_mono link (preserved f)

theorem append_cost (p : CProgram.{u}) (f : CFunc.{u}) :
    p.requiresCost ⟨programWorstTime (p.addEntry f)⟩ ⟨programWorstMem (p.addEntry f)⟩ ↔
      p.requiresCost ⟨fun n => max (programWorstTime p n) (f.declaredTime n)⟩
        ⟨fun n => max (programWorstMem p n) (f.declaredMem n)⟩ := by
  unfold programWorstTime programWorstMem
  simp only [extended,List.foldl_append,List.foldl_cons,List.foldl_nil]

private theorem extendSpec (h : ProgramMeetsSpec p) (f : CFunc.{u})
    (implemented : f.Executable) (link : f.linkedIn p)
    (resolve : ∀ site ∈ f.calls, callResolves p site.slot site.signature site.declaredTime site.declaredMem)
    (included : ∀ slot ∈ f.nested, ∃ site ∈ f.calls, site.slot = slot)
    (fits : p.requiresCost ⟨programWorstTime (p.addEntry f)⟩ ⟨programWorstMem (p.addEntry f)⟩) :
    ProgramMeetsSpec (p.addEntry f) := by
  have members : ∀ g ∈ programFuncs (p.addEntry f),
      g ∈ programFuncs p ∨ g = f := by
    intro g member
    rwa [extended,List.mem_append,List.mem_singleton] at member
  refine mkProgramMeetsSpec _ ⟨_,installed _ _⟩ ?_ ?_ ?_ fits ?_
    (by simp [addEntry,h.layout])
  · intro g member
    rcases members g member with old | rfl
    · exact h.defined g old
    · exact implemented
  · intro site used
    obtain ⟨g,member,call⟩ := List.mem_flatMap.mp used
    rcases members g member with old | rfl
    · obtain ⟨_,found,matchSite,_⟩ := h.call_binding old call
      exact ⟨_,preserved _ found,matchSite⟩
    · obtain ⟨_,found,matchSite⟩ := resolve site call
      exact ⟨_,preserved _ found,matchSite⟩
  · intro slot used
    obtain ⟨g,member,nested⟩ := List.mem_flatMap.mp used
    rcases members g member with old | rfl
    · obtain ⟨_,found⟩ := h.nestedResolve slot (List.mem_flatMap.mpr ⟨g,old,nested⟩)
      exact ⟨_,preserved _ found⟩
    · obtain ⟨site,call,rfl⟩ := included slot nested
      obtain ⟨_,found,_⟩ := resolve site call
      exact ⟨_,preserved _ found⟩
  · intro g member
    rcases members g member with old | rfl
    · exact keepLink _ (h.linked _ old)
    · exact keepLink _ link

theorem _root_.LeanC.CProgram.FunctionRegistry.appendDefinition
    {supported : CFunc.{u} → Prop} (h : p.FunctionRegistry supported) (f : CFunc.{u})
    (implemented : f.Executable) (supportedBody : supported f) (link : f.linkedIn p)
    (resolve : ∀ site ∈ f.calls, callResolves p site.slot site.signature site.declaredTime site.declaredMem)
    (included : ∀ slot ∈ f.nested, ∃ site ∈ f.calls, site.slot = slot)
    (fits : p.requiresCost ⟨programWorstTime (p.addEntry f)⟩ ⟨programWorstMem (p.addEntry f)⟩) :
    (p.addEntry f).FunctionRegistry supported := by
  refine ⟨extendSpec h.spec f implemented link resolve included fits,?_,h.pool,?_⟩
  · intro g member
    rw [extended,List.mem_append,List.mem_singleton] at member
    rcases member with old | rfl
    · exact h.bodies g old
    · exact supportedBody
  · intro m member
    rcases List.mem_append.mp member with old | new
    · exact h.modules _ old
    · cases List.mem_singleton.mp new; rfl

private theorem preserveEntry (h : ProgramMeetsSpec p)
    (ext : ProgramMeetsSpec (p.addEntry f)) : ProgramMeetsSpec (p.addFunction f) := by
  obtain ⟨entry,found⟩ := h.mainExists
  refine mkProgramMeetsSpec _ ⟨entry,preserved f found⟩ ext.defined ext.callsResolve
    ext.nestedResolve ext.cost ?_ ext.layout
  intro g member
  exact linked_mono (p := p.addEntry f) (ext.linked g member) (fun lookup => lookup)

end ScalarRegistry

/-- Install any admitted procedure using the same registry extension
as other functions. All import checks concern the exact source operands. -/
theorem LibraryRegistry.appendProcedure {p : CProgram.{u}} (h : p.LibraryRegistry)
    {b : Procedure} (proof : b.Prepared) (link : proof.Links (programFindFunc p))
    (fits : p.requiresCost ⟨programWorstTime (p.addEntry (.withProcedure b proof))⟩
      ⟨programWorstMem (p.addEntry (.withProcedure b proof))⟩) :
    (p.addEntry (.withProcedure b proof)).LibraryRegistry := by
  refine FunctionRegistry.appendDefinition h _ .procedure trivial link ?_ ?_ fits
  · intro s used
    change s ∈ b.calls at used
    rw [← proof.inventory.{u}] at used
    obtain ⟨dep,member,rfl⟩ := List.mem_map.mp used
    refine ⟨_,link dep member,?_⟩
    have same := proof.declared member
    exact ⟨(congrArg CallSite.signature same).symm,
      (congrArg CallSite.declaredTime same).symm,(congrArg CallSite.declaredMem same).symm⟩
  · intro j nested
    cases proof with
    | transfer op _ => cases op <;> exact False.elim (List.not_mem_nil nested)
    | threaded d =>
      cases d with
      | record => exact False.elim (List.not_mem_nil nested)
      | @compose a b _ _ _ p _ _ =>
        change j ∈ (p.body a b).nested at nested
        rw [p.nested] at nested
        exact False.elim (List.not_mem_nil nested)

/-- Install the checked body. Callers must separately establish that its
behavior on their own operands meets the required contract. -/
theorem appendWriteBody {p : CProgram.{u}} (h : ProgramMeetsSpec p) {d : Clight.ScalarDecl}
    (r : Native.Heap.WriteThrough.Rhs d)
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (.withWriter r))⟩
      ⟨programWorstMem (p.addFunction (.withWriter r))⟩ := by exact sourceCosts) :
    ProgramMeetsSpec (p.addFunction (.withWriter r)) :=
  ScalarRegistry.preserveEntry h (ScalarRegistry.extendSpec h _ .writer trivial
    (fun _ m => nomatch m) (fun _ m => nomatch m) fits)

theorem appendWriter {p : CProgram.{u}} (h : ProgramMeetsSpec p) (d : Clight.ScalarDecl)
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (.writer d))⟩
      ⟨programWorstMem (p.addFunction (.writer d))⟩ := by exact sourceCosts) :
    ProgramMeetsSpec (p.addFunction (.writer d)) :=
  appendWriteBody h .argument fits

/-- Require the exact provider of every occurrence, including repeats. -/
theorem appendBinding {p : CProgram.{u}} (h : ProgramMeetsSpec p)
    {gs ts : List Type} {α : Type} [IsCType α] {body : LocalBinding.Body gs ts α CInt32Type}
    (proof : CFunc.Binding.{u} body)
    (found : proof.Links (programFindFunc p))
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (.withBinding body proof))⟩
      ⟨programWorstMem (p.addFunction (.withBinding body proof))⟩ := by exact sourceCosts) :
    ProgramMeetsSpec (p.addFunction (.withBinding body proof)) := by
  apply ScalarRegistry.preserveEntry h
  refine ScalarRegistry.extendSpec h _ .binding found ?_ ?_ fits
  · intro site member
    change site ∈ body.calls at member
    have shape := proof.inventory site member
    refine ⟨_,found site member,?_⟩
    exact ⟨congrArg CallSite.signature shape.symm,congrArg CallSite.declaredTime shape.symm,
      congrArg CallSite.declaredMem shape.symm⟩
  · intro slot inner
    change slot ∈ body.nested at inner
    cases proof with
    | scalar b ready =>
      change slot ∈ exprNested b.invoke ++ exprNested b.continuation.term.expr at inner
      simp [exprNested_empty _ b.continuation.term.no_calls,CFunc.BoundCall.invoke,
        exprNested,LocalBinding.argument,exprCalls] at inner
      obtain ⟨_,⟨_,rfl⟩,bad⟩ := inner
      contradiction
    | continued c _ =>
      rw [c.inventory.2] at inner
      contradiction
    | pointer b ready =>
      have empty : b.body.nested = [] := by cases b with | mk _ _ _ _ use _ => cases use <;> rfl
      rw [empty] at inner
      contradiction

namespace ScalarRegistry
variable {p : CProgram.{u}} {f : CFunc.{u}}

section
open Native.IntegerCall
variable {I : Type u} {ks} {vs : I → ParamValues ks} {d : ScalarDecl}
    {out : I → d.Value} {limits : ScopedDraft (parameterTypes ks)}

/-- Reuse the checked extension as a helper without changing the entry.
All installed slots, charges and links are identical in the two registries. -/
theorem keepEntry (h : p.ScalarRegistry) {f : CFunc.{u}}
    (ext : (p.addEntry f).ScalarRegistry) : (p.addFunction f).ScalarRegistry := by
  exact ⟨preserveEntry h.spec ext.spec,ext.bodies,ext.pool,ext.modules⟩

/-- Store the checked caller as a helper. The call must select the
provider used to prove the continuation, even when a different definition
has the same signature and costs. The original entry and budget survive. -/
theorem appendBinding (h : p.ScalarRegistry) (b : CFunc.BoundCall.{u}) {ctx}
    (ready : b.Prepared ctx)
    (found : programFindFunc p b.ref.toNat = some (.withParameters b.provider b.ready))
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (.withBinding b.body (.scalar b ready)))⟩
      ⟨programWorstMem (p.addFunction (.withBinding b.body (.scalar b ready)))⟩ := by exact sourceCosts) :
    (p.addFunction (.withBinding b.body (.scalar b ready))).ScalarRegistry := by
  refine ⟨CProgram.appendBinding h.spec (.scalar b ready)
    ((CFunc.Binding.scalar_links _ _ _).mpr found) fits,?_,h.pool,?_⟩
  · intro g member
    change g ∈ programFuncs (p.addEntry _) at member
    rw [extended,List.mem_append,List.mem_singleton] at member
    exact member.elim (h.bodies g) (by rintro rfl; trivial)
  · intro m member
    rcases List.mem_append.mp member with old | new
    · exact h.modules _ old
    · cases List.mem_singleton.mp new; rfl

/-- Both parameter interfaces use the same extension rule. Recheck
the enclosing requirement even if the added helper is never invoked. -/
theorem appendReturn (h : p.ScalarRegistry) {K : Type} {decl : K → ScalarDecl} {keys : List K}
    {values : I → (j : Fin keys.length) → (decl (keys.get j)).Input} {term}
    (callee : PreparedReturn decl keys values d out term)
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction callee.definition)⟩
      ⟨programWorstMem (p.addFunction callee.definition)⟩) :
    (p.addFunction callee.definition).ScalarRegistry := by
  have allowed : callee.definition.ReturnsScalar := by
    cases callee with
    | integer b ready => exact CFunc.scalarParameters b ready
    | scalar => trivial
  have closed : callee.definition.linkedIn p ∧ callee.definition.calls = [] ∧
      callee.definition.nested = [] := by
    cases callee with
    | integer b _ | scalar b _ => exact ⟨True.intro,b.term.no_calls,exprNested_empty _ b.term.no_calls⟩
  exact h.keepEntry (h.appendDefinition _ callee.executable allowed closed.1
    (by rw [closed.2.1]; simp) (by rw [closed.2.2]; simp) fits)

theorem appendParameters (h : p.ScalarRegistry) {ds} {values : I → ScalarDecl.Arguments ds}
    {budget : ScopedDraft (ds.map ScalarDecl.type)}
    (b : ScalarDecl.Body ds d values out) (ready : b.Prepared budget.forReturn)
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (.withParameters b ready))⟩
      ⟨programWorstMem (p.addFunction (.withParameters b ready))⟩ := by exact sourceCosts) :
    (p.addFunction (.withParameters b ready)).ScalarRegistry :=
  h.appendReturn (.scalar b ready) fits

theorem parametersAdmission (h : p.ScalarRegistry) {ds} {values : I → ScalarDecl.Arguments ds}
    (b : ScalarDecl.Body ds d values out) (budget : ScopedDraft (ds.map ScalarDecl.type)) :
    (∃ ready : b.Prepared budget.forReturn, (p.addFunction (.withParameters b ready)).ScalarRegistry) ↔
    b.Prepared budget.forReturn ∧
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork b.term.expr n)⟩
        ⟨fun n => max (programWorstMem p n) (CFunc.returnCells b.term.expr n)⟩ := by
  constructor
  · rintro ⟨ready,reg⟩
    exact ⟨ready,(append_cost p (.withParameters b ready)).mp reg.spec.cost⟩
  · rintro ⟨ready,fits⟩
    exact ⟨ready,h.appendParameters b ready ((append_cost p (.withParameters b ready)).mpr fits)⟩

/-- Adding a helper leaves the previous entry in charge of startup.
All earlier links and the new body's price are checked in this registry. -/
theorem appendScalar (h : p.ScalarRegistry) (b : ScalarBodyFor ks d vs out)
    (ready : b.Prepared limits.forReturn)
    (fits : p.requiresCost ⟨programWorstTime (p.addFunction (scalarDefinition b ready))⟩
      ⟨programWorstMem (p.addFunction (scalarDefinition b ready))⟩ := by exact sourceCosts) :
    (p.addFunction (scalarDefinition b ready)).ScalarRegistry :=
  h.appendReturn (.integer b ready) fits

/-- A parameterized function must fit its own context and the original
program budget, including every live formal even if it is unused. -/
theorem scalarAdmission (h : p.ScalarRegistry) (b : ScalarBodyFor ks d vs out)
    (limits : ScopedDraft (parameterTypes ks)) :
    (∃ ready : b.Prepared limits.forReturn, (p.addFunction (scalarDefinition b ready)).ScalarRegistry) ↔
    Nonempty I ∧ CExpr.ResourceProof limits b.term.expr ∧
      limits.requiresCost ⟨CFunc.returnWork b.term.expr⟩ ⟨CFunc.returnCells b.term.expr⟩ ∧
      limits.requiresResources (SourceCosts.activation (b.term.expr.operationCharges none)
        (parameterTypes ks).length) ∧
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork b.term.expr n)⟩
        ⟨fun n => max (programWorstMem p n) (CFunc.returnCells b.term.expr n)⟩ := by
  constructor
  · rintro ⟨ready,reg⟩
    obtain ⟨_,dom,res,work,more⟩ := scalar_admitted b ready
    exact ⟨dom,res,work,more,(append_cost p (scalarDefinition b ready)).mp reg.spec.cost⟩
  · rintro ⟨dom,res,work,more,fits⟩
    have ready : b.Prepared limits.forReturn :=
      ⟨(CExpr.ResourceProof.return_iff _ _).mpr ⟨res,work,more⟩,dom⟩
    exact ⟨ready,h.appendScalar b ready ((append_cost p (scalarDefinition b ready)).mpr fits)⟩

end

/-- Install a checked caller. Its immediate lookup is enough since the
old registry has already checked all earlier lookups. Recheck the original
program bound on the enlarged registry, with no monotonicity assumption. -/
theorem append (h : p.ScalarRegistry)
    {α : Type} [IsCType α] {term : CExpr DraftCtx α} {body : CFunc.Body.{u} [] term}
    {n dt dm} {cost : SourceCosts} (path : body.Chain (n+1) dt dm (@cost))
    (link : path.linkedIn p := by rfl)
    (fits : p.requiresCost ⟨programWorstTime (p.addEntry path.definition)⟩
      ⟨programWorstMem (p.addEntry path.definition)⟩ := by exact sourceCosts) :
    (p.addEntry path.definition).ScalarRegistry := by
  refine h.appendDefinition path.definition path.executable True.intro link ?_ ?_ fits
  · intro site call
    cases path with
    | @push _ t m _ prior _ _ ref _ _ =>
      have eq : site = ⟨ref.toNat,CFunctionType (CVarScope.nil : CVarScope ([] : List Type))
          false body.decl.type,t,m⟩ := List.mem_singleton.mp call
      subst site
      exact prior.binding link
  · cases path; intro slot nested; contradiction

/-- A computed scalar return may contain arbitrarily many occurrences of
previously installed definitions. Check the combined program budget. -/
theorem appendComputed (h : p.ScalarRegistry)
    {globals : List Type} {ctx : ScopedDraft globals} {I : Type u} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}
    (proof : CExpr.ComputesScalar ctx d x e) (ready : proof.Prepared)
    (link : proof.Linked p := by
      repeat' first | exact True.intro | apply And.intro | rfl | apply CExpr.ComputesScalar.registered)
    (fits : p.requiresCost ⟨programWorstTime (p.addEntry (.withComputed proof ready))⟩
      ⟨programWorstMem (p.addEntry (.withComputed proof ready))⟩ := by exact sourceCosts) :
    (p.addEntry (.withComputed proof ready)).ScalarRegistry :=
  h.appendDefinition _ .computed True.intro link (fun _ site => link.resolves site) (fun _ => CExpr.ComputesScalar.nested_call e) fits

/-- The source registry has exactly these admission requirements. A
reference from the old scope cannot point to the newly appended entry.
The pointwise maximum includes every older definition. -/
theorem computedAdmission (h : p.ScalarRegistry)
    {globals : List Type} {ctx : ScopedDraft globals} {I : Type u} {d : ScalarDecl}
    {x : I → d.Value} {e : CExpr (ScopedDraft globals) d.type}
    (proof : CExpr.ComputesScalar ctx d x e)
    (scope : globals.length ≤ (programFuncs p).length) :
    (∃ ready : proof.Prepared, (p.addEntry (.withComputed proof ready)).ScalarRegistry) ↔
    Nonempty I ∧ CExpr.ResourceProof (ctx.forActivation 0) e ∧ proof.Accounted ∧ proof.Linked p ∧
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork e n)⟩
        ⟨fun n => max (programWorstMem p n) (exprMemFn e n)⟩ := by
  have budget (ready : proof.Prepared) :
      p.requiresCost ⟨programWorstTime (p.addEntry (.withComputed proof ready))⟩
        ⟨programWorstMem (p.addEntry (.withComputed proof ready))⟩ ↔
      p.requiresCost ⟨fun n => max (programWorstTime p n) (CFunc.returnWork e n)⟩
        ⟨fun n => max (programWorstMem p n) (exprMemFn e n)⟩ := by
    exact append_cost p (.withComputed proof ready)
  constructor
  · rintro ⟨ready,checked⟩
    have linked : proof.Linked (p.addEntry (.withComputed proof ready)) :=
      checked.spec.linked _ (List.mem_of_getElem? (installed _ _))
    refine ⟨ready.domain,ready.resources,ready.accounted,linked.onSlots ?_,(budget ready).mp checked.spec.cost⟩
    intro j f before found
    unfold programFindFunc at *
    rwa [extended,List.getElem?_append_left (Nat.lt_of_lt_of_le before scope)] at found
  · rintro ⟨domain,resources,paid,link,cost⟩
    let ready := proof.prepare domain resources paid
    exact ⟨ready,h.appendComputed proof ready link ((budget ready).mpr cost)⟩

end ScalarRegistry

/-- A closed registry of expression definitions, with the source entry
fixed by lookup. These bodies require no global data or external callees.
Both the program and its modules must therefore declare empty pools. -/
structure ClosedExpressions (p : CProgram.{u}) {e : CExpr DraftCtx CInt32Type}
    (b : CFunc.Body.{u} [] e) : Prop where
  bodies : ∀ f ∈ programFuncs p, f.ClosedExpression
  entry : programFindFunc p p.main = some (mkFuncWithBody (params := .nil) .mk b)
  signed : b.decl = .integer (.fixed .s32)
  pool : p.pool = []
  modules : ∀ m ∈ p.mods, m.pool = []
  cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩

variable {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}

theorem prepareExpressions (p : CProgram.{u}) (b : CFunc.Body.{u} [] e)
    (bodies : ∀ f ∈ programFuncs p, f.ClosedExpression := by
      intro f member
      refine of_decide_eq_true ((List.all_eq_true
        (p := fun g : CFunc => decide g.ClosedExpression)).mp ?_ f member)
      rfl)
    (modules : ∀ m ∈ p.mods, m.pool = [] := by
      intro m member
      refine List.isEmpty_iff.mp ((List.all_eq_true
        (p := fun x : CModule => x.pool.isEmpty)).mp ?_ m member)
      rfl)
    (entry : programFindFunc p p.main = some (mkFuncWithBody (params := .nil) .mk b) := by rfl)
    (signed : b.decl = .integer (.fixed .s32) := by rfl)
    (pool : p.pool = [] := by rfl)
    (cost : p.requiresCost ⟨programWorstTime p⟩ ⟨programWorstMem p⟩ := by exact sourceCosts) :
    p.ClosedExpressions b :=
  ⟨bodies,entry,signed,pool,modules,cost⟩

theorem ClosedExpressions.spec (h : p.ClosedExpressions b) : ProgramMeetsSpec p := by
  refine mkProgramMeetsSpec p ⟨_,h.entry⟩ (fun f member => (h.bodies f member).facts.1) ?_ ?_ h.cost
    (fun f member => CFunc.linkedIn_of_no_calls (h.bodies f member).facts.2.1) ?_
  · intro s used
    obtain ⟨f,member,call⟩ := List.mem_flatMap.mp used
    rw [(h.bodies f member).facts.2.1] at call
    contradiction
  · intro slot used
    obtain ⟨f,member,call⟩ := List.mem_flatMap.mp used
    rw [(h.bodies f member).facts.2.2] at call
    contradiction
  · rw [h.pool]
    symm
    apply List.eq_nil_iff_forall_not_mem.mpr
    intro e mem
    obtain ⟨m,hm,inPool⟩ := List.mem_flatMap.mp mem
    rw [h.modules m hm] at inPool
    contradiction

theorem ClosedExpressions.registry (h : p.ClosedExpressions b) : p.ScalarRegistry :=
  ⟨h.spec,fun _ member => (h.bodies _ member).scalar,h.pool,h.modules⟩

/-- The exit value comes from the prepared body at the entry slot. -/
def ClosedExpressions.result (h : p.ClosedExpressions b) (i : b.inputs) : Int :=
  cast (congrArg ScalarDecl.Value h.signed) (b.value i)

namespace ClosedExpressions
variable {α : Type} [IsCType α] {term : CExpr DraftCtx α}
    {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {slot : Nat} {body : CFunc.Body.{u} [] term}

/-- Lookup fixes the implementation, even when two bodies have the
same prototype. Reuse the registry's typed reference for the invocation. -/
theorem binding (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)) :
    callResolves p slot (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false body.decl.type)
      (CFunc.returnWork term) (CFunc.returnCells term) :=
  (CFunc.Body.Chain.base (body := body)).binding found

def invocation (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)) :
    CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) body.decl.type :=
  (mkFuncWithBody (params := .nil) .mk body).invoke (binding found).ref
    ((binding found).signature_eq found) (fun i => Fin.elim0 i)

/-- The caller supplies its own context. The program budget alone cannot
authorize dispatch or justify the caller's prices for a registered body. -/
structure PreparedCall (_h : p.ClosedExpressions b)
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature)) (slot : Nat)
    (body : CFunc.Body.{u} [] term) : Prop where
  found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body)
  resources : CExpr.ResourceProof ctx (invocation found)
  accounted : (mkFuncWithBody (params := .nil) .mk body).Accounted ctx slot

theorem prepareCall (h : p.ClosedExpressions b)
    (ctx : ScopedDraft ((programFuncs p).map CFunc.signature)) (slot : Nat)
    (body : CFunc.Body.{u} [] term)
    (found : programFindFunc p slot = some (mkFuncWithBody (params := .nil) .mk body) := by rfl)
    (resources : CExpr.ResourceProof ctx (invocation found) := by exact sourceResources)
    (accounted : (mkFuncWithBody (params := .nil) .mk body).Accounted ctx slot := by exact sourceCosts) :
    h.PreparedCall ctx slot body :=
  ⟨found,resources,accounted⟩

variable {R : Type} [CResourceType R] [CResource R]

/-- Derive prices from every installed body. A registered call is priced
from the body even when the base model assigns no cost to callees. -/
def prices (h : p.ClosedExpressions b) (base : SourceCharges R) : SourceCharges R :=
  h.spec.prices base 0

namespace PreparedCall
variable {h : p.ClosedExpressions b}

theorem costs (c : h.PreparedCall ctx slot body) (n : Nat) :
    exprTimeFn (invocation c.found) n = exprTimeFn term n + 2 ∧
    exprMemFn (invocation c.found) n = exprMemFn term n := by
  change 0 + (exprTimeFn term n + 1) + 1 = _ ∧ exprMemFn term n + 0 = _
  rw [Nat.zero_add]
  exact ⟨rfl,rfl⟩

/-- Each path through the selected body incurs one return and one
dispatch. No parameter cells are added to a nullary call. -/
theorem usage (c : h.PreparedCall ctx slot body) {n t m : Nat} (path : term.usage n t m) :
    (invocation c.found).usage n (t+2) m := by
  have run := (mkFuncWithBody (params := .nil) .mk body).invoke_usage
    (binding c.found).ref ((binding c.found).signature_eq c.found) (fun i => Fin.elim0 i)
    (times := fun _ => 0) (cells := fun _ => 0)
    (fun i => Fin.elim0 i) (n := n) (t := t+1) (m := m) ⟨t,m,path,rfl,rfl⟩
  simp only [List.ofFn_zero,List.sum_nil,List.foldr_nil,Nat.zero_add] at run
  exact run

/-- The selected evaluation fixes a single source charge at every
size. The invocation bound may also cover other, more expensive arms. -/
theorem selectedPath (c : h.PreparedCall ctx slot body) (i : body.inputs) :
    let call := invocation c.found
    (∀ x, body.Evaluates (body.bindings i) x ↔ x = body.value i) ∧
    ∃ work, ∀ n, body.pathCost (body.bindings i) n = CExpr.Usage.exactCost work 0 ∧
      call.usage n (work+2) 0 ∧ work+2 ≤ exprTimeFn call n ∧ exprMemFn call n = 0 := by
  intro call
  obtain ⟨result,w,path⟩ := body.activation (params := .nil) .mk i
  refine ⟨result,w,fun n => ?_⟩
  have selected : body.pathCost (body.bindings i) n w 0 := by
    rw [(path n).1]
    exact ⟨rfl,rfl⟩
  have charged := c.usage (body.pathCost_subset selected)
  exact ⟨(path n).1,charged,((call.usage_fits n).2 charged).1,
    (c.costs n).2.trans (path n).2.2.2⟩

/-- Repricing the registry is exact since each registered expression is
call-free. The original caller obligations are preserved by limiting. -/
theorem price (c : h.PreparedCall ctx slot body) (base : SourceCharges R) :
    let f := mkFuncWithBody (params := .nil) .mk body
    (h.prices base).invoke ((programFuncs p).map CFunc.signature)
      ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ = f.price .defined 0 (h.prices base) := by
  exact h.spec.bodyPrice base 0 c.found (h.bodies _ (List.mem_of_getElem? c.found)).facts.2.1 _

theorem limiting_iff (c : h.PreparedCall ctx slot body) (base : SourceCharges R)
    (law : SourceLaw R) (limit : R) :
    h.PreparedCall (ctx.limiting (h.prices base) law limit) slot body ↔
      law.covers ((invocation c.found).operationCharges none (h.prices base)) limit := by
  refine ⟨fun next => next.resources.additional.2,fun fits => ⟨c.found,
    .derive c.resources.accepted ⟨c.resources.additional,fits⟩,(fun n => ⟨c.accounted n,?_⟩)⟩⟩
  rw [c.price base]
  exact law.refl _

/-- Only the registered function is called. The scope contains globals
and contributes zero parameter cells to the caller's own return. -/
abbrev Returning (c : h.PreparedCall ctx slot body) :=
  CExpr.ResourceProof (ctx.forActivation 0) (invocation c.found)

def route (c : h.PreparedCall ctx slot body) (ready : c.Returning) :=
  (CFunc.Body.Chain.base (body := body)).call p ctx slot c.found ready (c.accounted 0)

def store (c : h.PreparedCall ctx slot body) (ready : c.Returning) : CFunc.{u} :=
  (c.route ready).definition

theorem stored_cost (c : h.PreparedCall ctx slot body) (ready : c.Returning) (n : Nat) :
    (c.store ready).declaredTime n = exprTimeFn term n + 3 ∧
    (c.store ready).declaredMem n = exprMemFn term n :=
  ⟨congrArg Nat.succ (c.costs n).1,(c.costs n).2⟩

/-- Price the caller in a fresh model without trusting its default
price for an invocation. The result agrees with the registry lookup. -/
theorem stored_price (c : h.PreparedCall ctx slot body) (ready : c.Returning)
    (base : SourceCharges R) :
    (c.store ready).price .caller 0 base =
      SourceCosts.activation ((invocation c.found).operationCharges none) 0 (h.prices base) := by
  let f := mkFuncWithBody (params := .nil) .mk body
  have eq := h.spec.lookupPrice base 0 c.found .defined ((programFuncs p).map CFunc.signature)
  have sig : f.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false
      body.decl.type := (binding c.found).signature_eq c.found
  change (h.prices base).invoke _ ⟨slot,f.signature,_,_⟩ = f.price .defined 0 base at eq
  rw [sig] at eq
  exact congrArg (fun x => CResource.seqCombine
    (CResource.seqCombine x base.dispatch) (base.returning 0)) eq.symm

theorem stored_path (c : h.PreparedCall ctx slot body) (ready : c.Returning) (i : body.inputs) :
    ∃ work, ∀ n, body.pathCost (body.bindings i) n = CExpr.Usage.exactCost work 0 ∧
      (c.store ready).usage n (work+3) 0 ∧ work+3 ≤ (c.store ready).declaredTime n := by
  obtain ⟨_,w,path⟩ := c.selectedPath i
  exact ⟨w,fun n => ⟨(path n).1,⟨_,(path n).2.1,rfl⟩,Nat.succ_le_succ (path n).2.2.1⟩⟩

/-- Keep the declaration order in all earlier modules. The caller
gets a fresh position following every declaration it can reference. -/
def extend (c : h.PreparedCall ctx slot body) (ready : c.Returning) : CProgram.{u} :=
  p.addEntry (c.store ready)

theorem extended (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programFuncs (c.extend ready) = programFuncs p ++ [c.store ready] := by
  exact ScalarRegistry.extended _ _

theorem envelope (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programWorstTime (c.extend ready) = (fun n => max (programWorstTime p n) (exprTimeFn term n + 3)) ∧
    programWorstMem (c.extend ready) = (fun n => max (programWorstMem p n) (exprMemFn term n)) := by
  constructor <;> funext n
  · rw [programWorstTime,extended,List.foldl_append,List.foldl_cons,List.foldl_nil,(c.stored_cost ready n).1]
    rfl
  · rw [programWorstMem,extended,List.foldl_append,List.foldl_cons,List.foldl_nil,(c.stored_cost ready n).2]
    rfl

theorem preserved (c : h.PreparedCall ctx slot body) (ready : c.Returning)
    {j : Nat} {f : CFunc.{u}} (atSlot : programFindFunc p j = some f) :
    programFindFunc (c.extend ready) j = some f := by
  exact ScalarRegistry.preserved _ atSlot

theorem installed (c : h.PreparedCall ctx slot body) (ready : c.Returning) :
    programFindFunc (c.extend ready) (c.extend ready).main = some (c.store ready) := by
  exact ScalarRegistry.installed _ _

/-- Admission as the program entry additionally checks the return
type and the full program's original requirements after insertion. -/
structure Entry (c : h.PreparedCall ctx slot body) : Prop where
  ready : c.Returning
  signed : body.decl = .integer (.fixed .s32)
  cost : p.requiresCost ⟨programWorstTime (c.extend ready)⟩ ⟨programWorstMem (c.extend ready)⟩

variable {c : h.PreparedCall ctx slot body}

theorem enter (c : h.PreparedCall ctx slot body)
    (ready : c.Returning := by exact sourceResources)
    (signed : body.decl = .integer (.fixed .s32) := by rfl)
    (cost : p.requiresCost ⟨programWorstTime (c.extend ready)⟩ ⟨programWorstMem (c.extend ready)⟩ :=
      by exact sourceCosts) : c.Entry :=
  ⟨ready,signed,cost⟩

/-- Adding a resource checks both the invocation and the complete
activation. No monotonicity of a user-defined sequence is assumed. -/
theorem Entry.limiting_iff (a : c.Entry) (base : SourceCharges R) (law : SourceLaw R) (limit : R) :
    (∃ next : h.PreparedCall (ctx.limiting (h.prices base) law limit) slot body, next.Entry) ↔
      law.covers ((invocation c.found).operationCharges none (h.prices base)) limit ∧
      law.covers ((c.store a.ready).price .caller 0 base) limit := by
  rw [c.stored_price a.ready base]
  constructor
  · rintro ⟨next,ok⟩
    exact ⟨next.resources.additional.2,ok.ready.additional.2.2⟩
  · rintro ⟨call,full⟩
    have next := (c.limiting_iff base law limit).mpr call
    have ready : next.Returning := .derive a.ready.accepted
      ⟨⟨a.ready.additional.1,call⟩,a.ready.additional.2,full⟩
    refine ⟨next,ready,a.signed,?_⟩
    have cost := a.cost
    rw [(c.envelope a.ready).1,(c.envelope a.ready).2] at cost
    rw [(next.envelope ready).1,(next.envelope ready).2]
    exact cost

theorem Entry.registry (a : c.Entry) : (c.extend a.ready).ScalarRegistry :=
  h.registry.append (c.route a.ready) c.found a.cost

theorem Entry.spec (a : c.Entry) : ProgramMeetsSpec (c.extend a.ready) := a.registry.spec

def Entry.result (a : c.Entry) (i : body.inputs) : Int :=
  cast (congrArg ScalarDecl.Value a.signed) (body.value i)

end PreparedCall
end ClosedExpressions

end CProgram


end LeanC
