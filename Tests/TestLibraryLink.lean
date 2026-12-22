import LeanC.Library
import LeanC.Contract.Scalar
import Tests.TestProgram

/-! Install a parameterless computed scalar helper followed by a forwarding
entry. Construct the typed reference in the extended registry. Neither
definition is rewritten, and the helper may itself use the prefix. -/
namespace TestLibraryLink
open LeanC LeanC.Clight LeanC.Contracts LeanC.Contracts.Scalar CProgram.ScalarRegistry

section
variable {slots : List Type} {localCtx : ScopedDraft slots} {I : Type}
    {d : ScalarDecl} {x : I → d.Value} {e : CExpr (ScopedDraft slots) d.type}
    {helper : CExpr.ComputesScalar localCtx d x e} (ok : helper.Prepared)
    (p : CProgram.{0})

abbrev base := p.addEntry (.withComputed helper ok)
abbrev Scope := (programFuncs (base ok p)).map CFunc.signature

/-- The internal reference is chosen by installation in the given prefix. -/
def forward (ctx : ScopedDraft (Scope ok p)) :=
  ok.invoke (base ok p) ctx (programFuncs p).length (fun i : I => i) (installed p _)

variable (ctx : ScopedDraft (Scope ok p))

private theorem time : CFunc.returnWork (forward ok p ctx).expression =
    fun n => CFunc.returnWork e n + 2 := by
  funext n
  change 0 + CFunc.returnWork e n + 1 + 1 = _
  rw [Nat.zero_add]

/-- For an admitted export, contract verification is independent of the
prefix, even for clauses that compare several runs. The context charges
the actual call site, whose price may depend on the chosen position. -/
theorem contract (ready : (forward ok p ctx).Prepared) (c : Spec [] d) :
    let call := forward ok p ctx
    let f := CFunc.withComputed call ready
    let args : I → ScalarDecl.Arguments [] := fun _ j => Fin.elim0 j
    CContext.Satisfies ctx c (fun _ _ => False) (graph args call.result)
      ⟨f.declaredTime⟩ ⟨f.declaredMem⟩ (SourceCosts.activation (call.expression.operationCharges none) 0) ↔
    Holds c (fun _ _ => False) (graph args x) ⟨fun n => CFunc.returnWork e n + 2⟩ ⟨exprMemFn e⟩ := by
  intro call f args
  have t : f.declaredTime = fun n => CFunc.returnWork e n + 2 := time ok p ctx
  rw [← t]
  exact ⟨fun h => h.toHolds,fun h => ⟨h,
    ((ScopedDraft.standardAdmits_iff _ _).mp ready.resources.accepted).2,
    ready.resources.additional.2⟩⟩

/-- The first append must be legal independently. No monotonicity is
assumed for the prefix's requirement. The second append charges the
caller for dispatch and return, retaining all caller-specific checks. -/
theorem admission (prior : p.ScalarRegistry) (linked : helper.Linked p)
    (fits : p.requiresCost ⟨programWorstTime (base ok p)⟩ ⟨programWorstMem (base ok p)⟩) :
    (∃ ready : (forward ok p ctx).Prepared,
      ((base ok p).addEntry (.withComputed (forward ok p ctx) ready)).ScalarRegistry) ↔
    CExpr.ResourceProof (ctx.forActivation 0) (forward ok p ctx).expression ∧
    (CFunc.withComputed helper ok).Accounted ctx (programFuncs p).length ∧
    p.requiresCost ⟨fun n => max (programWorstTime (base ok p) n) (CFunc.returnWork e n + 2)⟩
      ⟨fun n => max (programWorstMem (base ok p) n) (exprMemFn e n)⟩ := by
  have seed := prior.appendComputed helper ok linked fits
  have link := ok.invoke_linked (base ok p) ctx (programFuncs p).length
    (fun i : I => i) (installed p _)
  have pay := ok.invoke_accounted_iff (base ok p) ctx (programFuncs p).length
    (fun i : I => i) (installed p _)
  rw [seed.computedAdmission (forward ok p ctx) (by rw [List.length_map]; exact Nat.le_refl _)]
  rw [and_iff_right ok.domain]
  erw [time ok p ctx]
  exact and_congr Iff.rfl (and_congr pay (and_iff_right link))

/-- With registry-derived prices, the call in the new scope still
pays for the original helper and dispatch under every resource model. -/
theorem price {R : Type} [CResourceType R] [CResource R]
    (prices : SourceCharges R) (seed : ProgramMeetsSpec (base ok p)) :
    (forward ok p ctx).expression.operationCharges none (seed.prices prices 0) =
      CResource.seqCombine ((CFunc.withComputed helper ok).price .computed 0 prices) prices.dispatch :=
  ((forward ok p ctx).charges_eq seed
    (ok.invoke_linked (base ok p) ctx (programFuncs p).length (fun i : I => i)
      (installed p _)) prices 0).symm

/-- The positions are determined by the actual number of preceding
functions, independently of how they are grouped into modules. -/
theorem positions (ready : (forward ok p ctx).Prepared) :
    let f := CFunc.withComputed (forward ok p ctx) ready
    let q := (base ok p).addEntry f
    let slot := (programFuncs p).length
    programFindFunc q slot = some (.withComputed helper ok) ∧
      programFindFunc q (slot+1) = some f ∧
      f.calls.map CallSite.slot = [slot] ∧ f.linkedIn q ∧
      ∀ j g, programFindFunc p j = some g → programFindFunc q j = some g := by
  intro f q slot
  have atSlot : programFindFunc q slot = some (.withComputed helper ok) :=
    preserved f (installed p _)
  refine ⟨atSlot,?_,rfl, CExpr.ComputesScalar.registered atSlot,
    fun _ _ old => preserved f (preserved _ old)⟩
  have last : q.main = slot + 1 := by
    change (programFuncs (p.addEntry _)).length = _
    rw [extended,List.length_append]; rfl
  rw [← last]
  exact installed _ _

end

namespace Trial
open TestProgram LeanC.CExpr.ComputesScalar

/-- Both the imported demo and this helper cost two and return signed
int. Their respective results are three and seven. -/
def seven :=
  convert .s32 (CExpr.ComputesScalar.pure (I := Unit) (ctx := CExpr.constantLimits [])
    (.literal .s32 7))

theorem ready : seven.Prepared := seven.prepare

abbrev caller (p : CProgram.{0}) := CExpr.constantLimits (Scope ready p)
abbrev run (p : CProgram.{0}) := forward ready p (caller p)
abbrev larger := demoProg.appendLibrary demoProg

theorem original : (run demoProg).Prepared := (run demoProg).prepare
theorem moved : (run larger).Prepared := (run larger).prepare

abbrev oldEntry := CFunc.withComputed (run demoProg) original
abbrev newEntry := CFunc.withComputed (run larger) moved
abbrev beforeMove := (base ready demoProg).addEntry oldEntry
abbrev afterMove := (base ready larger).addEntry newEntry
abbrev stale := demoProg.appendLibrary beforeMove

theorem both :
    beforeMove.ScalarRegistry ∧ afterMove.ScalarRegistry ∧
      beforeMove.main = 2 ∧ afterMove.main = 3 ∧
      (run demoProg).result () = (7 : Int) ∧ (run larger).result () = (7 : Int) ∧
      oldEntry.calls.map CallSite.slot = [1] ∧ newEntry.calls.map CallSite.slot = [2] ∧
      (∀ n, programWorstTime afterMove n = 4 ∧ programWorstMem afterMove n = 0) := by
  have a := (demoProg.prepareExpressions (.signed demoReady)).registry
  have b := (larger.prepareExpressions (.signed demoReady)).registry
  obtain ⟨_,ok⟩ := (admission ready demoProg (caller demoProg) a (by exact True.intro)
    (by exact sourceCosts)).mpr ⟨original.resources,by exact sourceCosts,by exact sourceCosts⟩
  obtain ⟨_,ok'⟩ := (admission ready larger (caller larger) b (by exact True.intro)
    (by exact sourceCosts)).mpr ⟨moved.resources,by exact sourceCosts,by exact sourceCosts⟩
  exact ⟨ok,ok',rfl,rfl,rfl,rfl,rfl,rfl,fun _ => ⟨rfl,rfl⟩⟩

/-- Keep the original entry of the host, with the same combined
requirements as the naive append and the new binding in the export. -/
theorem as_library :
    let linked := (larger.addFunction (.withComputed seven ready)).addFunction newEntry
    linked.ScalarRegistry ∧ linked.main = stale.main ∧ linked.requiresCost = stale.requiresCost ∧
      programFindFunc linked 3 = some newEntry ∧ programFindFunc linked 2 = some (.withComputed seven ready) := by
  intro linked
  have start := (larger.prepareExpressions (.signed demoReady)).registry
  have one := start.keepEntry (start.appendComputed seven ready)
  exact ⟨one.keepEntry both.2.1,rfl,rfl,rfl,rfl⟩

/-- Keeping the original call after the move passes signature and
resource resolution, yet the stored proof refers to a different body. -/
theorem stale_rejected :
    stale.requiresCost ⟨programWorstTime stale⟩ ⟨programWorstMem stale⟩ ∧
      ProgramCallsResolve stale ∧ ¬ ProgramMeetsSpec stale := by
  refine ⟨by exact sourceCosts,?_,?_⟩
  · intro site mem
    obtain rfl := List.mem_singleton.mp (show site ∈ [⟨1,demoFunc.signature,
      demoFunc.declaredTime,demoFunc.declaredMem⟩] from mem)
    exact ⟨demoFunc,rfl,rfl,rfl,rfl⟩
  · intro h
    have old : (run demoProg).Linked beforeMove :=
      (positions ready demoProg (caller demoProg) original).2.2.2.1
    have wrong : (run demoProg).Linked stale :=
      h.linked _ (List.mem_of_getElem? (show programFindFunc stale 3 = some oldEntry from
        (CProgram.library_lookup demoProg beforeMove 2).trans (installed _ _)))
    have impossible := old.iff_on_calls.mp wrong
      ⟨1,demoFunc.signature,demoFunc.declaredTime,demoFunc.declaredMem⟩ (.head _)
    change some demoFunc = some (.withComputed seven ready) at impossible
    cases impossible

end Trial
end TestLibraryLink
