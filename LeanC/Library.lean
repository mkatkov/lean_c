import LeanC.Program
import LeanC.Contract.BindingPrices
import LeanC.CallStore

/-! Composition of already checked programs. Keep the host entry
and both program requirements. All stored terms, contracts and function
slots in those terms stay unchanged. This operation does no relocation. -/
namespace LeanC

/-- Repricing an installed binding agrees with evaluating its complete
source body under the actual registry, including the nested activation.
This holds even when the base model has unrelated default call prices. -/
theorem ProgramMeetsSpec.bindingPrice {p : CProgram.{u}} (spec : ProgramMeetsSpec p)
    {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat)
    {gs ts : List Type} {α : Type} [IsCType α] {body : LocalBinding.Body gs ts α CInt32Type}
    {proof : CFunc.Binding.{u} body} {slot : Nat}
    (found : programFindFunc p slot = some (.withBinding body proof)) :
    (CFunc.withBinding body proof).price .binding size base =
      body.chargesAt (spec.prices base) size := by
  have linked : proof.Links (programFindFunc p) :=
    spec.linked _ (List.mem_of_getElem? found)
  apply body.usingProviders_agree proof.activation size base (fun k => (spec.prices base k).invoke)
  intro s member k scope
  have lookup := linked s member
  have actual := spec.lookupPrice base k lookup (spec.definition lookup) scope
  rw [← proof.inventory s member] at actual
  exact actual.trans (CFunc.price_exact _ _ _ _ (proof.price s.slot))

variable {p q : CProgram.{u}}

private theorem draft_empty {α : Type} [IsCType α] (e : CExpr DraftCtx α) :
    exprCalls e = [] := by
  apply List.eq_nil_iff_forall_not_mem.mpr
  intro site present
  have bad := exprCalls_declared e present
  change ([] : List Type)[site.slot]? = some _ at bad
  simp at bad

private theorem collect_empty {A : Type v} {lit : Clight.CheckedStaticLiteral} {update observe}
    (body : Native.Static.Returning lit update observe)
    (visit : {α : Type} → [IsCType α] → CExpr DraftCtx α → List A)
    (empty : ∀ {α : Type} [IsCType α] (e : CExpr DraftCtx α), visit e = []) :
    Native.Static.collect visit body = [] := by
  unfold Native.Static.collect
  simp only [empty,List.append_nil]
  generalize body.action = a
  clear body
  induction a with
  | one => rfl
  | seq _ _ l r => rw [SequentialProcess.fold,l,r]; rfl

theorem Native.Static.Returning.no_calls {lit : Clight.CheckedStaticLiteral} {update observe}
    (body : Native.Static.Returning lit update observe) :
    Native.Static.collect exprCalls body = [] :=
  collect_empty body exprCalls draft_empty

theorem Native.Static.Returning.no_nested {lit : Clight.CheckedStaticLiteral} {update observe}
    (body : Native.Static.Returning lit update observe) :
    Native.Static.collect exprNested body = [] :=
  collect_empty body exprNested (fun e => exprNested_empty e (draft_empty e))

private theorem float_empty {scope fmt e} (tree : FloatControl (scope := scope) fmt e) :
    exprCalls e = [] := by
  induction tree with
  | scalar t => exact t.no_calls
  | tern g _ _ l r => simp only [exprCalls,g.no_calls,l,r,List.append_nil]

/-- A stored body keeps its exact implementation when all its actual
calls, including those inside arguments, retain their definitions. -/
theorem CFunc.Executable.linked_iff {f : CFunc.{u}} (defined : f.Executable)
    (ok : f.linkedIn p) :
    f.linkedIn q ↔ ∀ s ∈ f.calls, programFindFunc q s.slot = programFindFunc p s.slot := by
  suffices ∀ _ : f.calls = [], f.linkedIn q ↔
      ∀ s ∈ f.calls, programFindFunc q s.slot = programFindFunc p s.slot by
    cases f with
    | @withBody _ _ _ _ _ _ body =>
      apply this
      cases body with
      | @integer _ _ _ _ _ _ _ tree _ => exact tree.no_calls
      | @floating _ _ _ _ _ _ tree _ => exact float_empty tree
      | @scalar _ _ _ _ _ a _ => exact a.term.no_calls
    | @withParameters _ _ _ _ _ _ b _ => exact this b.term.no_calls
    | @withSteps _ _ _ b _ _ => exact this b.no_calls
    | withBinding b proof =>
      change proof.Links (programFindFunc p) at ok
      exact ⟨fun next s h => (next s h).trans (ok s h).symm,
        fun same s h => (same s h).trans (ok s h)⟩
    | withWriter => exact this rfl
    | withProcedure b proof =>
      change proof.Links (programFindFunc p) at ok
      change proof.Links (programFindFunc q) ↔ ∀ s ∈ b.calls, _
      rw [← proof.inventory.{u}]
      constructor
      · intro next s used
        obtain ⟨dep,h,rfl⟩ := List.mem_map.mp used
        exact (next dep h).trans (ok dep h).symm
      · exact fun same dep h => (same _ (List.mem_map.mpr ⟨dep,h,rfl⟩)).trans (ok dep h)
    | withTraversal op _ => apply this; cases op <;> rfl
    | withCall body path =>
      cases path with
      | @push _ t m _ prior _ _ ref _ _ =>
        change programFindFunc q ref.toNat = some prior.definition ↔ _
        change _ ↔ ∀ s ∈ exprCalls (body.callAt ref t m), programFindFunc q s.slot = programFindFunc p s.slot
        simp [CFunc.Body.callAt,exprCalls]
        exact iff_of_eq (congrArg (programFindFunc q ref.toNat = ·) (Eq.symm ok))
    | measured | leaf => cases defined
    | @withComputed _ _ _ _ _ _ proof _ => exact CExpr.ComputesScalar.Linked.iff_on_calls (proof := proof) ok
  intro h
  exact iff_of_true (CFunc.linkedIn_of_no_calls h) (by simp [h])

theorem CFunc.ReturnsScalar.linked_iff {f : CFunc.{u}} (scalar : f.ReturnsScalar)
    (ok : f.linkedIn p) :
    f.linkedIn q ↔ ∀ s ∈ f.calls, programFindFunc q s.slot = programFindFunc p s.slot := by
  refine CFunc.Executable.linked_iff ?_ ok
  cases f with
  | withBody => exact .defined
  | withBinding => exact .binding
  | withParameters => exact .parameters
  | withCall => exact .caller
  | withComputed => exact .computed
  | _ => contradiction

namespace CProgram

/-- Concatenate translation units. Admission checks both requirements
on the resulting program. The host keeps its original entry. -/
def appendLibrary (host lib : CProgram.{u}) : CProgram.{u} :=
  { mods := host.mods ++ lib.mods, main := host.main, pool := host.pool ++ lib.pool
    requiresCost := fun t m => host.requiresCost t m ∧ lib.requiresCost t m }

theorem library_functions (p q : CProgram.{u}) :
    programFuncs (p.appendLibrary q) = programFuncs p ++ programFuncs q := by
  simp [appendLibrary,programFuncs]

theorem host_lookup (q : CProgram.{u}) {slot f} (found : programFindFunc p slot = some f) :
    programFindFunc (p.appendLibrary q) slot = some f := by
  unfold programFindFunc at *
  rw [library_functions,List.getElem?_append_left (List.getElem?_eq_some_iff.mp found).choose]
  exact found

theorem library_lookup (p q : CProgram.{u}) (slot : Nat) :
    programFindFunc (p.appendLibrary q) ((programFuncs p).length + slot) = programFindFunc q slot := by
  unfold programFindFunc
  rw [library_functions,List.getElem?_append_right (Nat.le_add_right _ _),Nat.add_sub_cancel_left]

private theorem fold_max (fs : List CFunc.{u}) (cost : CFunc.{u} → Nat) (a b : Nat) :
    fs.foldl (fun x f => max x (cost f)) (max a b) =
      max a (fs.foldl (fun x f => max x (cost f)) b) := by
  induction fs generalizing b with
  | nil => rfl
  | cons f fs ih => simp only [List.foldl_cons,Nat.max_assoc,ih]

/-- A program requirement observes the maximum declared bound over
definitions, including functions unreachable from the selected entry. -/
theorem library_costs (p q : CProgram.{u}) :
    programWorstTime (p.appendLibrary q) = (fun n => max (programWorstTime p n) (programWorstTime q n)) ∧
    programWorstMem (p.appendLibrary q) = (fun n => max (programWorstMem p n) (programWorstMem q n)) := by
  constructor <;> funext n
  · rw [programWorstTime,library_functions,List.foldl_append]
    simpa only [Nat.max_zero] using! fold_max (programFuncs q) (fun f => f.declaredTime n)
      (programWorstTime p n) 0
  · rw [programWorstMem,library_functions,List.foldl_append]
    simpa only [Nat.max_zero] using! fold_max (programFuncs q) (fun f => f.declaredMem n)
      (programWorstMem p n) 0

/-- Appending a library preserves the host's positions. The library's
references, however, are still absolute. Check exactly those bindings
and apply both program-wide requirements to the combined envelope. -/
theorem _root_.LeanC.ProgramMeetsSpec.appendLibrary_iff (host : ProgramMeetsSpec p) (lib : ProgramMeetsSpec q) :
    ProgramMeetsSpec (p.appendLibrary q) ↔
      (∀ s ∈ programCallsComputed q,
        programFindFunc (p.appendLibrary q) s.slot = programFindFunc q s.slot) ∧
      let t : StepCost := ⟨fun n => max (programWorstTime p n) (programWorstTime q n)⟩
      let m : CellCost := ⟨fun n => max (programWorstMem p n) (programWorstMem q n)⟩
      p.requiresCost t m ∧ q.requiresCost t m := by
  have members (g : CFunc.{u}) : g ∈ programFuncs (p.appendLibrary q) ↔
      g ∈ programFuncs p ∨ g ∈ programFuncs q := by rw [library_functions,List.mem_append]
  have fits := library_costs p q
  constructor
  · intro checked
    refine ⟨?_,?_⟩
    · intro s used
      obtain ⟨g,within,call⟩ := List.mem_flatMap.mp used
      exact ((lib.defined _ within).linked_iff (lib.linked g within)).mp
        (checked.linked g ((members g).mpr (.inr within))) s call
    · have cap := checked.cost
      rw [fits.1,fits.2] at cap
      exact cap
  rintro ⟨bind,cap⟩
  obtain ⟨_,entry⟩ := host.mainExists
  refine mkProgramMeetsSpec _ ⟨_,host_lookup q entry⟩ ?_ ?_ ?_ ?_ ?_
    (by simp only [appendLibrary,List.flatMap_append,host.layout,lib.layout])
  · intro g present
    exact ((members g).mp present).elim (host.defined g) (lib.defined g)
  · intro s used
    obtain ⟨g,within,call⟩ := List.mem_flatMap.mp used
    rcases (members g).mp within with left | right
    · obtain ⟨_,found,same,_⟩ := host.call_binding left call
      exact ⟨_,host_lookup q found,same⟩
    · have use : s ∈ programCallsComputed q := List.mem_flatMap.mpr ⟨g,right,call⟩
      obtain ⟨_,found,same⟩ := lib.callsResolve s use
      exact ⟨_,(bind s use).trans found,same⟩
  · intro slot used
    obtain ⟨g,within,nested⟩ := List.mem_flatMap.mp used
    rcases (members g).mp within with left | right
    · obtain ⟨_,found⟩ := host.nestedResolve _ (List.mem_flatMap.mpr ⟨g,left,nested⟩)
      exact ⟨_,host_lookup q found⟩
    · obtain ⟨_,found⟩ := lib.nestedResolve _ (List.mem_flatMap.mpr ⟨g,right,nested⟩)
      have old := (List.getElem?_eq_some_iff.mp found).choose
      have lt : slot < (programFuncs (p.appendLibrary q)).length := by
        rw [library_functions,List.length_append]
        omega
      exact ⟨_,List.getElem?_eq_getElem lt⟩
  · rw [fits.1,fits.2]
    exact cap
  · intro g present
    rcases (members g).mp present with left | right
    · apply ((host.defined g left).linked_iff (host.linked g left)).mpr
      intro s call
      obtain ⟨_,found,_⟩ := host.call_binding left call
      exact (host_lookup q found).trans found.symm
    · exact ((lib.defined g right).linked_iff (lib.linked g right)).mpr
        (fun s call => bind s (List.mem_flatMap.mpr ⟨g,right,call⟩))

/-- The scalar special case additionally preserves scalar bodies and empty pools. -/
theorem ScalarRegistry.appendLibrary_iff (host : p.ScalarRegistry) (lib : q.ScalarRegistry) :
    (p.appendLibrary q).ScalarRegistry ↔
      (∀ s ∈ programCallsComputed q,
        programFindFunc (p.appendLibrary q) s.slot = programFindFunc q s.slot) ∧
      let t : StepCost := ⟨fun n => max (programWorstTime p n) (programWorstTime q n)⟩
      let m : CellCost := ⟨fun n => max (programWorstMem p n) (programWorstMem q n)⟩
      p.requiresCost t m ∧ q.requiresCost t m := by
  rw [← host.spec.appendLibrary_iff lib.spec]
  refine ⟨fun h => h.spec,fun spec => ⟨spec,?_,?_,?_⟩⟩
  · intro g present
    rw [library_functions,List.mem_append] at present
    exact present.elim (host.bodies g) (lib.bodies g)
  · simp [appendLibrary,host.pool,lib.pool]
  · intro m present
    exact (List.mem_append.mp present).elim (host.modules m) (lib.modules m)

/-- Any resource model supplied by a caller gets the original function's
price at its new position. No extra constraint on that model is needed. -/
theorem library_price {R : Type} [CResourceType R] [CResource R] (base : SourceCharges R) (size : Nat)
    (lib : ProgramMeetsSpec q) (joined : ProgramMeetsSpec (p.appendLibrary q))
    {slot f} (found : programFindFunc q slot = some f) (scope : List Type) :
    (joined.prices base size).invoke scope
      ⟨(programFuncs p).length + slot,f.signature,f.declaredTime,f.declaredMem⟩ =
    (lib.prices base size).invoke scope ⟨slot,f.signature,f.declaredTime,f.declaredMem⟩ := by
  have moved := (library_lookup p q slot).trans found
  rw [joined.lookupPrice base size moved (lib.definition found),lib.lookupPrice base size found (lib.definition found)]

end CProgram
end LeanC
