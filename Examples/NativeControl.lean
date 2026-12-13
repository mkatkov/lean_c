import Examples.SourceCall
import Examples.NativeAllocation
import LeanC.Native.Control

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Reuse the source proof for the entire input domain. -/
def guardedDelivery := guardedBody.deliver (fun _ => 32) .nil

theorem guarded_stored :
    guardedDelivery.val = (divisionReady.covered (fun _ => 32) .nil).deliver.val := rfl

theorem unguarded_no_code (ctx : Scope) (f : Input → Int) :
    ¬ ∃ code, I32Correct ctx quotient.toExpr bindings f code := by
  rintro ⟨_,h⟩
  exact unguarded_rejected ctx f h.defined

theorem fresh (n : Input) : Control.Fresh (tempId 1) (bindings n) := by
  intro i z h
  change (if i = 0 then some (n.val : Int) else none) = some z at h
  split at h
  · subst i; decide
  · contradiction

/-- Two transitions at zero, three otherwise. The original temporary, memory
and continuation are preserved, and every run of that length agrees. -/
theorem guarded_exact (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge (tests n + 1)
      (.State fn guardedDelivery.val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (result n)) le) m := by
  have cert := divisionReady.correct
  have run := cert.execute (guarded_source n) (fresh n) (inputs_match n init)
  exact (run.2.2.2 xi ge fn k e m).exact tr last

/-- Extract the delivered assignment's result without reconstructing the
guard or proving individual Clight instructions. -/
theorem guarded_behavior (n : Input) (xi : ExternalCalls) (ge : genv)
    (fn : function) (k : cont) (e : env) (m : CompCert4Lean.Common.Memory.mem) :
    let le := (guardedBody.bindings n).temps 1
    let start := state.State fn guardedDelivery.val k e le m
    Resource.Total xi ge start fun xs last =>
      last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (result n)) le) m ∧
      Resource.events xs = E0 ∧ Resource.Budget start xs last 3 0 0 := by
  obtain ⟨_,_,init,all⟩ := guardedDelivery.property.behavior
    (params := CVarScope.cons CInt32Type .nil) .mk n
  apply Resource.Total.weaken (all init xi ge fn k e m)
  rintro xs last ⟨⟨v,obs,done⟩,quiet,_,bounds,_⟩
  rw [obs.2.1] at done
  exact ⟨done,quiet,bounds⟩

end Examples.NativeControl

namespace Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem fresh (n : Input) : Control.FreshFor (tempId 1) (bindings n) := by
  intro i kind x h
  unfold bindings at h
  split at h
  · subst i; decide
  · contradiction

def exported := (prepared.covered (fun _ => 64) .nil).deliver

/-- Every nonzero U64, including 2^32, keeps its high bits in the result.
Zero selects the conversion of signed -1. Both paths take two transitions. -/
theorem selected_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge 2 (.State fn exported.val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (intValue .u64 (result n)) le) m :=
  (prepared.correct.executeIn (selected n) (fresh n) init).2.2.2 xi ge fn k e m |>.exact tr last

def guardedCode := (wideDivisionReady.covered (fun _ => 64) .nil).deliver

/-- The unreachable operand is legal in the disjunction. Even restricting
a valid certificate to its empty input family cannot yield a delivery. -/
def skippedCode := (skippedReady.covered (fun _ => 64) .nil).deliver

theorem no_dead_export :
    let c := (skippedReady.assign (fun _ => 64) .nil).atInputs (fun i : Unreachable => i.val)
    ¬ ∃ code, c.Delivered c.entry c.steps c.space .nil c.time c.cells code := by
  intro c
  exact c.no_empty_delivery unreachable _ _ _ _ _ _

theorem skipped_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) :
    Control.Result (bindings n) .s32 1 1 (tempId 1) skippedCode.val le :=
  skippedReady.correct.executeIn (skipped_source n) (fresh n) init

theorem promoted_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) :
    Control.Result (bindings n) .s32 255 1 (tempId 1) promotedReady.lower le :=
  promotedReady.correct.executeIn (byte_result n) (fresh n) init

end Examples.NativeControl.Wide

namespace Examples.BodyAdmission
open LeanC LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def delivered := safeBody.deliver (fun _ => 0) .nil

theorem skipped_exact {le : temp_env} :
    Control.Result (fun _ => none) .s32 0 1 (tempId 0) delivered.val le := by
  have h : Control.EvalIn (fun _ => none) skipped 0 1 :=
    .andSkip (.i32 (src := I32Bindings.empty) (.literal rfl) (by intro _ _ e; cases e))
  exact ready.correct.executeIn h (by intro _ _ _ e; cases e) (by intro _ _ _ e; cases e)

namespace Registry
open LeanC.Native.Resource
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)

def firstImage := first.deliver
def lastImage := admitted.deliver

theorem same_definitions : firstImage.val.prog_defs = lastImage.val.prog_defs := rfl

theorem different_entry : firstImage.val.prog_main ≠ lastImage.val.prog_main := by
  intro same
  exact (by decide : (0 : Nat) ≠ 2) (Static.poolId_injective (slots := 0) same)

/-- The original control tree supplies both consumers. Only the standalone
assignment needs the fresh temporary. -/
theorem same_assignment :
    delivered.val = skipped.emit (.Sset (tempId 0) ·) ∧
    safeBody.closedFunction.fn_body = skipped.emit (fun a => .Sreturn (some a)) ∧
    safeBody.closedFunction.fn_temps = [] := ⟨rfl,rfl,rfl⟩

/-- The installed scalar is the complete function delivered to a caller.
No assignment or temporary is added by the linker. -/
theorem scalar_installed :
    Resolves (globalenv lastImage.val) empty_env (Static.poolId 0 2)
      (.Internal (IntegerCall.deliverScalar (ks := []) (vs := fun _ j => Fin.elim0 j) scalar
        (scalar.prepare limits.forReturn)).val) [] (intType .s32) :=
  (lastImage.property.installed (slot := 2) (params := .nil) (proto := .mk)
    (body := entryBody) rfl).2.1

theorem float_installed :
    Resolves (globalenv lastImage.val) empty_env (Static.poolId 0 1) (.Internal floatBody.closedFunction)
      [] (floatType .binary64) :=
  (lastImage.property.installed (slot := 1) (params := .nil) (proto := .mk)
    (body := floatBody) rfl).2.1

/-- The two registries differ only in which declared position starts
execution. The prototype alone would not distinguish their results. -/
theorem exits (xi : ExternalCalls) (tr r) :
    ((∃ s n last, initial_state firstImage.val s ∧
      starN (step1 xi) (globalenv firstImage.val) n s tr last ∧ final_state last r) ↔
      tr = E0 ∧ r = word 0) ∧
    ((∃ s n last, initial_state lastImage.val s ∧
      starN (step1 xi) (globalenv lastImage.val) n s tr last ∧ final_state last r) ↔
      tr = E0 ∧ r = word 37) :=
  ⟨firstImage.property.returns_iff () xi tr r,lastImage.property.returns_iff () xi tr r⟩

theorem all_starts (xi : ExternalCalls) {s : state} (start : initial_state lastImage.val s) :
    Total xi (globalenv lastImage.val) s fun xs last =>
      final_state last (word 37) ∧ events xs = E0 ∧ memoryOf last = memoryOf s ∧
      Budget s xs last 2 0 0 := by
  apply Total.weaken (lastImage.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,same,_,bounds,_⟩
  exact ⟨done,quiet,same,bounds⟩

open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Lib.Maps

def guardedStatement := (guarded_call.covered (fun _ => 0) .nil).deliver
def scalarStatement := (scalar_call.covered (fun _ => 0) .nil).deliver
def floatStatement := (float_call.covered (fun _ => 0) .nil).deliver

/-- Same prototype, different slots. The library supplies linkage and the
callee theorem even for the non-entry functions. -/
theorem calls (xi : ExternalCalls) (fn : function) (k : cont) (le : temp_env) (m : mem) :
    let runs := fun (code : statement) (z : Int) (steps : Nat) =>
      let start := state.State fn code k empty_env le m
      Total xi (globalenv lastImage.val) start fun xs last =>
        last = .State fn .Sskip k empty_env (PTree.set (tempId 0) (represent z) le) m ∧
        events xs = E0 ∧ Budget start xs last steps 0 0
    runs guardedStatement.val 0 6 ∧ runs scalarStatement.val 37 4 := by
  constructor
  · apply Total.weaken (guarded_call.execution (fun _ => 0) .nil standard_tick () xi fn k le m)
    rintro xs last ⟨⟨_,obs,done⟩,quiet,bounds,_⟩
    rw [obs.2.1] at done
    exact ⟨done,quiet,bounds⟩
  · apply Total.weaken (scalar_call.execution (fun _ => 0) .nil standard_tick () xi fn k le m)
    rintro xs last ⟨⟨_,obs,done⟩,quiet,bounds,_⟩
    rw [obs.2.1] at done
    exact ⟨done,quiet,bounds⟩

theorem float_result (xi : ExternalCalls) (fn : function) (k : cont) (le : temp_env) (m : mem) :
    let start := state.State fn floatStatement.val k empty_env le m
    Total xi (globalenv lastImage.val) start fun xs last =>
      (∃ v, ScalarResult floatBody.decl (floatBody.decl.observe (floatBody.value ())) v ∧
        last = .State fn .Sskip k empty_env (PTree.set (tempId 0) v le) m) ∧
      events xs = E0 ∧ Budget start xs last 4 0 0 := by
  apply Total.weaken (float_call.execution (fun _ => 0) .nil standard_tick () xi fn k le m)
  exact fun _ _ run => ⟨run.1,run.2.1,run.2.2.1⟩

namespace Stored

def byGuard := guardEntry.deliver
def byScalar := scalarEntry.deliver

/-- Instantiating the uniform result theorem requires no execution
argument from either client. The new main keeps the old slot numbers. -/
theorem exits (xi : ExternalCalls) (tr r) :
    ((∃ s n last, initial_state byGuard.val s ∧
      starN (step1 xi) (globalenv byGuard.val) n s tr last ∧ final_state last r) ↔
        tr = E0 ∧ r = word 0) ∧
    ((∃ s n last, initial_state byScalar.val s ∧
      starN (step1 xi) (globalenv byScalar.val) n s tr last ∧ final_state last r) ↔
        tr = E0 ∧ r = word 37) :=
  ⟨byGuard.property.returns_iff () xi tr r,byScalar.property.returns_iff () xi tr r⟩

theorem same_call :
    guardEntry.fn.fn_body = .Ssequence guardedStatement.val
      (.Sreturn (some (.Etempvar (tempId 0) (intType .s32)))) ∧
    scalarEntry.fn.fn_body = .Ssequence scalarStatement.val
      (.Sreturn (some (.Etempvar (tempId 0) (intType .s32)))) :=
  ⟨guardEntry.statement_eq (fun _ => 0) .nil, scalarEntry.statement_eq (fun _ => 0) .nil⟩

def byFloat := floatCall.returning float_storable

theorem float_returns (xi : ExternalCalls) (k : cont) (m : mem) :
    ∃ v, ScalarResult floatBody.decl (floatBody.decl.observe (floatBody.value ())) v ∧
      Silent xi (globalenv registry.linked) 8 (.Callstate (.Internal byFloat.val) [] k m)
        (.Returnstate v (call_cont k) m) := by
  obtain ⟨n,bound,v,result,run⟩ := byFloat.property.2.2.2 () xi k m
  have eq : n = 0 := Nat.eq_zero_of_le_zero bound
  subst n
  exact ⟨v,result,run⟩

theorem preserves (xi : ExternalCalls) {s : state} (start : initial_state byGuard.val s) :
    Total xi (globalenv byGuard.val) s fun xs last =>
      final_state last (word 0) ∧ events xs = E0 ∧ memoryOf last = memoryOf s ∧
      (∀ x ∈ xs, memoryOf x.2 = memoryOf s) ∧ Budget s xs last 10 0 0 := by
  apply Total.weaken (byGuard.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,same,unchanged,bounds,_⟩
  exact ⟨done,quiet,same,unchanged,bounds⟩

/-- Dispatch from slot 4 to slot 3, then to the guarded expression at
slot 0. No linkage or execution argument is required from this client. -/
def byChain := fiveReady.deliver outer

theorem chain_exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state byChain.val s ∧
      starN (step1 xi) (globalenv byChain.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 0 :=
  byChain.property.returns_iff () xi tr r

theorem one_call_at_head :
    outer.fn.fn_body = .Ssequence
      (callCode (some (tempId 0)) (Static.poolId 0 3) [] (intType .s32) [])
      (.Sreturn (some (.Etempvar (tempId 0) (intType .s32)))) := rfl

namespace Arithmetic

/-- The library builds the image, resolves all three uses, and proves the
subtraction over the two widened operands. -/
def delivered := checked.deliverInteger ready

theorem exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 74 :=
  delivered.property.returns_iff () xi tr r

theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s fun xs last =>
      final_state last (word 74) ∧ events xs = E0 ∧ memoryOf last = memoryOf s ∧
      (∀ x ∈ xs, memoryOf x.2 = memoryOf s) ∧ Budget s xs last 28 0 0 := by
  apply Total.weaken (delivered.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,same,unchanged,bounds,_⟩
  exact ⟨done,quiet,same,unchanged,bounds⟩

/-- Adding the dispatch-and-return limit changes no instruction. -/
theorem same_code :
    (installed.appendInteger _ countedReady).linked = delivered.val := rfl

theorem registers : ready.fn.fn_temps =
    [(tempId 0,intType .s32),(tempId 1,intType .s32),(tempId 2,intType .s32)] := rfl

/-- The entry contains two calls. Each use of the compound body runs its
own frame, including its three calls. -/
def twiceDelivered := sixReady.deliverInteger twiceReady

/-- Existence and uniqueness of the delivered image have the same
threshold as the source proof, including the enclosing return. -/
theorem twice_delivery_iff (work : Nat) :
    let tree := twice (budget work)
    (∃ (admitted : tree.Prepared)
      (registry : (five.addEntry (.withInteger tree admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      registry.ImplementsInteger admitted code ∧
        ∀ other, registry.ImplementsInteger admitted other → other = code) ↔ 40 ≤ work := by
  intro tree
  have scope : ((programFuncs five).map CFunc.signature).length ≤ (programFuncs five).length :=
    Nat.le_of_eq (List.length_map _)
  refine (fiveReady.integerDelivery_iff tree scope).trans
    ((fiveReady.integerAdmission tree scope).symm.trans ?_)
  constructor
  · rintro ⟨admitted,_⟩
    exact (twice_iff work).mp admitted
  · intro fits
    have admitted := (twice_iff work).mpr fits
    exact ⟨admitted,fiveReady.appendInteger _ admitted⟩

theorem twice_exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state twiceDelivered.val s ∧
      starN (step1 xi) (globalenv twiceDelivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 148 :=
  twiceDelivered.property.returns_iff () xi tr r

theorem twice_runs (xi : ExternalCalls) {s : state} (start : initial_state twiceDelivered.val s) :
    Total xi (globalenv twiceDelivered.val) s fun xs last =>
      final_state last (word 148) ∧ events xs = E0 ∧ memoryOf last = memoryOf s ∧
      (∀ x ∈ xs, memoryOf x.2 = memoryOf s) ∧ Budget s xs last 66 0 0 := by
  apply Total.weaken (twiceDelivered.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,same,unchanged,bounds,_⟩
  exact ⟨done,quiet,same,unchanged,bounds⟩

theorem twice_code :
    (fiveReady.appendInteger _ extraReady).linked = twiceDelivered.val ∧
    twiceReady.fn.fn_temps = [(tempId 0,intType .s32),(tempId 1,intType .s32)] := ⟨rfl,rfl⟩

/-- The same library theorem covers calls inside the test and both
branches, including the unreachable division. -/
def controlled := controlChecked.deliverInteger controlReady

theorem control_exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state controlled.val s ∧
      starN (step1 xi) (globalenv controlled.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 74 :=
  controlled.property.returns_iff () xi tr r

/-- Both arms are present in the function. The last call appears once.
The three remaining temporaries store the results of the decisions. -/
theorem control_sites :
    CExpr.ComputesInt.directCalls controlReady.fn.fn_body =
      some ([0,2,0,2,2,4,2].map (Static.poolId 0)) ∧
    (guardedSum 40 21).decisions = 3 ∧ controlReady.fn.fn_temps.length = 10 :=
  ⟨controlReady.call_sites,rfl,rfl⟩

theorem control_runs (xi : ExternalCalls) {s : state} (start : initial_state controlled.val s) :
    Total xi (globalenv controlled.val) s fun xs last =>
      final_state last (word 74) ∧ events xs = E0 ∧ memoryOf last = memoryOf s ∧
      (∀ x ∈ xs, memoryOf x.2 = memoryOf s) ∧ Budget s xs last 82 0 0 := by
  apply Total.weaken (controlled.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,same,unchanged,bounds,_⟩
  exact ⟨done,quiet,same,unchanged,bounds⟩

end Arithmetic

end Stored

end Registry


end Examples.BodyAdmission
