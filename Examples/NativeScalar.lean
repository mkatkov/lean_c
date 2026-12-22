import Examples.NativeControl
import LeanC.Native.FloatControl
import LeanC.Native.IntegerCall

namespace Examples.NativeScalar
open Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Native LeanC.Clight.IntegerModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The actual exported code produces exactly 0.5 for even inputs and
1.0 for odd inputs, independently of the initial memory. -/
theorem mixed_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) ge e m :
    ExactValue ge e le m checked.prepareConstant.lower (floatValue .binary64 (expected n)) := by
  obtain ⟨bits, rep, run⟩ := checked.prepareConstant.correct.evaluate n
  have eq : expected n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  rw [eq]
  exact run init

open LeanC.Native.Resource
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps

/-- The source theorem supplies all obligations for code production. -/
def guardedAssignment := guardReady.assign (fun _ => 64) .nil

def guardedBits (n : Input) : BitVec BinaryFloatFormat.binary64.width :=
  if n.val % 2 = 0 then 0x4000000000000000 else 0x3ff0000000000000

/-- All U64 inputs produce exactly 2.0 for even n or 1.0 for odd n. -/
theorem guarded_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le)
    xi ge fn k e m :
    Total xi ge (.State fn guardedAssignment.code k e le m) fun xs last =>
      events xs = E0 ∧ last = .State fn .Sskip k e
        (PTree.set (tempId 1) (floatValue .binary64 (guardedBits n)) le) m := by
  apply (guardedAssignment.guarantees n xi ge fn k e le m (IntegerBindings.restrict init _)).weaken
  intro xs last run
  obtain ⟨out,after,rfl,⟨silent,rfl,v,obs,rfl⟩,_⟩ := run.1
  have sourceBits : guardedValue n = .bitPattern (guardedBits n).toNat := by
    unfold guardedValue guardedBits
    split <;> rfl
  change ScalarResult (.floating .binary64) (.floatResult (guardedValue n)) v at obs
  rw [sourceBits] at obs
  obtain ⟨bits,rep,read⟩ := obs
  have eq : guardedBits n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  rw [eq,← observe_float.mp read]
  exact ⟨silent,rfl⟩

/-- Delivery needs only the source construction. Its result is the
expression whose bits are specified by `mixed_exact`. -/
def mixedDelivery := (CFunc.Body.scalar return_ready).deliver (fun _ => 64) .nil

theorem mixed_delivered :
    mixedDelivery.val = .Sset (tempId 1) (certifyScalarExpr checked checked.prepareConstant).val :=
  rfl

theorem guarded_stored :
    (guardBody.deliver (fun _ => 64) .nil).val = guardedAssignment.code :=
  rfl

open LeanC.Native.IntegerCall LeanC.Native.Parameters
open CompCert4Lean.Common.Memory

/-- The same checked expression now reads a real parameter in a frame. -/
def mixedFunction := deliverScalar returning return_ready

theorem mixed_return (n : Input) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (g : genv) (m : mem) (size : Nat) :
    Returns standard (costsFor 8) size xi g (.Internal mixedFunction.val) [intValue .u64 n.val] m
      (fun tr v after => tr = E0 ∧ v = floatValue .binary64 (expected n) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  intro k h
  have run := mixedFunction.property.returns n xi g m size k h
  have eqArg : actuals (bindingsFor (inputs n) 0) = [intValue .u64 n.val] := by
    change [intValue .u64 (convertInt .u64 n.val)] = _
    rw [convert_preserves n.property]
  rw [eqArg] at run
  apply Total.weaken run
  rintro xs last ⟨⟨v,after,done,quiet,⟨bits,rep,read⟩,_,same⟩,bound⟩
  have eq : expected n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  exact ⟨⟨v,after,done,quiet,by rw [eq]; exact observe_float.mp read,same⟩,bound⟩

def mixedCall :=
  (scalar_covered (fun _ => 64) .nil actual_ready returning return_ready ref call_ready (fun _ => True.intro) (tempId 2)).deliver

/-- The verified callable definition is the very one used by the caller.
A concrete memory and a resolution witness come from mixedFunction.property.installed. -/
theorem mixed_call (n : Input) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    {g e le} (f : function) (c : cont) (m : mem)
    (link : Resolves g e (tempId 2) (.Internal mixedFunction.val) [intType .u64] (floatType .binary64))
    (matched : IntegerMatches ((bindings n).inScope slots) le) :
    let start := state.State f mixedCall.val c e le m
    Total xi g start fun xs last =>
      (∃ final after, last = .State f .Sskip c e final after ∧
        PTree.get (tempId 2) final = some (floatValue .binary64 (expected n)) ∧
        (∀ j, j ≠ tempId 2 → PTree.get j final = PTree.get j le) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) ∧
      events xs = E0 ∧ Budget start xs last 7 8 0 := by
  intro start
  apply Total.weaken (scalar_implements (ctx := callerLimits 15 1) (fun _ => 64) Rules.nil actual_ready returning return_ready
    ref call_ready (fun _ => True.intro) (tempId 2) standard_tick n xi f c m link matched)
  rintro xs last ⟨⟨_,_,done,held,other,kept⟩,silent,cost,_⟩
  have bits := scalar_stored (d := .floating .binary64) (x := .bitPattern (expected n).toNat)
    (v := floatValue .binary64 (expected n)) ⟨expected n,rfl,observe_float.mpr rfl⟩
  exact ⟨⟨_,_,done,held.trans (congrArg some bits.symm),other,kept⟩,silent,cost⟩

namespace MixedFrame

def delivered := deliverParameters body ready

theorem signature :
    delivered.val.fn_params =
      [(tempId 0,floatType .binary32),(tempId 1,intType .u8),
       (tempId 2,floatType .binary64),(tempId 3,intType .u16)] ∧
    delivered.val.fn_return = intType .s32 ∧ frameSize id decls = 15 :=
  ⟨rfl,rfl,rfl⟩

theorem delivery_iff (work cells : Nat) :
    (∃ (h : body.Prepared (limits work cells).forReturn) (fn : function),
      ParameterImplementation body h fn ∧ ∀ other, ParameterImplementation body h other → other = fn) ↔
      11 ≤ work ∧ 4 ≤ cells :=
  (parameter_delivery_iff body _).trans (admission work cells)

/-- The library supplies the frame, expression and return proof for all
tuples, including NaN inputs and every value of the unused parameter. -/
theorem executes (i : Inputs) (xi : CompCert4Lean.Common.ExternalCalls.ExternalCalls)
    (g : genv) (m : mem) (size : Nat) :
    Returns standard (costsFor 15) size xi g (.Internal delivered.val)
      (actuals (frameBindings id i 0)) m
      (fun tr v after => tr = E0 ∧ ScalarResult (.integer (.fixed .s32)) (.integerResult (result i)) v ∧
        v = intValue .s32 (convertInt .s32 (result i)) ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) :=
  delivered.property.returns i xi g m size

end MixedFrame

namespace Registry
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs

/-- Link the old caller to the actual stored function at its typed slot. -/
def call := installed.deliverScalarCall (fun _ => 64) .nil actual_ready returning return_ready ref

def countedCall :=
  installed.deliverScalarCall (fun _ => 64) .nil counted_argument returning return_ready ref
    (accounted := covered_price 15 1 2)

theorem same_statement : call.val = mixedCall.val ∧ countedCall.val = call.val := ⟨rfl,rfl⟩

/-- Each input has a matching state in the same initialized image.
The library discharges the linkage premise of the original caller. -/
theorem run (n : Input) :
    ∃ m le, Genv.init_mem (Static.image installed.linked) = some m ∧
      IntegerMatches ((bindings n).inScope slots) le ∧
      ∀ (xi : ExternalCalls) (f : function) (c : cont),
      let start := state.State f call.val c empty_env le m
      Total xi (globalenv installed.linked) start fun xs last =>
        (∃ final after, last = .State f .Sskip c empty_env final after ∧
          PTree.get (tempId 2) final = some (floatValue .binary64 (expected n)) ∧
          (∀ j, j ≠ tempId 2 → PTree.get j final = PTree.get j le) ∧
          Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) ∧
        events xs = E0 ∧ Budget start xs last 7 8 0 := by
  obtain ⟨m,init,all⟩ := call.property.2.1
  obtain ⟨le,matched,entry⟩ := all n
  exact ⟨m,le,init,matched,fun xi f c => mixed_call n xi f c m entry.1 matched⟩

/-- The compiler keeps both parameters even when the second is unused. -/
theorem both_formals :
    Resolves (globalenv installed.linked) empty_env (Static.poolId 0 2)
      (.Internal (functionFor IntegerSum.body)) [intType .u8,intType .u16] (intType .s32) ∧
    Resolves (globalenv installed.linked) empty_env (Static.poolId 0 3)
      (.Internal (functionFor first)) [intType .u8,intType .u16] (intType .s32) ∧
    parameterBytes IntegerSum.Kinds = 3 :=
  ⟨(installed.scalarAt IntegerSum.body.scalar IntegerSum.ready 2).1,
    (installed.scalarAt first.scalar firstReady 3).1,rfl⟩

def original := installed.deliver (.base (body := BodyAdmission.Registry.entryBody))

theorem entry_preserved (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state original.val s ∧
      starN (step1 xi) (globalenv original.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 37 :=
  original.property.returns_iff () xi tr r

namespace Frames

/-- This is the entry selected at startup. Its argument computations
finish before their enclosing calls, and the addition follows the join. -/
def delivered := checked.deliverInteger ready

theorem exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 74 :=
  delivered.property.returns_iff () xi tr r

theorem order :
    CExpr.ComputesScalar.directCalls ready.fn.fn_body =
      some ([1,0,1,2,1].map (Static.poolId 0)) ∧ ready.fn.fn_temps.length = 6 :=
  ⟨ready.call_sites,rfl⟩

theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s fun xs last =>
      final_state last (word 74) ∧ events xs = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last) ∧
      Budget s xs last 36 8 0 := by
  apply Total.weaken (delivered.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,old,budget,_⟩
  exact ⟨done,quiet,old,budget⟩

/-- The three source requirements characterize existence of a unique
installed program, including all the nested arguments. -/
theorem delivery_iff (work cells cap : Nat) :
    let tree := sum work cells cap
    (∃ (admitted : tree.Prepared)
      (registry : (prior.addEntry (.withComputed tree admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      registry.ImplementsInteger admitted code ∧
        ∀ other, registry.ImplementsInteger admitted other → other = code) ↔
      23 ≤ work ∧ 1 ≤ cells ∧ 11 ≤ cap := by
  intro tree
  exact (installed.integerDelivery_prepared tree (fun h => installed.appendComputed _ h)).trans
    (admission work cells cap)

def gatedCode (enabled : Bool) := (gateChecked enabled).deliverInteger (gateReady enabled)

/-- Both programs have the same declarations. The new caller either
skips the call or resumes after all of the callee's frames are gone. -/
theorem gated_exits (enabled : Bool) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state (gatedCode enabled).val s ∧
      starN (step1 xi) (globalenv (gatedCode enabled).val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (if enabled then 1 else 0) := by
  cases enabled <;> exact (gatedCode _).property.returns_iff () xi tr r

end Frames

namespace Ordered

def delivered := checked.deliverInteger ready

/-- The left call returns 337, saved across the right call and then
converted to U8. The right call returns 44. The result is 81 + 44. -/
theorem exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 125 :=
  delivered.property.returns_iff () xi tr r

theorem order :
    CExpr.ComputesScalar.directCalls ready.fn.fn_body =
      some ([0,2,0,3,2].map (Static.poolId 0)) ∧ ready.fn.fn_temps.length = 5 :=
  ⟨ready.call_sites,rfl⟩

theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s fun xs last =>
      final_state last (word 125) ∧ events xs = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last) ∧
      Budget s xs last 32 3 0 := by
  apply Total.weaken (delivered.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,old,budget,_⟩
  exact ⟨done,quiet,old,budget⟩

theorem delivery_iff (work cells cap : Nat) :
    let proof := tree work cells cap
    (∃ (admitted : proof.Prepared)
      (registry : (prior.addEntry (.withComputed proof admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      registry.ImplementsInteger admitted code ∧
        ∀ other, registry.ImplementsInteger admitted other → other = code) ↔
      29 ≤ work ∧ 2 ≤ cells ∧ 11 ≤ cap := by
  intro proof
  exact (installed.integerDelivery_prepared proof (fun h => installed.appendComputed _ h)).trans
    (admission work cells cap)

end Ordered

namespace Floating

/-- The registry gives the exact bit pattern for the stored F32 return in
every caller. The result was negated and narrowed after the F64 call. -/
theorem helper_bits (xi : ExternalCalls) (k : cont) (m : mem) :
    ∃ final, CExpr.ComputesScalar.Run xi (globalenv installed.linked) 14 8
      (.Callstate (.Internal helperReady.fn) [] k m)
      (.Returnstate (floatValue .binary32 0xbf800000) (call_cont k) final) := by
  obtain ⟨v,final,obs,run⟩ := (installed.computedAt helperReady 2 rfl).2.2 () xi k m
  have eq := scalar_stored (d := .floating .binary32) (x := helper.result ()) obs
  rw [eq] at run
  exact ⟨final,run⟩

def delivered := checked.deliverInteger ready

theorem order :
    CExpr.ComputesScalar.directCalls helperReady.fn.fn_body = some ([0,1].map (Static.poolId 0)) ∧
    CExpr.ComputesScalar.directCalls ready.fn.fn_body = some ([2,2].map (Static.poolId 0)) :=
  ⟨helperReady.call_sites,ready.call_sites⟩

theorem exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (-1) :=
  delivered.property.returns_iff () xi tr r

theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s fun xs last =>
      final_state last (word (-1)) ∧ events xs = E0 ∧
      Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last) ∧
      Budget s xs last 38 8 0 := by
  apply Total.weaken (delivered.property.runs () xi s start).2
  rintro xs last ⟨done,quiet,old,budget,_⟩
  exact ⟨done,quiet,old,budget⟩

theorem delivery_iff (work cells cap : Nat) :
    let proof := tree work cells cap
    (∃ (admitted : proof.Prepared)
      (registry : (prior.addEntry (.withComputed proof admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      registry.ImplementsInteger admitted code ∧
        ∀ other, registry.ImplementsInteger admitted other → other = code) ↔
      44 ≤ work ∧ 1 ≤ cells ∧ 13 ≤ cap := by
  intro proof
  exact (installed.integerDelivery_prepared proof (fun h => installed.appendComputed _ h)).trans
    (admission work cells cap)

def guardedCode := guardedChecked.deliverInteger guardedReady

theorem guarded_exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state guardedCode.val s ∧
      starN (step1 xi) (globalenv guardedCode.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 7 :=
  guardedCode.property.returns_iff () xi tr r

namespace Pairs

def delivered := checked.deliverInteger ready
def nanCode := nanChecked.deliverInteger nanReady

theorem order :
    CExpr.ComputesScalar.directCalls ready.fn.fn_body = some ([2,3,3].map (Static.poolId 0)) ∧
    CExpr.ComputesScalar.directCalls nanReady.fn.fn_body = some ([2,2,2,2].map (Static.poolId 0)) :=
  ⟨ready.call_sites,nanReady.call_sites⟩

/-- Both examples use the library result directly. The first calls a
helper with a U64 parameter frame. The second uses no frame bytes. -/
theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s
      (CProgram.ClosedExpressions.ExitAt (budget registry registered 31 1 11) 1 32 8 s) :=
  (delivered.property.runs () xi s start).2

theorem nanRuns (xi : ExternalCalls) {s : state} (start : initial_state nanCode.val s) :
    Total xi (globalenv nanCode.val) s
      (CProgram.ClosedExpressions.ExitAt (budget withInfinity infinityInstalled 18 0 9) 1 26 0 s) :=
  (nanCode.property.runs () xi s start).2

theorem delivery_iff (work cells cap : Nat) :
    let proof := less work cells cap
    (∃ (admitted : proof.Prepared)
      (linked : (registry.addEntry (.withComputed proof admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      linked.ImplementsInteger admitted code ∧
        ∀ other, linked.ImplementsInteger admitted other → other = code) ↔
      31 ≤ work ∧ 1 ≤ cells ∧ 11 ≤ cap := by
  intro proof
  exact (registered.integerDelivery_prepared proof (fun h => registered.appendComputed _ h)).trans
    (admission work cells cap)

end Pairs

namespace Direct

def callingCode := callingChecked.deliverInteger callingReady
def directCode := directChecked.deliverInteger directReady

theorem calls :
    CExpr.ComputesScalar.directCalls callingReady.fn.fn_body = some [Static.poolId 0 0] ∧
    CExpr.ComputesScalar.directCalls directReady.fn.fn_body = some [] ∧
    (direct 10 1).integerTree = false :=
  ⟨callingReady.call_sites,directReady.call_sites,rfl⟩

theorem callingRuns (xi : ExternalCalls) {s : state} (start : initial_state callingCode.val s) :
    Total xi (globalenv callingCode.val) s
      (CProgram.ClosedExpressions.ExitAt (limits 12 3) 19 8 0 s) :=
  (callingCode.property.runs () xi s start).2

theorem directRuns (xi : ExternalCalls) {s : state} (start : initial_state directCode.val s) :
    Total xi (globalenv directCode.val) s
      (CProgram.ClosedExpressions.ExitAt (limits 10 1) 19 2 0 s) :=
  (directCode.property.runs () xi s start).2

theorem delivery_iff (work cap : Nat) :
    let proof := calling work cap
    (∃ (admitted : proof.Prepared)
      (linked : (prior.addEntry (.withComputed proof admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      linked.ImplementsInteger admitted code ∧
        ∀ other, linked.ImplementsInteger admitted other → other = code) ↔
      12 ≤ work ∧ 3 ≤ cap := by
  intro proof
  exact (installed.integerDelivery_prepared proof (fun h => installed.appendComputed _ h)).trans
    (calling_iff work cap)

end Direct

namespace Mixed

def delivered := checked.deliverInteger ready

open CompCert4Lean.Common.AST (ident globdef) in
theorem installedBody :
    registry.main = before.main ∧
    registered.definitions = beforeReady.definitions ++
      ([(Static.poolId 0 3,.Gfun (.Internal MixedFrame.delivered.val))] :
        List (ident × globdef fundef CompCert4Lean.Cfrontend.Ctypes.type)) :=
  beforeReady.appendParameters_eq MixedFrame.body MixedFrame.ready registered

/-- The Clight call sites in the entry preserve operand order, including
the final call that supplies the unused U16. -/
theorem order :
    CExpr.ComputesScalar.directCalls ready.fn.fn_body = some ([2,0,0,0,3].map (Static.poolId 0)) :=
  ready.call_sites

theorem runs (xi : ExternalCalls) {s : state} (start : initial_state delivered.val s) :
    Total xi (globalenv delivered.val) s
      (CProgram.ClosedExpressions.ExitAt (limits 42 4 15) 1 44 15 s) :=
  (delivered.property.runs () xi s start).2

theorem exits (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word 1 :=
  delivered.property.returns_iff () xi tr r

theorem delivery_iff (work cells cap : Nat) :
    let proof := comparison work cells cap
    (∃ (admitted : proof.Prepared)
      (linked : (registry.addEntry (.withComputed proof admitted)).ScalarRegistry)
      (code : CompCert4Lean.Cfrontend.Clight.program),
      linked.ImplementsInteger admitted code ∧
        ∀ other, linked.ImplementsInteger admitted other → other = code) ↔
      42 ≤ work ∧ 4 ≤ cells ∧ 15 ≤ cap := by
  intro proof
  exact (registered.integerDelivery_prepared proof (fun h => registered.appendComputed _ h)).trans
    (admission work cells cap)

end Mixed

end Floating

end Registry

end Examples.NativeScalar
