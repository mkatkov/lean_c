import LeanC.Construction
import Examples.NativeShortCircuit

namespace Examples.NativeVolatile
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def prototype : CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type := .mk
def symbols (name : String) := if name = "sample" then some (tempId 5) else none

theorem named : Names symbols "sample" (tempId 5) := by
  refine ⟨rfl,?_⟩
  intro other h
  unfold symbols at h
  split at h
  · assumption
  · contradiction

theorem Observation.range {tr : trace} {z : Int} (obs : Observation tr z) : InRange .s32 z := by
  obtain ⟨_,inputs,_⟩ := obs
  cases inputs with
  | off => decide
  | on => exact convert_range _ _

/-- The source contract charges the conditional, the assignment and
the returned temporary. The statement sequence uses a leaf contract
because CFunc.withBody currently models a single expression. -/
def sampleContract : CFunc.{0} :=
  let result := selected.term.expr
  let work := CResource.seqCombine choose.time
    (CResource.seqCombine write.time (returnTime (exprTimeCost result)))
  let cells := CResource.seqCombine choose.cells
    (CResource.seqCombine write.cells (returnMem (exprMemCost result)))
  mkLeafFunc "sample" work.val cells.val

def sampleWith (symbols : String → Option CompCert4Lean.Common.AST.ident)
    (named : Names symbols "sample" (tempId 5)) (dst : Nat) := certifyNullaryIn (resources := sourceResources) (ctx 0) rules size symbols sampleContract
  (tempId 5) (tempId dst) prototype (.Internal fn) named rfl fnCost (ctx 3).store
  (fun _ _ g m => Ready g empty_env m) (fun _ => fnPost) (fun _ => tick)
  (fun _ xi _ _ ready => fn_returns xi ready)
  (by rintro _ _ _ _ _ ⟨_,z,obs,rfl⟩; exact ⟨z,obs.range,rfl⟩)

def sample := sampleWith symbols named

abbrev callCtx := invocationContext (ctx 0) rules (ctx 3).store
abbrev expense := withExtras (sample 6).bounds callCtx.store

theorem linked : Resolves ge empty_env (tempId 5) (.Internal fn) [] (intType .s32) :=
  ⟨rfl,rfl,tempId 3,rfl,rfl⟩

theorem source_cost (dst n : Nat) :
    choose.time.val n = 5 ∧ write.time.val n = 3 ∧
    (sample dst).time.val n = 11 ∧ (sample dst).cells.val n = 0 := ⟨rfl,rfl,rfl,rfl⟩

theorem sample_cost (dst : Nat) : (sample dst).steps.val 32 = 14 ∧
    (sample dst).space.peak.val 32 = 0 ∧ (sample dst).space.retained.val 32 = 0 ∧
    (callCtx.store.get .head).count = 3 := ⟨rfl,rfl,rfl,rfl⟩

def sampled (dst : Nat) (le : temp_env) (m : mem) : Post := fun tr le' after =>
  after = m ∧ ∃ z, Observation tr z ∧ le' = PTree.set (tempId dst) (intValue .s32 z) le

theorem sample_run {m : mem} (ready : Ready ge empty_env m) (dst : Nat) (xi : ExternalCalls)
    (caller : function) (k : cont) (le : temp_env) :
    Executes (required rules) expense 32 xi ge caller k empty_env le m (sample dst).code (sampled dst le m) := by
  apply Total.weaken ((sample dst).execute () xi ge caller k empty_env le m ⟨linked,ready⟩)
  rintro xs last ⟨⟨_,_,eq,z,range,⟨same,w,obs,valEq⟩,rfl⟩,cost⟩
  exact ⟨⟨_,_,eq,same,w,obs,congrArg (fun v => PTree.set (tempId dst) v le) valEq⟩,cost⟩


/-- Execute two linked calls in order. Keep the first result safe from
the second call, even though each callee reuses its own local slots. -/
def twice := certifyWideSumIn (resources := sourceResources) (ctx 0) rules (lc := callCtx.store) (rc := callCtx.store)
  (tempId 6) (tempId 7) (tempId 8) (size := size) (fun _ => tick) (sample 6) (sample 7)
  (returned.delivers .s32 _ _) (returned.delivers .s32 _ _)
  (by
    rintro i le m tr last after x ⟨_,_,_,rfl⟩ held
    exact ⟨held.1,(PTree.gso _ _ (show tempId 6 ≠ tempId 7 by decide)).trans held.2⟩)

theorem twice_work (n : Nat) : twice.time.val n = 25 ∧ twice.cells.val n = 0 := ⟨rfl,rfl⟩

theorem twice_cost : twice.steps.val 32 = 33 ∧ twice.space.peak.val 32 = 0 ∧
    twice.space.retained.val 32 = 0 ∧
    ((WideSum.context (ctx 0) rules callCtx.store callCtx.store).store.get .head).count = 6 :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem result_observed {m after : mem} {tr : trace} {z : Int}
    (range : InRange .s32 z) (h : fnPost m tr (intValue .s32 z) after) :
    after = m ∧ Observation tr z := by
  obtain ⟨same,w,obs,eq⟩ := h
  have read := observe_int range
  have valEq : intValue .s32 z = intValue .s32 w := eq
  rw [valEq,observe_int obs.range] at read
  exact ⟨same,Option.some.inj read ▸ obs⟩

theorem twice_run {g : genv} {m : mem} (ready : Ready g empty_env m)
    (resolved : Resolves g empty_env (tempId 5) (.Internal fn) [] (intType .s32)) (xi : ExternalCalls)
    (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller twice.code k empty_env le m
    Total xi g start fun xs last =>
      (∃ first rest x y le', Observation first x ∧ Observation rest y ∧ events xs = Eapp first rest ∧
        last = .State caller .Sskip k empty_env le' m ∧ HoldsInt le' (tempId 8) .s64 (x+y)) ∧
      Budget start xs last 33 0 0 ∧ (events xs).length ≤ 6 := by
  intro start
  apply Total.weaken (twice.guarantees () xi g caller k empty_env le m ⟨⟨resolved,ready⟩,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,first,mid,mem',x,rest,env',y,
      ⟨z,range,one,rfl⟩,hx,⟨w,valid,two,rfl⟩,hy,trEq,rfl⟩,budget,cap,_⟩
    have a := hx.unique (y := z) ⟨range,PTree.gss _ _ _⟩
    have b := hy.unique (y := w) ⟨valid,PTree.gss _ _ _⟩
    subst x
    subst y
    obtain ⟨rfl,obs⟩ := result_observed range one
    obtain ⟨rfl,obs'⟩ := result_observed valid two
    exact ⟨⟨first,rest,z,w,_,obs,obs',trEq,eq,
      ⟨WideSum.sum_range range valid,PTree.gss _ _ _⟩⟩,budget,cap⟩
  · rintro _ _ _ ⟨_,_,⟨rfl,_⟩,_⟩
    exact ⟨resolved,ready⟩


namespace Caller

def slots := [(tempId 6,intType .s32),(tempId 7,intType .s32),(tempId 8,intType .s64)]
def finish := statement.Sreturn (some (.Etempvar (tempId 8) (intType .s64)))
def main := Main.functionOf slots (.Ssequence twice.code finish)
def both : program :=
  ⟨[(tempId 0,.Gvar (Volatile.global signed.kind)),
    (tempId 1,.Gvar (Volatile.global signed.kind)),
    (tempId 2,.Gvar (Volatile.global byte.kind)),
    (tempId 5,.Gfun (.Internal fn)),
    (tempId 9,.Gfun (.Internal main))],
    [tempId 0,tempId 1,tempId 2,tempId 5,tempId 9],tempId 9,[],PTree.empty _,rfl⟩

abbrev envBoth := globalenv both
def entry (m : mem) := state.Callstate (.Internal main) [] .Kstop m

theorem initialized : ∃ m, initial_state both (entry m) ∧ Ready envBoth empty_env m := by
  obtain ⟨m,init⟩ := Volatile.init_exists both (by
    intro id v h
    simp [Static.image, both, CompCert4Lean.Cfrontend.Ctypes.program_of_program] at h
    rcases h with ⟨_,rfl⟩ | ⟨_,rfl⟩ | ⟨_,rfl⟩ | bad | bad
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨byte.kind,rfl⟩
    · cases bad
    · cases bad)
  have installed := @Volatile.initialized both
  exact ⟨m,.intro (tempId 4) _ _ init rfl rfl rfl,
    ⟨rfl,@installed (tempId 0) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 1) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 2) byte.kind m rfl init⟩⟩

theorem resolved : Resolves envBoth empty_env (tempId 5) (.Internal fn) [] (intType .s32) :=
  ⟨rfl,rfl,tempId 3,rfl,rfl⟩

/-- Wrong parameter lists, return types and definitions are ruled out
by the linked program, including for a caller with the same name map. -/
theorem signature_iff (fd : fundef) (args : List CompCert4Lean.Cfrontend.Ctypes.type)
    (ret : CompCert4Lean.Cfrontend.Ctypes.type) :
    Resolves envBoth empty_env (tempId 5) fd args ret ↔
    fd = .Internal fn ∧ args = [] ∧ ret = intType .s32 := by
  constructor
  · intro h
    exact h.unique resolved
  · rintro ⟨rfl,rfl,rfl⟩
    exact resolved

theorem setup (xi : ExternalCalls) (m : mem) :
    Silent xi envBoth 2 (entry m)
      (.State main twice.code (.Kseq finish .Kstop) empty_env (create_undef_temps slots) m) :=
  .next (Main.enter envBoth slots (.Ssequence twice.code finish) m xi) rfl
    (.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _))

theorem exit (xi : ExternalCalls) (m : mem) {le : temp_env} {z : Int}
    (held : HoldsInt le (tempId 8) .s64 z) :
    Silent xi envBoth 2 (.State main .Sskip (.Kseq finish .Kstop) empty_env le m)
      (.Returnstate (.Vint (word (convertInt .s32 z))) .Kstop m) := by
  have read : ExactValue envBoth empty_env le m (.Etempvar (tempId 8) (intType .s64)) (intValue .s64 z) :=
    temp_exact _ held.2
  exact .next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl
    (.next (Main.return_value main read (int_cast .s64 .s32 held.1 m) xi) rfl (.done _))

def Outcome (s : state) (xs : History) (last : state) :=
  (∃ first rest x y, Observation first x ∧ Observation rest y ∧ events xs = Eapp first rest ∧
    final_state last (word (convertInt .s32 (x+y)))) ∧ memoryOf last = memoryOf s ∧
    Budget s xs last 37 0 0 ∧ (events xs).length ≤ 6

/-- A fixed, linked main. The addition is I64. Return performs the
target's I32 conversion even when the sum would overflow signed I32. -/
theorem all_starts (xi : ExternalCalls) {s : state} (init : initial_state both s) :
    Total xi envBoth s (Outcome s) := by
  obtain ⟨m,initial,ready⟩ := initialized
  rw [Main.initial_unique init initial]
  apply (pure_steps (setup xi m)).thenDo
  intro xs mid prefixRun
  have firstCost := prefixRun.budget
  have quiet := prefixRun.silent
  obtain rfl := prefixRun.result
  apply (twice_run ready resolved xi main (.Kseq finish .Kstop) (create_undef_temps slots)).thenDo
  rintro ys _ ⟨⟨first,rest,x,y,_,one,two,trEq,rfl,held⟩,cost,cap⟩
  apply Total.weaken (pure_steps (exit xi m held))
  intro zs last ret
  have traceEq : events (xs ++ (ys ++ zs)) = events ys := by
    rw [events_append, events_append, quiet, ret.silent, CompCert4Lean.Common.Events.E0_right]
    rfl
  refine ⟨⟨first,rest,x,y,one,two,traceEq.trans trEq,by rw [ret.result]; exact .intro _ _⟩,
    by rw [ret.result]; rfl, firstCost.seq (cost.seq ret.budget),?_⟩
  rw [traceEq]
  exact cap

end Caller
end Examples.NativeVolatile
