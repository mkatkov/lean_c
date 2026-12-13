import LeanC.Native.IntegerCall
import Examples.SourceCall
import LeanC.Construction
import Examples.NativeCall

namespace Examples.NativeArguments
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Parameters
open Examples.NativeVolatile (ctx rules size tick signed byte callCtx fn fnPost sampleIn Ready Observation)
open Examples.NativeResources (observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def combine := IntegerCall.functionFor Examples.IntegerSum.body

def inputs (vs : List val) (x y : Int) :=
  InRange .u8 x ∧ InRange .u16 y ∧ vs = [intValue .u8 x,intValue .u16 y]

private theorem unique_int {k : IntKind} {x y : Int} (a : InRange k x) (b : InRange k y)
    (same : intValue k x = intValue k y) : x = y := by
  have h := observe_int a
  rw [same,observe_int b] at h
  exact Option.some.inj h.symm

theorem inputs_unique {vs x y x' y'} (a : inputs vs x y) (b : inputs vs x' y') :
    x = x' ∧ y = y' := by
  have eq := List.cons.inj (a.2.2.symm.trans b.2.2)
  exact ⟨unique_int a.1 b.1 eq.1,unique_int a.2.1 b.2.1 (List.cons.inj eq.2).1⟩

instance (bytes : Nat) : HistoryLaw (frameHistory bytes) observable ((ctx 0).store.get .head) where
  sound _ _ h := by
    change (events _).length ≤ 0
    rw [h.1]
    exact Nat.le_refl _

def symbols := IntegerCall.pairedSymbols 5 6 (tempId 5) (tempId 9)

theorem names : MapsSlot symbols 5 (tempId 5) ∧ MapsSlot symbols 6 (tempId 9) :=
  IntegerCall.paired ⟨fun h => (by omega), fun h => (by have := tempId_injective h; omega)⟩

theorem namedSample : MapsSlot symbols 5 (tempId 5) := names.1

theorem namedCombine : MapsSlot symbols 6 (tempId 9) := names.2

open Examples.IntegerSum (Admitted budget limited)

/-- Target assumptions, result predicates and estimates cannot admit
the two samples when the source context allows only five events. -/
theorem five_denied {I : Type u} {n : I → Nat}
    {origin : CExpr Examples.NativeVolatile.Scope CInt32Type → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    (estimates : RStore (ctx 0).rs) (extra : Rules (ctx 0).rs) :
    let c := limited (budget 31 2) 5
    ¬ Nonempty (Certified {c with store := estimates} extra Examples.IntegerSum.invocation
      origin n pre post) := by
  intro c
  apply Certified.denied (ctx := c)
  intro h
  have bad : 6 ≤ 5 := h.2.2
  omega

def actual {work cells cap : Nat} (permit : Admitted (budget work cells) cap) (k : IntKind) (n : Nat) :=
  Argument.integer (ctx := limited (budget work cells) cap) (extras := rules) (extra := callCtx.store) (size := size)
    k (tempId n) (sampleIn (budget work cells).requiresCost
      (limited (budget work cells) cap).requiresResources (limited (budget work cells) cap).coversCall
      permit.sample symbols namedSample n)
    (returned.delivers .s32 _ _)

def argsFor {work cells cap : Nat} (permit : Admitted (budget work cells) cap) :
    Arguments (limited (budget work cells) cap) rules size Examples.IntegerSum.params :=
  .cons (actual permit .u8 6) (.cons (actual permit .u16 7) .nil)

def args := argsFor Examples.IntegerSum.admitted
def src := Examples.IntegerSum.invocation

theorem invocation_source {work cells cap : Nat} (permit : Admitted (budget work cells) cap) :
    (argsFor permit).source (d := signed) Examples.IntegerSum.callee Examples.IntegerSum.ref rfl = src := by
  have eq : (argsFor permit).terms = Examples.IntegerSum.operands := by
    funext i
    match i with
    | ⟨0,_⟩ | ⟨1,_⟩ => rfl
  exact congrArg (Examples.IntegerSum.callee.invoke Examples.IntegerSum.ref rfl) eq

/-- Both volatile operands can vary at execution. Every converted pair is
in the source domain of the same checked definition. -/
def compile {work cells cap : Nat}
    (permit : Admitted (budget work cells) cap) :=
  let bytes := IntegerCall.parameterBytes Examples.IntegerSum.Kinds
  letI : Supports (frameHistory bytes) rules (budget work cells).store :=
    inferInstanceAs (Supports (frameHistory bytes) rules (ctx 0).store)
  IntegerCall.callFor (ctx := limited (budget work cells) cap) size rules Examples.IntegerSum.body
    Examples.IntegerSum.ready Examples.IntegerSum.ref permit
    (Examples.IntegerSum.accounted work cells cap) (argsFor permit) (fun _ _ => True)
    (tempId 9) (tempId 8) namedCombine (fun _ => tick)
    (invocation_source permit)

def call := compile Examples.IntegerSum.admitted

theorem charges_preserved {work cells cap : Nat}
    (permit : Admitted (budget work cells) cap) (n : Nat) :
    (compile permit).time.val n ≤ work ∧ (compile permit).cells.val n ≤ cells ∧
    (((argsFor permit).context (ctx 0).store).store.get .head).count ≤ cap ∧
    (compile permit).code = call.code :=
  ⟨((compile permit).resources.accepted.2 n).1,((compile permit).resources.accepted.2 n).2,
    (compile permit).resources.additional.2,rfl⟩

theorem original : call.code = args.wrap (callCode (some (tempId 8)) (tempId 9)
    args.types (intType .s32) args.registers) ∧
    type_of_fundef (.Internal combine) = .Tfunction args.types (intType .s32) cc_default :=
  ⟨call.original.2.2.2.2.2,call.original.2.2.2.1⟩

theorem traversal : (exprCalls src).map CallSite.slot = [6,5,5] ∧
    exprNested src = [5,5] := ⟨rfl,rfl⟩

theorem costs : call.steps.val 32 = 36 ∧ call.space.peak.val 32 = 3 ∧
    call.space.retained.val 32 = 0 ∧ ((args.context (ctx 0).store).store.get .head).count = 6 ∧
    exprTimeFn src 32 = 31 ∧ exprMemFn src 32 = 2 := ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩


theorem args_ready {g m} (ready : Ready g empty_env m)
    (link : Resolves g empty_env (tempId 5) (.Internal fn) [] (intType .s32))
    (xi : ExternalCalls) (le : temp_env) : args.Ready () xi g empty_env le m := by
  refine ⟨⟨link,ready⟩,?_⟩
  rintro _ _ _ _ ⟨⟨_,_,⟨rfl,_⟩,rfl⟩,_⟩
  refine ⟨⟨⟨link,ready⟩,?_⟩,?_⟩
  · intro _ _ _ _ _
    refine ⟨trivial,?_⟩
    rintro _ _ _ _ ⟨_,rfl,_,_⟩
    rfl
  · rintro _ _ _ _ ⟨_,_,_,_,_,_,⟨⟨_,_,_,rfl⟩,_⟩,⟨_,rfl,_,_⟩,_⟩
    exact PTree.gso _ _ (show tempId 6 ≠ tempId 7 by decide)

theorem eval {i le m tr last after vs} (h : args.Eval i le m tr last after vs) :
    after = m ∧ ∃ first rest x y, Observation first x ∧ Observation rest y ∧
      tr = Eapp first rest ∧ inputs vs (convertInt .u8 x) (convertInt .u16 y) := by
  obtain ⟨first,_,_,_,_,_,⟨⟨x,xRange,hx,rfl⟩,x',heldX,rfl⟩,
    ⟨second,_,_,_,_,_,⟨⟨y,yRange,hy,rfl⟩,y',heldY,rfl⟩,
      ⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩,_,rfl,rfl⟩ := h
  have ax := heldX.unique (y := x) ⟨xRange,PTree.gss _ _ _⟩
  have ay := heldY.unique (y := y) ⟨yRange,PTree.gss _ _ _⟩
  subst x'
  subst y'
  obtain ⟨rfl,obsX⟩ := Examples.NativeVolatile.result_observed xRange hx
  obtain ⟨rfl,obsY⟩ := Examples.NativeVolatile.result_observed yRange hy
  rw [CompCert4Lean.Common.Events.E0_right]
  exact ⟨rfl,first,second,x,y,obsX,obsY,rfl,convert_range _ _,convert_range _ _,rfl⟩


def answer (x y : Int) := convertInt .u8 x + convertInt .u16 y

theorem admitted {vs x y} (fit : inputs vs x y) :
    ∃ v : Examples.IntegerSum.Inputs, True ∧
      vs = actuals (IntegerCall.bindingsFor v 0) :=
  ⟨Examples.IntegerSum.values fit.1 fit.2.1,trivial,fit.2.2⟩

theorem sum_result {v : Examples.IntegerSum.Inputs} {vs x y z}
    (actual : vs = actuals (IntegerCall.bindingsFor v 0))
    (returned : intValue .s32 z = intValue .s32 (Examples.IntegerSum.sum v))
    (range : InRange .s32 z) (fit : inputs vs x y) : z = x + y := by
  have fromBody : inputs vs (v 0).val (v 1).val := ⟨(v 0).property,(v 1).property,actual⟩
  obtain ⟨aEq,bEq⟩ := inputs_unique fromBody fit
  have valid : InRange .s32 (Examples.IntegerSum.sum v) := (Examples.IntegerSum.body.evaluates v).range
  have same := unique_int (k := .s32) range valid returned
  rw [Examples.IntegerSum.sum,aEq,bEq] at same
  exact same

theorem run {work cells limit : Nat}
    (permit : Admitted (budget work cells) limit)
    {g : genv} {m : mem} (ready : Ready g empty_env m)
    (sampleLink : Resolves g empty_env (tempId 5) (.Internal fn) [] (intType .s32))
    (combineLink : Resolves g empty_env (tempId 9) (.Internal combine) args.types (intType .s32))
    (xi : ExternalCalls) (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller (compile permit).code k empty_env le m
    Total xi g start fun xs last =>
      (∃ first rest x y le' after, Observation first x ∧ Observation rest y ∧
        events xs = Eapp first rest ∧ last = .State caller .Sskip k empty_env le' after ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
        HoldsInt le' (tempId 8) .s32 (answer x y)) ∧
      Budget start xs last 36 3 0 ∧ (events xs).length ≤ limit := by
  intro start
  apply Total.weaken ((compile permit).guarantees () xi g caller k empty_env le m
    ⟨combineLink,args_ready ready sampleLink xi le,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,_,mid,_,vs,_,z,ev,range,⟨rfl,same,v,_,actual,valEq⟩,trEq,rfl⟩,
      budget,cap,_⟩
    obtain ⟨rfl,first,rest,x,y,a,b,rfl,fit⟩ := eval ev
    have sumEq := sum_result (v := v) (z := z) actual valEq range fit
    subst z
    rw [CompCert4Lean.Common.Events.E0_right] at trEq
    exact ⟨⟨first,rest,x,y,_,_,a,b,trEq,eq,same,range,PTree.gss _ _ _⟩,budget,
      Nat.le_trans cap (compile permit).resources.additional.2⟩
  · rintro _ _ _ _ ev
    obtain ⟨_,_,_,_,_,_,_,_,fit⟩ := eval ev
    exact admitted fit

def slots := [(tempId 6,intType .s32),(tempId 7,intType .s32),(tempId 8,intType .s32)]
def finish := statement.Sreturn (some (.Etempvar (tempId 8) (intType .s32)))
def main := Main.functionOf slots (.Ssequence call.code finish)
def programWithCalls : program :=
  ⟨[(tempId 0,.Gvar (Volatile.global signed.kind)),
    (tempId 1,.Gvar (Volatile.global signed.kind)),
    (tempId 2,.Gvar (Volatile.global byte.kind)),
    (tempId 5,.Gfun (.Internal fn)),
    (tempId 9,.Gfun (.Internal combine)),
    (tempId 12,.Gfun (.Internal main))],
    [tempId 0,tempId 1,tempId 2,tempId 5,tempId 9,tempId 12],tempId 12,[],PTree.empty _,rfl⟩

abbrev linkedEnv := globalenv programWithCalls
def entry (m : mem) := state.Callstate (.Internal main) [] .Kstop m

theorem initialized : ∃ m, initial_state programWithCalls (entry m) ∧ Ready linkedEnv empty_env m := by
  obtain ⟨m,init⟩ := Volatile.init_exists programWithCalls (by
    intro id v h
    simp [Static.image, programWithCalls, CompCert4Lean.Cfrontend.Ctypes.program_of_program] at h
    rcases h with ⟨_,rfl⟩ | ⟨_,rfl⟩ | ⟨_,rfl⟩ | bad | bad | bad
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨signed.kind,rfl⟩
    · exact ⟨byte.kind,rfl⟩
    · cases bad
    · cases bad
    · cases bad)
  have installed := @Volatile.initialized programWithCalls
  exact ⟨m,.intro (tempId 5) _ _ init rfl rfl rfl,
    ⟨rfl,@installed (tempId 0) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 1) signed.kind m rfl init⟩,
    ⟨rfl,@installed (tempId 2) byte.kind m rfl init⟩⟩

theorem resolved : Resolves linkedEnv empty_env (tempId 5) (.Internal fn) [] (intType .s32) :=
  ⟨rfl,rfl,tempId 3,rfl,rfl⟩

theorem linked_combine : Resolves linkedEnv empty_env (tempId 9) (.Internal combine)
    args.types (intType .s32) := ⟨rfl,rfl,tempId 4,rfl,rfl⟩

theorem setup (xi : ExternalCalls) (m : mem) :
    Silent xi linkedEnv 2 (entry m)
      (.State main call.code (.Kseq finish .Kstop) empty_env (create_undef_temps slots) m) :=
  .next (Main.enter linkedEnv slots (.Ssequence call.code finish) m xi) rfl
    (.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _))

theorem exit (xi : ExternalCalls) (m : mem) {le : temp_env} {z : Int}
    (held : HoldsInt le (tempId 8) .s32 z) :
    Silent xi linkedEnv 2 (.State main .Sskip (.Kseq finish .Kstop) empty_env le m)
      (.Returnstate (.Vint (word z)) .Kstop m) := by
  have read : ExactValue linkedEnv empty_env le m (.Etempvar (tempId 8) (intType .s32)) (intValue .s32 z) :=
    temp_exact _ held.2
  exact .next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl
    (.next (Main.return_value main read (by rfl) xi) rfl (.done _))

def Outcome (s : state) (xs : History) (last : state) :=
  (∃ first rest x y, Observation first x ∧ Observation rest y ∧ events xs = Eapp first rest ∧
    final_state last (word (answer x y))) ∧
    Mem.unchanged_on (fun b _ => Mem.valid_block (memoryOf s) b) (memoryOf s) (memoryOf last) ∧
    Budget s xs last 40 3 0 ∧ (events xs).length ≤ 6

/-- Both argument calls use the same linked definition. The final
value depends on their ordered observations and both conversions. -/
theorem all_starts (xi : ExternalCalls) {s : state} (init : initial_state programWithCalls s) :
    Total xi linkedEnv s (Outcome s) := by
  obtain ⟨m,initial,ready⟩ := initialized
  rw [Main.initial_unique init initial]
  apply (pure_steps (setup xi m)).thenDo
  intro xs mid prefixRun
  have firstCost := prefixRun.budget
  have quiet := prefixRun.silent
  obtain rfl := prefixRun.result
  apply (run Examples.IntegerSum.admitted ready resolved linked_combine xi main (.Kseq finish .Kstop) (create_undef_temps slots)).thenDo
  rintro ys _ ⟨⟨first,rest,x,y,_,after,one,two,trEq,rfl,kept,held⟩,cost,cap⟩
  apply Total.weaken (pure_steps (exit xi after held))
  intro zs last ret
  have traceEq : events (xs ++ (ys ++ zs)) = events ys := by
    rw [events_append, events_append, quiet, ret.silent, CompCert4Lean.Common.Events.E0_right]
    rfl
  refine ⟨⟨first,rest,x,y,one,two,traceEq.trans trEq,by rw [ret.result]; exact .intro _ _⟩,
    by rw [ret.result]; exact kept, firstCost.seq (cost.seq ret.budget),?_⟩
  rw [traceEq]
  exact cap

end Examples.NativeArguments
