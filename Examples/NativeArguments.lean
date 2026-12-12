import LeanC.Construction
import Examples.NativeCall

namespace Examples.NativeArguments
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Parameters
open Examples.NativeVolatile (ctx rules size tick signed byte callCtx fn fnPost sampleWith Ready Observation)
open Examples.NativeResources (observable)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev half := ScalarDecl.integer (.fixed .u16)

def promoted (id : ident) (k : IntKind) :=
  expr.Ecast (localPlace id (intType k)) (intType .s32)

def sum := expr.Ebinop .Oadd (promoted (tempId 10) .u8) (promoted (tempId 11) .u16) (intType .s32)

def combine : function :=
  ⟨intType .s32,cc_default,[(tempId 10,intType .u8),(tempId 11,intType .u16)],[],[],
    .Sreturn (some sum)⟩

def inputs (vs : List val) (x y : Int) :=
  InRange .u8 x ∧ InRange .u16 y ∧ vs = [intValue .u8 x,intValue .u16 y]

def pre : Arguments.Requires Unit := fun _ _ _ vs _ => ∃ x y, inputs vs x y

def post : Arguments.Ensures Unit := fun _ vs m tr v after =>
  tr = E0 ∧ Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
  ∃ z, InRange .s32 z ∧ v = intValue .s32 z ∧ ∀ x y, inputs vs x y → z = x + y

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

def arguments {x y : Int} (hx : InRange .u8 x) (hy : InRange .u16 y) : List Binding :=
  [⟨tempId 10,byte,x,hx⟩,⟨tempId 11,half,y,hy⟩]

theorem combine_returns (xi : ExternalCalls) (g : genv) (vs : List val) (m : mem)
    (ok : pre () xi g vs m) :
    Returns (required rules) (withExtras (costsFor 3) (ctx 0).store) 32 xi g
      (.Internal combine) vs m (post () vs m) := by
  obtain ⟨x,y,hx,hy,rfl⟩ := ok
  have a : InRange .s32 x := by
    change 0 ≤ x ∧ x < 256 at hx
    change -2147483648 ≤ x ∧ x < 2147483648
    omega
  have b : InRange .s32 y := by
    change 0 ≤ y ∧ y < 65536 at hy
    change -2147483648 ≤ y ∧ y < 2147483648
    omega
  have z : InRange .s32 (x+y) := by
    change 0 ≤ x ∧ x < 256 at hx
    change 0 ≤ y ∧ y < 65536 at hy
    change -2147483648 ≤ x+y ∧ x+y < 2147483648
    omega
  let ps := arguments hx hy
  have names : (ps.map Binding.id).Nodup := by
    change [tempId 10,tempId 11].Nodup
    decide
  obtain ⟨e,allocated,next,after,frame⟩ := frame_exists g m names
  have left : ExactValue g e (create_undef_temps []) next
      (localPlace (tempId 10) (intType .u8)) (intValue .u8 x) :=
    frame.bound.read (a := ⟨tempId 10,byte,x,hx⟩) (.head _) _
  have right : ExactValue g e (create_undef_temps []) next
      (localPlace (tempId 11) (intType .u16)) (intValue .u16 y) :=
    frame.bound.read (a := ⟨tempId 11,half,y,hy⟩) (.tail _ (.head _)) _
  have ca := int_cast .u8 .s32 hx next
  have cb := int_cast .u16 .s32 hy next
  rw [convert_preserves a] at ca
  rw [convert_preserves b] at cb
  have valid : ringAt .sumOp .s32 x y = some (x+y) := by
    rw [ringAt,convert_preserves a,convert_preserves b]
    exact checkInt_some.mpr ⟨rfl,z⟩
  have read : ExactValue g e (create_undef_temps []) next sum (intValue .s32 (x+y)) :=
    binary_exact _ (cast_exact _ left ca) (cast_exact _ right cb)
      (ring_correct _ _ .sumOp rfl a b valid)
  refine frame.returns (ctx := ctx 0) (extras := rules) (bytes := 3) (ty := intType .s32)
    (out := intValue .s32 (x+y)) (post := post () _ m) rfl read rfl ?_ 32 xi
  refine ⟨rfl,frame.preserves,_,z,rfl,?_⟩
  intro other other' h
  obtain ⟨rfl,rfl⟩ := inputs_unique (x := x) (y := y) ⟨hx,hy,rfl⟩ h
  rfl


def symbols (name : String) : Option ident :=
  if name = "sample" then some (tempId 5) else if name = "combine" then some (tempId 9) else none

theorem namedSample : Names symbols "sample" (tempId 5) := by
  refine ⟨rfl,?_⟩
  intro other h
  unfold symbols at h
  split at h
  · assumption
  split at h
  · exact False.elim ((show tempId 9 ≠ tempId 5 by decide) (Option.some.inj h))
  · contradiction

theorem namedCombine : Names symbols "combine" (tempId 9) := by
  refine ⟨rfl,?_⟩
  intro other h
  unfold symbols at h
  split at h
  · exact False.elim ((show tempId 5 ≠ tempId 9 by decide) (Option.some.inj h))
  split at h
  · assumption
  · contradiction

def actual (k : IntKind) (n : Nat) :=
  Argument.integer (ctx := ctx 0) (extras := rules) (extra := callCtx.store) (size := size)
    k (tempId n) (sampleWith symbols namedSample n) (returned.delivers .s32 _ _)

abbrev params := CVarScope.cons CUInt8Type (.cons CUInt16Type .nil)
def args : Arguments (ctx 0) rules size params := .cons (actual .u8 6) (.cons (actual .u16 7) .nil)
def prototype : CFunctionType params false CInt32Type := .mk
def combineExpression : CExpr (ScopedDraft [CUInt8Type, CUInt16Type]) CInt32Type :=
  let x : CExpr (ScopedDraft [CUInt8Type, CUInt16Type]) CUInt8Type := .var ⟨0,rfl⟩
  let y : CExpr (ScopedDraft [CUInt8Type, CUInt16Type]) CUInt16Type := .var ⟨1,rfl⟩
  .binop CAddOp.add (.cast x (.integer .I32 true)) (.cast y (.integer .I32 true))

/-- Two parameter cells. The expression reads and promotes both inputs,
adds them and returns the result. -/
def combineContract :=
  mkFuncWithBody "combine" combineExpression (returnTime (exprTimeCost combineExpression)).val
    (fun _ => 2) ⟨fun _ => Nat.le_succ _,fun _ => Nat.zero_le _⟩

def src := args.source (d := signed) combineContract prototype

def call := certifyCallIn (resources := sourceResources) (d := signed) (ctx 0) rules size symbols combineContract (tempId 9) (tempId 8)
  prototype args (.Internal combine) namedCombine rfl (costsFor 3) (ctx 0).store pre post
  (fun _ => tick) (fun _ xi g vs m ok => combine_returns xi g vs m ok)
  (by rintro _ _ _ _ _ _ ⟨_,_,z,range,rfl,_⟩; exact ⟨z,range,rfl⟩)

theorem traversal : (exprCalls src).map CallSite.fname = ["combine","sample","sample"] ∧
    exprNested src = ["sample","sample"] := ⟨rfl,rfl⟩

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

theorem run {g : genv} {m : mem} (ready : Ready g empty_env m)
    (sampleLink : Resolves g empty_env (tempId 5) (.Internal fn) [] (intType .s32))
    (combineLink : Resolves g empty_env (tempId 9) (.Internal combine) args.types (intType .s32))
    (xi : ExternalCalls) (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller call.code k empty_env le m
    Total xi g start fun xs last =>
      (∃ first rest x y le' after, Observation first x ∧ Observation rest y ∧
        events xs = Eapp first rest ∧ last = .State caller .Sskip k empty_env le' after ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
        HoldsInt le' (tempId 8) .s32 (answer x y)) ∧
      Budget start xs last 36 3 0 ∧ (events xs).length ≤ 6 := by
  intro start
  apply Total.weaken (call.guarantees () xi g caller k empty_env le m
    ⟨combineLink,args_ready ready sampleLink xi le,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,_,mid,_,vs,_,z,ev,range,⟨rfl,same,w,valid,valEq,add⟩,trEq,rfl⟩,
      budget,cap,_⟩
    obtain ⟨rfl,first,rest,x,y,a,b,rfl,fit⟩ := eval ev
    have sameVal := unique_int (k := .s32) (x := z) range valid valEq
    subst w
    have sumEq := add _ _ fit
    subst z
    rw [CompCert4Lean.Common.Events.E0_right] at trEq
    exact ⟨⟨first,rest,x,y,_,_,a,b,trEq,eq,same,valid,PTree.gss _ _ _⟩,budget,cap⟩
  · rintro _ _ _ _ ev
    obtain ⟨_,_,_,_,_,_,_,_,fit⟩ := eval ev
    exact ⟨_,_,fit⟩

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
  apply (run ready resolved linked_combine xi main (.Kseq finish .Kstop) (create_undef_temps slots)).thenDo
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
