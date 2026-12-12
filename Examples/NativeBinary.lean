import LeanC.Construction
import Examples.NativeArguments

namespace Examples.NativeBinary
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open Examples.NativeVolatile (ctx rules size tick signed Ready Observation fn result_observed)
open Examples.NativeArguments
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- A third sample precedes the two calls inside combine. Convert both
results to U32 so the arithmetic is defined for all observations. -/
def lhs := actual .u32 13
def rhs := Argument.integer (ctx := ctx 0) (extras := rules)
  (extra := (args.context (ctx 0).store).store) (size := size) .u32 (tempId 8) call
  (args.delivers .s32 _ _)

def calculation (op : RingOp) := certifyBinaryIn (resources := sourceResources) (.ring op rfl) lhs rhs (tempId 14) (fun _ => tick)

theorem costs (op : RingOp) :
    (calculation op).steps.val 32 = 55 ∧ (calculation op).space.peak.val 32 = 3 ∧
    (calculation op).space.retained.val 32 = 0 ∧
    ((BinaryInteger.context lhs rhs).store.get .head).count = 9 := ⟨rfl,rfl,rfl,rfl⟩

theorem saved {i le m tr last after vs} (ev : args.Eval i le m tr last after vs) :
    PTree.get (tempId 13) last = PTree.get (tempId 13) le := by
  obtain ⟨_,_,_,_,_,_,⟨⟨_,_,_,rfl⟩,_⟩,⟨_,_,_,_,_,_,⟨⟨_,_,_,rfl⟩,_⟩,
    ⟨_,rfl,_⟩,_⟩,_⟩ := ev
  exact (PTree.gso _ _ (show tempId 13 ≠ tempId 7 by decide)).trans
    (PTree.gso _ _ (show tempId 13 ≠ tempId 6 by decide))

theorem ready {m : mem} (init : Ready linkedEnv empty_env m) (xi : ExternalCalls) (le : temp_env) :
    (BinaryInteger.operands lhs rhs).Ready () xi linkedEnv empty_env le m := by
  refine ⟨⟨resolved,init⟩,?_⟩
  rintro _ _ _ _ ⟨⟨_,_,⟨rfl,_⟩,_⟩,_⟩
  refine ⟨⟨⟨linked_combine,args_ready init resolved xi _,?_⟩,?_⟩,?_⟩
  · intro _ _ _ _ ev
    obtain ⟨_,_,_,_,_,_,_,_,fit⟩ := eval ev
    exact ⟨_,_,fit⟩
  · intro _ _ _ _ _
    refine ⟨trivial,?_⟩
    rintro _ _ _ _ ⟨_,rfl,_,_⟩
    rfl
  · rintro _ _ _ _ ⟨_,_,_,_,_,_,⟨⟨_,_,_,_,_,_,ev,_,_,_,rfl⟩,_⟩,⟨_,rfl,_⟩,_⟩
    exact (PTree.gso _ _ (show tempId 13 ≠ tempId 8 by decide)).trans (saved ev)

def value (op : RingOp) (x y z : Int) :=
  convertInt .u32 (ringValue op (convertInt .u32 x) (convertInt .u32 (answer y z)))


theorem left_result {i le m tr last after x} (run : lhs.post i le m tr last after x) :
    after = m ∧ ∃ w, Observation tr w ∧ x = convertInt .u32 w := by
  obtain ⟨⟨w,range,out,rfl⟩,v,held,rfl⟩ := run
  have eq := held.unique (y := w) ⟨range,PTree.gss _ _ _⟩
  subst v
  obtain ⟨same,obs⟩ := result_observed range out
  exact ⟨same,w,obs,rfl⟩

theorem right_result {i le m tr last after x} (run : rhs.post i le m tr last after x) :
    Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
    ∃ first rest y z, Observation first y ∧ Observation rest z ∧ tr = Eapp first rest ∧
      x = convertInt .u32 (answer y z) := by
  obtain ⟨⟨_,_,_,_,_,w,ev,range,⟨rfl,same,v,valid,eq,add⟩,rfl,rfl⟩,u,held,rfl⟩ := run
  obtain ⟨rfl,first,rest,y,z,a,b,rfl,fit⟩ := eval ev
  have sameVal := held.unique (y := v) ⟨valid,(PTree.gss _ _ _).trans (congrArg some eq)⟩
  subst u
  rw [add _ _ fit,CompCert4Lean.Common.Events.E0_right]
  exact ⟨same,first,rest,y,z,a,b,rfl,rfl⟩

theorem run (op : RingOp) {m : mem} (init : Ready linkedEnv empty_env m)
    (xi : ExternalCalls) (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller (calculation op).code k empty_env le m
    Total xi linkedEnv start fun xs last =>
      (∃ t u v x y z le' after, Observation t x ∧ Observation u y ∧ Observation v z ∧
        events xs = Eapp t (Eapp u v) ∧ last = .State caller .Sskip k empty_env le' after ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
        HoldsInt le' (tempId 14) .u32 (value op x y z)) ∧
      Budget start xs last 55 3 0 ∧ (events xs).length ≤ 9 := by
  intro start
  apply Total.weaken ((calculation op).guarantees () xi linkedEnv caller k empty_env le m
    ⟨ready init xi le,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,t,_,_,_,_,_,_,w,left,right,applyOp,range,trEq,rfl⟩,budget,cap,_⟩
    obtain ⟨rfl,x,a,rfl⟩ := left_result left
    obtain ⟨same,u,v,y,z,b,c,rfl,rfl⟩ := right_result right
    change ringAt op .u32 (convertInt .u32 x) (convertInt .u32 (answer y z)) = some w at applyOp
    rw [ringAt,convert_preserves (convert_range _ _),convert_preserves (convert_range _ _)] at applyOp
    have result : value op x y z = w := Option.some.inj applyOp
    subst w
    exact ⟨⟨t,u,v,x,y,z,_,_,a,b,c,trEq,eq,same,range,PTree.gss _ _ _⟩,budget,cap⟩
  · intro _ _ _ _ _ _ _ _ _ _
    exact ⟨_,rfl⟩

end Examples.NativeBinary
