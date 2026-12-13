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

open Examples.IntegerSum (Admitted BinaryAdmitted budget binaryAdmitted limited)

variable {work cells cap : Nat}

def left (permit : Admitted (budget work cells) cap) := actual permit .u32 13

def right (permit : Admitted (budget work cells) cap) :=
  Argument.integer (ctx := limited (budget work cells) cap) (extras := rules)
    (extra := ((argsFor permit).context (ctx 0).store).store) (size := size) .u32 (tempId 8)
    (compile permit) ((argsFor permit).delivers .s32 _ _)

theorem right_source (permit : Admitted (budget work cells) cap) :
    (right permit).source = (.cast src (.integer .I32 false) : CExpr Examples.NativeVolatile.Scope CUInt32Type) :=
  congrArg (fun e => (.cast e (.integer .I32 false) : CExpr Examples.NativeVolatile.Scope CUInt32Type))
    (invocation_source permit)

theorem operands_ready (op : RingOp) (permit : BinaryAdmitted op (budget work cells) cap) :
    CExpr.ResourceProof (limited (budget work cells) cap)
      ((BinaryInteger.ring (k := .u32) op rfl).source (left permit.inner).source (right permit.inner).source) := by
  rw [right_source]
  exact permit

private theorem inner : Admitted (budget 45 2) 9 :=
  (Examples.IntegerSum.fits_iff _ _ _).mpr (by decide)

def lhs := left inner
def rhs := right inner

/-- The source proof admits the whole arithmetic expression and every
nested call under the original requirements. -/
def calculate (op : RingOp) (permit : BinaryAdmitted op (budget work cells) cap)
    (sub : Admitted (budget work cells) cap := permit.inner) :=
  certifyBinaryIn (.ring (k := .u32) op rfl) (left sub) (right sub)
    (operands_ready op permit) (tempId 14) (fun _ => tick)

def calculation (op : RingOp) := calculate op (binaryAdmitted op) inner

theorem same_code (op : RingOp) (permit : BinaryAdmitted op (budget work cells) cap) :
    (calculate op permit).code = (calculation op).code := by
  exact (calculate op permit).original.2.2.trans
    ((calculation op).original.2.2.symm)

private theorem event_count (h : Admitted (budget work cells) cap) :
    ((BinaryInteger.context (left h) (right h)).store.get .head).count = 9 := by
  have first : (left h).extra = (ctx 3).store := rfl
  have second : (right h).extra = (ctx 6).store := rfl
  unfold BinaryInteger.context BinaryInteger.operands
  rw [Arguments.extra,Arguments.extra,Arguments.extra,first,second]
  rfl

theorem charges_preserved (op : RingOp) (permit : BinaryAdmitted op (budget work cells) cap) (n : Nat) :
    (calculate op permit).time.val n ≤ work ∧ (calculate op permit).cells.val n ≤ cells ∧
    ((BinaryInteger.context (left permit.inner) (right permit.inner)).store.get .head).count ≤ cap := by
  rw [event_count]
  exact ⟨((calculate op permit).resources.accepted.2 n).1,((calculate op permit).resources.accepted.2 n).2,
    ((Examples.IntegerSum.binary_fits_iff _ _ _ _).mp permit).2.2⟩

theorem bounds (op : RingOp) :
    (calculation op).bounds = BinaryInteger.bounds lhs rhs := rfl

theorem costs (op : RingOp) :
    (calculation op).steps.val 32 = 55 ∧ (calculation op).space.peak.val 32 = 3 ∧
    (calculation op).space.retained.val 32 = 0 ∧
    ((BinaryInteger.context lhs rhs).store.get .head).count = 9 := by
  unfold Certified.steps Certified.space
  rw [bounds]
  exact ⟨rfl,rfl,rfl,rfl⟩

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
    exact admitted fit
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
  obtain ⟨⟨_,_,_,_,_,w,ev,range,⟨rfl,same,v,_,actual,eq⟩,rfl,rfl⟩,u,held,rfl⟩ := run
  obtain ⟨rfl,first,rest,y,z,a,b,rfl,fit⟩ := eval ev
  have sameVal := held.unique (y := w) ⟨range,PTree.gss _ _ _⟩
  subst u
  have sumEq := sum_result (v := v) (z := w) actual eq range fit
  rw [sumEq,CompCert4Lean.Common.Events.E0_right]
  exact ⟨same,first,rest,y,z,a,b,rfl,rfl⟩

theorem run (op : RingOp) {work cells limit : Nat}
    (permit : BinaryAdmitted op (budget work cells) limit) {m : mem} (init : Ready linkedEnv empty_env m)
    (xi : ExternalCalls) (caller : function) (k : cont) (le : temp_env) :
    let start := state.State caller (calculate op permit).code k empty_env le m
    Total xi linkedEnv start fun xs last =>
      (∃ t u v x y z le' after, Observation t x ∧ Observation u y ∧ Observation v z ∧
        events xs = Eapp t (Eapp u v) ∧ last = .State caller .Sskip k empty_env le' after ∧
        Mem.unchanged_on (fun b _ => Mem.valid_block m b) m after ∧
        HoldsInt le' (tempId 14) .u32 (value op x y z)) ∧
      Budget start xs last 55 3 0 ∧ (events xs).length ≤ limit := by
  rw [same_code op permit]
  intro start
  have bound := costs op
  apply Total.weaken ((calculation op).guarantees () xi linkedEnv caller k empty_env le m
    ⟨ready init xi le,?_⟩)
  · rintro xs last ⟨⟨_,_,eq,t,_,_,_,_,_,_,w,left,right,applyOp,range,trEq,rfl⟩,budget,cap,_⟩
    obtain ⟨rfl,x,a,rfl⟩ := left_result left
    obtain ⟨same,u,v,y,z,b,c,rfl,rfl⟩ := right_result right
    change ringAt op .u32 (convertInt .u32 x) (convertInt .u32 (answer y z)) = some w at applyOp
    rw [ringAt,convert_preserves (convert_range _ _),convert_preserves (convert_range _ _)] at applyOp
    have result : value op x y z = w := Option.some.inj applyOp
    subst w
    change Budget start xs last ((calculation op).steps.val 32) ((calculation op).space.peak.val 32)
      ((calculation op).space.retained.val 32) at budget
    rw [bound.1,bound.2.1,bound.2.2.1] at budget
    exact ⟨⟨t,u,v,x,y,z,_,_,a,b,c,trEq,eq,same,range,PTree.gss _ _ _⟩,budget,
      Nat.le_trans cap ((Examples.IntegerSum.binary_fits_iff _ _ _ _).mp permit).2.2⟩
  · intro _ _ _ _ _ _ _ _ _ _
    exact ⟨_,rfl⟩

end Examples.NativeBinary
