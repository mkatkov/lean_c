import LeanC.Native.EffectfulBranch

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (Eapp)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u}

namespace WideSum

def source (l r : CExpr (ScopedDraft scope) CInt32Type) : CExpr (ScopedDraft scope) CInt64Type :=
  .binop CAddOp.add (.cast l (.integer .I64 true)) (.cast r (.integer .I64 true))

def wide (slot : ident) := expr.Ecast (.Etempvar slot (intType .s32)) (intType .s64)

def code (l r : statement) (left right dst : ident) :=
  statement.Ssequence l (.Ssequence r
    (.Sset dst (.Ebinop .Oadd (wide left) (wide right) (intType .s64))))

@[instance_reducible] def context (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (lc rc : RStore ctx.rs) :=
  estimates ctx (binaryCost extras ctx.store lc rc ctx.store)

def bounds (l r : RStore [StepCost, Storage]) :=
  binaryCost standard oneStepCosts l r oneStepCosts

theorem split {Rs : List Type} (extras : Rules Rs) (tick lc rc : RStore Rs)
    (l r : RStore [StepCost, Storage]) :
    withExtras (bounds l r) (binaryCost extras tick lc rc tick) =
    binaryCost (required extras) (withExtras oneStepCosts tick) (withExtras l lc) (withExtras r rc)
      (withExtras oneStepCosts tick) := by
  cases l with | cons lt ls =>
  cases ls with | cons lp tail =>
  cases tail
  cases r with | cons rt rs =>
  cases rs with | cons rp tail =>
  cases tail
  rfl

theorem widened {le i x} (held : HoldsInt le i .s32 x) (g : genv) (e : env) (m : mem) :
    InRange .s64 x ∧ ExactValue g e le m (wide i) (intValue .s64 x) := by
  have small := held.1
  change -2147483648 ≤ x ∧ x < 2147483648 at small
  have fits : InRange .s64 x := by
    change -9223372036854775808 ≤ x ∧ x < 9223372036854775808
    omega
  have cast := int_cast .s32 .s64 held.1 m
  rw [convert_preserves fits] at cast
  exact ⟨fits,cast_exact _ (temp_exact (intType .s32) held.2) cast⟩

theorem sum_range {x y} (hx : InRange .s32 x) (hy : InRange .s32 y) : InRange .s64 (x + y) := by
  change -2147483648 ≤ x ∧ x < 2147483648 at hx
  change -2147483648 ≤ y ∧ y < 2147483648 at hy
  change -9223372036854775808 ≤ x + y ∧ x + y < 9223372036854775808
  omega

def Result (left right dst : ident) (lq rq : I → temp_env → mem → Post)
    (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr le' after => ∃ first mid mem' x rest last y,
    lq i le m first mid mem' ∧ HoldsInt mid left .s32 x ∧ rq i mid mem' rest last after ∧
    HoldsInt last right .s32 y ∧ tr = Eapp first rest ∧
    le' = PTree.set dst (intValue .s64 (x + y)) last

theorem delivers (left right dst : ident) (lq rq : I → temp_env → mem → Post) :
    Delivers (Result left right dst lq rq) dst .s64 := by
  rintro _ _ _ _ _ _ ⟨_,_,_,x,_,_,y,_,hx,_,hy,_,rfl⟩
  exact ⟨x+y,sum_range hx.1 hy.1,PTree.gss _ _ _⟩

end WideSum

/-- Both computations may call functions. Sequence them left to right,
preserve the first result, and widen each operand before addition. -/
def certifyWideSumIn {l r : CExpr (ScopedDraft scope) CInt32Type}
    {lProof rProof : CExpr (ScopedDraft scope) CInt32Type → statement → Prop}
    {size : I → Nat} {lp rp : Entry I} {lq rq : I → temp_env → mem → Post}
    (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (WideSum.source l r))
    (extras : Rules ctx.rs) {lc rc : RStore ctx.rs}
    (left right dst : ident)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (a : Certified (estimates ctx lc) extras l lProof size lp lq)
    (b : Certified (estimates ctx rc) extras r rProof size rp rq)
    (lhs : Delivers lq left .s32) (rhs : Delivers rq right .s32)
    (preserve : ∀ i le m tr last after x, rq i le m tr last after →
      HoldsInt le left .s32 x → HoldsInt last left .s32 x) :
    Certified (WideSum.context ctx extras lc rc) extras (WideSum.source l r)
      (fun src code => src = WideSum.source l r ∧ code = WideSum.code a.code b.code left right dst ∧
        lProof l a.code ∧ rProof r b.code)
      size (fun i xi g e le m => lp i xi g e le m ∧
        ∀ tr mid mem', lq i le m tr mid mem' → rp i xi g e mid mem')
      (WideSum.Result left right dst lq rq) := by
  refine ⟨resources.transfer rfl, WideSum.code a.code b.code left right dst, WideSum.bounds a.bounds b.bounds,
    ⟨rfl,rfl,a.original,b.original⟩,?_⟩
  rintro i xi g fn k e le m ⟨start,ready⟩
  unfold WideSum.context estimates
  dsimp only
  rw [WideSum.split]
  apply Executes.binaryAfter (Q := fun _ mid mem' => rq i mid mem') (tick i)
    (a.execute i xi g fn _ e le m start)
  · intro tr mid mem' out
    exact b.execute i xi g fn _ e mid mem' (ready tr mid mem' out)
  · intro first mid mem' rest last after h₁ h₂
    obtain ⟨x,hx⟩ := lhs i _ _ _ _ _ h₁
    obtain ⟨y,hy⟩ := rhs i _ _ _ _ _ h₂
    obtain ⟨fx,vx⟩ := WideSum.widened (preserve i _ _ _ _ _ _ h₂ hx) g e after
    obtain ⟨fy,vy⟩ := WideSum.widened hy g e after
    have ok : ringAt .sumOp .s64 x y = some (x + y) := by
      rw [ringAt, convert_preserves fx, convert_preserves fy]
      exact checkInt_some.mpr ⟨rfl,WideSum.sum_range hx.1 hy.1⟩
    refine ⟨_,_,intValue .s64 (x+y),vx,vy,ring_correct _ _ .sumOp rfl fx fy ok,
      ⟨first,mid,mem',x,rest,last,y,h₁,hx,h₂,hy,rfl,rfl⟩,?_⟩
    apply tick i
    rfl

end LeanC.Native.Resource
