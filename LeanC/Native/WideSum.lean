import LeanC.Native.CertifiedBinary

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

@[instance_reducible] def context (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (lc rc : RStore ctx.rs) :=
  estimates ctx (binaryCost extras ctx.store lc rc ctx.store)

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
    let x := Argument.integer (ctx := ctx) (extra := lc) .s64 left a lhs
    let y := Argument.integer (ctx := ctx) (extra := rc) .s64 right b rhs
    Certified (WideSum.context ctx extras lc rc) extras (WideSum.source l r)
      (fun src code => src = WideSum.source l r ∧ code = WideSum.add.code x y dst ∧
        lProof l a.code ∧ rProof r b.code)
      size (fun i xi g e le m => lp i xi g e le m ∧
        ∀ tr mid mem', lq i le m tr mid mem' → rp i xi g e mid mem')
      (WideSum.Result left right dst lq rq) := by
  intro x y
  let sum := certifyBinaryIn WideSum.add x y resources dst tick
  refine ⟨sum.resources,sum.code,sum.bounds,⟨rfl,sum.original.2.2,a.original,b.original⟩,?_⟩
  rintro i xi g fn k e le m ⟨start,ready⟩
  have entry : (BinaryInteger.operands x y).Ready i xi g e le m := by
    refine ⟨start,?_⟩
    rintro first mid next _ ⟨one,v,hv,rfl⟩
    refine ⟨y.ready_one (ready _ _ _ one),?_⟩
    intro rest last after _ ev
    obtain ⟨_,⟨two,_⟩,_⟩ := y.eval_one ev
    exact (preserve _ _ _ _ _ _ _ two hv).2.trans hv.2.symm
  have defined : WideSum.add.Defined x y i le m := by
    rintro _ _ _ _ _ _ _ _ ⟨_,v,hv,rfl⟩ ⟨_,w,hw,rfl⟩
    exact ⟨v+w,(WideSum.apply_iff hv.1 hw.1).mpr rfl⟩
  apply Total.weaken (sum.execute i xi g fn k e le m ⟨entry,defined⟩)
  rintro xs last ⟨⟨_,_,done,first,mid,next,_,rest,out,_,z,
    ⟨one,v,hv,rfl⟩,⟨two,w,hw,rfl⟩,value,_,trace,rfl⟩,bounds⟩
  obtain rfl := (WideSum.apply_iff hv.1 hw.1).mp value
  exact ⟨⟨_,_,done,first,mid,next,v,rest,out,w,one,hv,two,hw,trace,rfl⟩,bounds⟩

end LeanC.Native.Resource
