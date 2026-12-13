import LeanC.Func
import LeanC.Native.CallResources
import LeanC.Native.TypedCall

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {sz : CIntSize} {sg : Bool}

def nullarySource (scope : List Type) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg)))
    (agrees : f.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg)) :
    CExpr (ScopedDraft scope) (CIntType sz sg) :=
  f.invoke callee agrees (fun i => Fin.elim0 i)

/-- Source work includes the callee contract and one dispatch. -/
theorem nullary_costs (scope : List Type) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg)))
    (agrees : f.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg)) (n : Nat) :
    let src := nullarySource scope f callee agrees
    exprTimeFn src n = f.declaredTime n + 1 ∧ exprMemFn src n = f.declaredMem n := by
  change 0 + f.declaredTime n + 1 = _ ∧ f.declaredMem n = _
  rw [Nat.zero_add]
  exact ⟨rfl,rfl⟩

/-- A numeric result is part of the callee's contract, including its
declared width. The caller receives a typed temporary and all effects. -/
def returned (kind : IntKind) (dst : ident) (post : I → mem → ReturnPost)
    (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr le' after => ∃ z, InRange kind z ∧ post i m tr (intValue kind z) after ∧
    le' = PTree.set dst (intValue kind z) le

theorem returned.delivers (kind : IntKind) (dst : ident) (post : I → mem → ReturnPost) :
    Delivers (returned kind dst post) dst kind := by
  rintro _ _ _ _ _ _ ⟨z,range,_,rfl⟩
  exact ⟨z,range,PTree.gss _ _ _⟩

/-- A nonvariadic call with no arguments. Both the declaration and the
actual function resolved by Clight must agree on the signature. -/
def certifyNullaryIn (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat)
    (symbols : Nat → Option ident) (f : CFunc) (id dst : ident)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg)))
    (agrees : f.signature = CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CIntType sz sg))
    (resources : CExpr.ResourceProof ctx (nullarySource scope f callee agrees))
    (accounted : f.Accounted ctx callee.toNat)
    (fd : fundef) (named : MapsSlot symbols callee.toNat id)
    (signature : type_of_fundef fd = .Tfunction [] (intType (.ofCType sz sg)) cc_default)
    (base : RStore [StepCost, Storage]) (extra : RStore ctx.rs)
    (pre : I → ExternalCalls → genv → mem → Prop) (post : I → mem → ReturnPost)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (body : ∀ i xi ge m, pre i xi ge m →
      Returns (required extras) (withExtras base extra) (size i) xi ge fd [] m (post i m))
    (result : ∀ i m tr v after, post i m tr v after →
      ∃ z, InRange (.ofCType sz sg) z ∧ v = intValue (.ofCType sz sg) z) :
    Certified (invocationContext ctx extras extra) extras (nullarySource scope f callee agrees)
      (fun src code => src = nullarySource scope f callee agrees ∧ MapsSlot symbols callee.toNat id ∧
        type_of_fundef fd = .Tfunction [] (intType (.ofCType sz sg)) cc_default ∧
        f.Accounted ctx callee.toNat ∧ code = callCode (some dst) id [] (intType (.ofCType sz sg)) [])
      size (fun i xi ge e _ m => Resolves ge e id fd [] (intType (.ofCType sz sg)) ∧ pre i xi ge m)
      (returned (.ofCType sz sg) dst post) := by
  obtain ⟨k,rfl,rfl,eq⟩ : {k : IntKind // sz = k.size ∧ sg = k.signed ∧ IntKind.ofCType sz sg = k} :=
    ⟨.ofCType sz sg,by cases sz <;> cases sg <;> exact ⟨rfl,rfl,rfl⟩⟩
  rw [eq] at result signature ⊢
  let args : Arguments ctx extras size .nil := .nil
  let d := ScalarDecl.integer (.fixed k)
  have same : args.source (d := d) f callee agrees = nullarySource scope f callee agrees := by
    unfold Arguments.source nullarySource
    congr 1
    funext i
    exact Fin.elim0 i
  let compiled := certifyCallIn (d := d) ctx extras size symbols f id dst callee agrees args
    (by rw [same]; exact resources) accounted fd named signature base extra
    (fun i xi ge vs m => vs = [] ∧ pre i xi ge m)
    (fun i _ m => post i m) tick
    (by rintro i xi ge _ m ⟨rfl,ok⟩; exact body i xi ge m ok)
    (fun i _ => result i)
  refine ⟨resources.transfer rfl,compiled.code,compiled.bounds,
    ⟨rfl,named,signature,compiled.original.2.2.2.2⟩,?_⟩
  rintro i xi ge fn cont e le m ⟨link,start⟩
  apply Total.weaken (compiled.execute i xi ge fn cont e le m ⟨link,trivial,?_⟩)
  · rintro xs last ⟨⟨le',after,done,_,_,_,_,tr,z,⟨rfl,rfl,rfl,rfl⟩,range,out,eq,rfl⟩,cost⟩
    change events xs = tr at eq
    subst tr
    exact ⟨⟨_,_,done,z,range,out,rfl⟩,cost⟩
  · rintro _ _ _ _ ⟨_,_,rfl,rfl⟩
    exact ⟨rfl,start⟩

end LeanC.Native.Resource
