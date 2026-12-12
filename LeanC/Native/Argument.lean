import LeanC.Native.CertifiedCall
import LeanC.Native.CertifiedVolatile

namespace LeanC.Native.Resource
open LeanC.Native.Aggregate LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (trace E0 Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope ts : List Type} {params : CVarScope ts} {I : Type u}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {size : I → Nat}

/-- The operand statement leaves a value in a temporary. The call
performs the argument conversion later, after all the statements.
A scalar conversion must still be valid in that later memory. -/
structure Argument (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat)
    (d : ScalarDecl) where
  private mk ::
  source : CExpr (ScopedDraft scope) d.type
  code : statement
  slot : ident
  register : Ctypes.type
  origin : CExpr (ScopedDraft scope) d.type → statement → Prop
  original : origin source code
  base : RStore [StepCost, Storage]
  extra : RStore ctx.rs
  pre : Entry I
  post : I → temp_env → mem → trace → temp_env → mem → Int → Prop
  execute : ∀ i xi g f k e le m, pre i xi g e le m →
    Executes (required extras) (withExtras base extra) (size i) xi g f k e le m code
      (fun tr last after => ∃ x, post i le m tr last after x)
  convert : ∀ i le m tr last after x, post i le m tr last after x →
    scalarRange d.kind x ∧ ∃ raw, PTree.get slot last = some raw ∧
      ∀ memory, Cop.sem_cast raw register (scalarExprType d) memory = some (scalarDatum d.kind x)

namespace Argument

variable {d : ScalarDecl} {extra : RStore ctx.rs} {pre : Entry I} {post : I → temp_env → mem → Post}

/-- All source and destination widths, including narrowing. Keep the
converted argument in the source syntax and the pre-conversion slot
in the Clight argument list. -/
def integer {sz sg} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {origin : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    (dst : IntKind) (slot : ident)
    (op : Certified (estimates ctx extra) extras a origin size pre post)
    (result : Delivers post slot (.ofCType sz sg)) :
    Argument ctx extras size (.integer (.fixed dst)) := by
  let converted : CExpr (ScopedDraft scope) (CIntType dst.size dst.signed) :=
    .cast a (.integer dst.size dst.signed)
  refine ⟨converted,op.code,slot,intType (.ofCType sz sg),
    (fun src code => src = converted ∧ origin a code),⟨rfl,op.original⟩,op.bounds,extra,pre,
    (fun i le m tr last after x => post i le m tr last after ∧
      ∃ y, HoldsInt last slot (.ofCType sz sg) y ∧ x = convertInt dst y),?_,?_⟩
  · intro i xi g f k e le m h
    apply Total.weaken (op.execute i xi g f k e le m h)
    rintro xs last ⟨⟨le',m',eq,out⟩,cost⟩
    obtain ⟨y,held⟩ := result i _ _ _ _ _ out
    exact ⟨⟨le',m',eq,_,out,y,held,rfl⟩,cost⟩
  · rintro _ _ _ _ _ _ _ ⟨_,y,held,rfl⟩
    exact ⟨convert_range dst y,_,held.2,int_cast _ dst held.1⟩

/-- A scalar already at its parameter type. This also covers both
floating formats and unsigned character bytes. -/
def scalar {a : CExpr (ScopedDraft scope) d.type}
    {origin : CExpr (ScopedDraft scope) d.type → statement → Prop}
    (slot : ident) (op : Certified (estimates ctx extra) extras a origin size pre post)
    (result : ∀ i le m tr last after, post i le m tr last after →
      ∃ x, scalarRange d.kind x ∧ PTree.get slot last = some (scalarDatum d.kind x)) :
    Argument ctx extras size d := by
  refine ⟨a,op.code,slot,scalarExprType d,origin,op.original,op.bounds,extra,pre,
    (fun i le m tr last after x => post i le m tr last after ∧ scalarRange d.kind x ∧
      PTree.get slot last = some (scalarDatum d.kind x)),?_,?_⟩
  · intro i xi g f k e le m h
    apply Total.weaken (op.execute i xi g f k e le m h)
    rintro xs last ⟨⟨le',m',eq,out⟩,cost⟩
    obtain ⟨x,range,held⟩ := result i _ _ _ _ _ out
    exact ⟨⟨le',m',eq,x,out,range,held⟩,cost⟩
  · rintro _ _ _ _ _ _ x ⟨_,range,held⟩
    refine ⟨range,_,held,fun m => ?_⟩
    have cast := scalar_cast d range m
    rw [scalar_unqualified] at cast
    exact cast

def checked (extra : RStore ctx.rs) [support : SupportsPure extras extra]
    {bindings : I → IntegerBindings} {value : I → d.Value}
    (a : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64) (slot : ident)
    (fresh : ∀ i, Control.FreshFor slot (bindings i))
    (resources : CExpr.ResourceProof ctx a.term.expr) : Argument ctx extras size d :=
  scalar (ctx := ctx) (extra := extra) slot
    (@certifyScalarIn scope I bindings d value (estimates ctx extra) extras support size a (resources.transfer rfl) slot fresh) (by
      rintro i le m tr last after ⟨⟨_,_,v,rep,rfl⟩,_⟩
      obtain ⟨x,range,rfl⟩ := scalar_result rep
      exact ⟨x,range,PTree.gss _ _ _⟩)

end Argument
end LeanC.Native.Resource
