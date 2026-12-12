import LeanC.Native.BinaryInteger
import LeanC.Native.Arguments

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.Events (E0 Eapp)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {extras : Rules ctx.rs} {size : I → Nat} {k j d : IntKind}

namespace BinaryInteger

abbrev Operand (ctx : ScopedDraft scope) (extras : Rules ctx.rs) (size : I → Nat) (k : IntKind) :=
  Argument ctx extras size (.integer (.fixed k))

def read (a : Operand ctx extras size k) :=
  expr.Ecast (.Etempvar a.slot a.register) (intType k)

theorem read_exact {a : Operand ctx extras size k} {i le m tr mid next x last}
    (run : a.post i le m tr mid next x)
    (kept : PTree.get a.slot last = PTree.get a.slot mid) (g : genv) (e : env) (after : mem) :
    InRange k x ∧ ExactValue g e last after (read a) (intValue k x) := by
  obtain ⟨range,v,saved,cast⟩ := a.convert _ _ _ _ _ _ _ run
  exact ⟨range,cast_exact _ (temp_exact a.register (kept.trans saved)) (cast after)⟩

variable (a : Operand ctx extras size k) (b : Operand ctx extras size j)

def operands := Arguments.cons a (.cons b .nil)

def code (op : BinaryInteger k j d) (dst : ident) :=
  (operands a b).wrap (.Sset dst (.Ebinop op.target (read a) (read b) (intType d)))

/-- Check the operator on jointly reachable values. The second operand
runs in the memory and temporaries left by the first one. -/
def Defined (op : BinaryInteger k j d) (i : I) (le : temp_env) (m : mem) :=
  ∀ first mid next x rest last after y,
    a.post i le m first mid next x → b.post i mid next rest last after y →
      ∃ z, op.Apply x y z

def Result (op : BinaryInteger k j d) (dst : ident)
    (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr out after => ∃ first mid next x rest last y z,
    a.post i le m first mid next x ∧ b.post i mid next rest last after y ∧
    op.Apply x y z ∧ InRange d z ∧ tr = Eapp first rest ∧ out = PTree.set dst (intValue d z) last

theorem delivers (op : BinaryInteger k j d) (dst : ident) :
    Delivers (op.Result a b dst) dst d := by
  rintro _ _ _ _ _ _ ⟨_,_,_,_,_,_,_,z,_,_,_,range,_,rfl⟩
  exact ⟨z,range,PTree.gss _ _ _⟩

@[instance_reducible] def context := estimates ctx ((operands a b).extra ctx.store)

def bounds := (operands a b).bounds oneStepCosts

theorem costs (n : Nat) :
    let usage := bounds a b
    let left := a.base.get (.tail .head)
    let right := b.base.get (.tail .head)
    let memory := usage.get (.tail .head)
    (usage.get .head).val n = (a.base.get .head).val n + (b.base.get .head).val n + 5 ∧
    memory.peak.val n = max (left.peak.val n)
      (left.retained.val n + max (right.peak.val n) (right.retained.val n)) ∧
    memory.retained.val n = left.retained.val n + right.retained.val n := by
  unfold bounds operands
  rw [Arguments.bounds,Arguments.bounds,Arguments.bounds]
  generalize a.base = l
  generalize b.base = r
  cases l with | cons lt ls =>
  cases ls with | cons lp tail =>
  cases tail
  cases r with | cons rt rs =>
  cases rs with | cons rp tail =>
  cases tail
  exact ⟨binary_steps _ _ _ _ _ _ _,binary_storage _ _ _ _ _ _ _⟩

end BinaryInteger

open BinaryInteger (Operand operands)

/-- Evaluate both operands once and apply the selected rule to the
saved, explicitly converted results. All resources flow through the
same ordered evaluations as for a typed two-argument call. -/
def certifyBinaryIn (op : BinaryInteger k j d) (a : Operand ctx extras size k)
    (b : Operand ctx extras size j) (resources : CExpr.ResourceProof ctx (op.source a.source b.source))
    (dst : ident)
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i)) :
    Certified (BinaryInteger.context a b) extras (op.source a.source b.source)
      (fun src code => src = op.source a.source b.source ∧ (operands a b).origins ∧
        code = op.code a b dst)
      size (fun i xi g e le m => (operands a b).Ready i xi g e le m ∧ op.Defined a b i le m)
      (op.Result a b dst) := by
  refine ⟨resources.transfer rfl, _,BinaryInteger.bounds a b,⟨rfl,(operands a b).original,rfl⟩,?_⟩
  rintro i xi g f cont e le m ⟨ready,defined⟩
  apply Arguments.execute (as := operands a b) (i := i) (base := oneStepCosts)
    (more := ctx.store) (tick i) ready
  rintro _ last after _ ⟨first,mid,next,x,_,_,ax,⟨rest,_,_,y,_,_,right,
    ⟨rfl,rfl,rfl,rfl⟩,_,rfl,rfl⟩,kept,rfl,rfl⟩
  obtain ⟨z,value⟩ := defined _ _ _ _ _ _ _ _ ax right
  obtain ⟨rx,vx⟩ := BinaryInteger.read_exact (a := a) ax kept g e after
  obtain ⟨ry,vy⟩ := BinaryInteger.read_exact (a := b) (last := last) right rfl g e after
  obtain ⟨range,eval⟩ := op.correct rx ry value g.genv_cenv after
  apply Executes.set (binary_exact (intType d) vx vy eval)
  · apply tick i
    rfl
  · refine ⟨first,mid,next,x,rest,last,y,z,ax,right,value,range,?_,rfl⟩
    rw [CompCert4Lean.Common.Events.E0_right,CompCert4Lean.Common.Events.E0_right]

end LeanC.Native.Resource
