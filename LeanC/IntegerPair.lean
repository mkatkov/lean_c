import LeanC.BinaryInteger
import LeanC.IntegerCall
import LeanC.OperationSequence

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Resource

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {sz sz' : CIntSize} {sg sg' : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {l : Control a} {t : Control b} {k r j s d : IntKind}
    {x y w v z : I → Int} {f : IntegerCall.Callee scope k r} {g : IntegerCall.Callee scope j s} {left : Body k r x y} {right : Body j s w v}
    {one : Prepared ctx l bindings x f left} {two : Prepared ctx t bindings w g right}

/-- One context slot denotes one signature, body and cost contract. The proofs
of definedness can concern different inputs to the same function. -/
def Compatible (f : Callee scope k r) (left : Body k r x y) (g : Callee scope j s) (right : Body j s w v) :=
  f.toNat ≠ g.toNat ∨ (k = j ∧ r = s ∧ left.term.tree = right.term.tree ∧ contract left = contract right)

def Together (_one : Prepared ctx l bindings x f left) (_two : Prepared ctx t bindings w g right) :=
  Compatible f left g right

theorem Prepared.together (one : Prepared ctx l bindings x f left) (two : Prepared ctx t bindings w g right)
    (ok : Compatible f left g right := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    Together one two := ok

namespace Together

structure Binary (_pair : Together one two) (op : BinaryInteger r s d) (z : I → Int) : Prop where
  defined : ∀ i, op.Apply (y i) (v i) (z i)
  resources : CExpr.ResourceProof ctx (op.source (invoke f a left) (invoke g b right))

theorem binary (pair : Together one two) (op : BinaryInteger r s d)
    (defined : ∀ i, op.Apply (y i) (v i) (z i))
    (resources : CExpr.ResourceProof ctx (op.source (invoke f a left) (invoke g b right)) :=
      by exact sourceResources) :
    pair.Binary op z := ⟨defined,resources⟩

theorem binaryConstant
    {one : Prepared (CExpr.constantLimits scope) l bindings x f left}
    {two : Prepared (CExpr.constantLimits scope) t bindings w g right}
    (pair : Together one two) (op : BinaryInteger r s d)
    (defined : ∀ i, op.Apply (y i) (v i) (z i)) : pair.Binary op z := by
  refine ⟨defined,CExpr.fixedResources fun n => ?_⟩
  rw [(op.charges _ _ n).1,(op.charges _ _ n).2,(op.charges _ _ 0).1,(op.charges _ _ 0).2,
    (charges l f left n 0).1,(charges l f left n 0).2,(charges l f left 0 0).1,
    (charges l f left 0 0).2,(charges t g right n 0).1,(charges t g right n 0).2,
    (charges t g right 0 0).1,(charges t g right 0 0).2,(l.constant n).1,(t.constant n).1]
  exact ⟨rfl,rfl⟩

end Together
end LeanC.Native.IntegerCall
