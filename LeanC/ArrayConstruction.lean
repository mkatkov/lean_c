import LeanC.FieldConstruction
import LeanC.ControlConstruction

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}

structure ArrayAccess (d : ScalarDecl) (base : CVarRef (ScopedDraft scope) S)
    (source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n))
    (path : List Nat) (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs) : Prop
    extends DeclaredPath base source path u' tag v ds where
  plain : ∃ s, inspect (root u' tag v ds) source = some s ∧ PlainArray s d n

namespace ArrayAccess

/-- A partially initialized array. Known cells must be representable.
The selected element must be known on the path that reaches it. -/
structure Reads (d : ScalarDecl) (values : I → Fin n → Option Int)
    (index : I → Fin n) (value : I → Int) : Prop where
  domain : Nonempty I
  valid : ∀ i j x, values i j = some x → scalarRange d.kind x
  selected : ∀ i, values i (index i) = some (value i)

theorem Reads.result {index : I → Fin n} (h : Reads d values index value) (i : I) :
    scalarRange d.kind (value i) := h.valid i _ _ (h.selected i)

theorem reads [Nonempty I] {index : I → Fin n} {data : I → Fin n → Int}
    (valid : ∀ i j, scalarRange d.kind (data i j)) :
    Reads d (fun i j => some (data i j)) index (fun i => data i (index i)) :=
  ⟨inferInstance,fun i j _ h => Option.some.inj h ▸ valid i j, fun _ => rfl⟩

variable {access : ArrayAccess d base source path u' tag v ds} {j : Fin n}

structure PreparedIndex (ctx : ScopedDraft scope) (_a : ArrayAccess d base source path u' tag v ds)
    (values : I → Fin n → Option Int) (j : Fin n) (value : I → Int) : Prop where
  read : Reads d values (fun _ => j) value
  resources : CExpr.ResourceProof ctx (.index source rfl j : CExpr (ScopedDraft scope) d.type)

theorem prepareIndex (a : ArrayAccess d base source path u' tag v ds)
    (ctx : ScopedDraft scope) (read : Reads d values (fun _ => j) value)
    (resources : CExpr.ResourceProof ctx (.index source rfl j : CExpr (ScopedDraft scope) d.type) :=
      by exact sourceResources) : a.PreparedIndex ctx values j value := ⟨read,resources⟩

theorem prepareIndexConstant (a : ArrayAccess d base source path u' tag v ds)
    (read : Reads d values (fun _ => j) value) :
    a.PreparedIndex (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) values j value :=
  ⟨read,CExpr.constantResources fun m =>
    ⟨congrArg Nat.succ (a.constant m).1,(a.constant m).2⟩⟩

variable {sz : CIntSize} {sg : Bool} {ix : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control ix} {env : I → IntegerBindings} {index : I → Fin n}

structure PreparedRead (ctx : ScopedDraft scope) (_a : ArrayAccess d base source path u' tag v ds)
    (values : I → Fin n → Option Int) (tree : Control ix) (env : I → IntegerBindings)
    (index : I → Fin n) (value : I → Int) : Prop where
  read : Reads d values index value
  run : ∀ i, ∃ tests, Control.EvalIn (env i) tree (index i).val tests
  resources : CExpr.ResourceProof ctx (.indexAt source rfl ix : CExpr (ScopedDraft scope) d.type)

theorem prepareRead (a : ArrayAccess d base source path u' tag v ds)
    (ctx : ScopedDraft scope) (read : Reads d values index value)
    (run : ∀ i, ∃ tests, Control.EvalIn (env i) tree (index i).val tests)
    (resources : CExpr.ResourceProof ctx (.indexAt source rfl ix : CExpr (ScopedDraft scope) d.type) :=
      by exact sourceResources) : a.PreparedRead ctx values tree env index value := ⟨read,run,resources⟩

theorem prepareReadConstant (a : ArrayAccess d base source path u' tag v ds)
    (read : Reads d values index value)
    (run : ∀ i, ∃ tests, Control.EvalIn (env i) tree (index i).val tests) :
    a.PreparedRead (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) values tree env index value := by
  refine ⟨read,run,CExpr.constantResources fun m => ?_⟩
  simp only [exprTimeFn,exprMemFn,(a.constant m).1,(a.constant m).2,
    (tree.constant m).1,(tree.constant m).2,Nat.max_self,and_self]

end ArrayAccess
end LeanC.Native.Aggregate
