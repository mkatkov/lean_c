import LeanC.Native.BranchResources

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {Y : Type v} {N : Type w}

/-- Change only the stored bounds. Both operands share the scope, literal
pool and the interpretation of every resource. -/
@[instance_reducible] def estimates (ctx : ScopedDraft scope) (cost : RStore ctx.rs) : ScopedDraft scope :=
  {ctx with store := cost}

@[instance_reducible] def choiceContext (ctx : ScopedDraft scope) (extras : Rules ctx.rs)
    (yes no : RStore ctx.rs) : ScopedDraft scope :=
  estimates ctx (branchExtras extras ctx.store yes no)

/-- The guard has a pure integer lowering. Each result arm is a certified
computation in its own domain. Map inputs and prove the result only under
the condition that selects that arm. The arms have already undergone the
usual arithmetic conversions and write the same result temporary. -/
def certifyBranchIn {gs gb sz sg}
    {guard : CExpr (ScopedDraft scope) (CIntType gs gb)}
    {yes no : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {yProof nProof : CExpr (ScopedDraft scope) (CIntType sz sg) → statement → Prop}
    {ys : Y → Nat} {ns : N → Nat} {yp : Entry Y} {np : Entry N}
    {yq : Y → temp_env → mem → Post} {nq : N → temp_env → mem → Post}
    {bindings : I → IntegerBindings} {test value : I → Int} {tests : I → Nat}
    (ctx : ScopedDraft scope) (resources : CExpr.ResourceProof ctx (.tern guard yes no))
    (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    {yc nc : RStore ctx.rs} (size : I → Nat) (dst : ident) (p : Control guard)
    (run : ∀ i, Control.EvalIn (bindings i) p (test i) (tests i))
    (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg)
    (left : Certified (estimates ctx yc) extras yes yProof ys yp yq)
    (right : Certified (estimates ctx nc) extras no nProof ns np nq)
    (whenYes : ∀ i, test i ≠ 0 → Y) (whenNo : ∀ i, test i = 0 → N)
    (sizeYes : ∀ i h, ys (whenYes i h) = size i)
    (sizeNo : ∀ i h, ns (whenNo i h) = size i)
    (resultYes : ∀ i h le m tr le' m', yq (whenYes i h) le m tr le' m' →
      InRange (.ofCType sz sg) (value i) ∧
      PTree.get dst le' = some (intValue (.ofCType sz sg) (value i)))
    (resultNo : ∀ i h le m tr le' m', nq (whenNo i h) le m tr le' m' →
      InRange (.ofCType sz sg) (value i) ∧
      PTree.get dst le' = some (intValue (.ofCType sz sg) (value i))) :
    Certified (choiceContext ctx extras yc nc) extras (.tern guard yes no)
      (fun src code => src = .tern guard yes no ∧ code = branchCode p left.code right.code ∧
        promoteInt (.ofCType sz sg) = .ofCType sz sg ∧
        (∀ i, Control.EvalIn (bindings i) p (test i) (tests i)) ∧
        yProof yes left.code ∧ nProof no right.code)
      size
      (fun i xi ge e le m => IntegerMatches (bindings i) le ∧
        if h : test i ≠ 0 then yp (whenYes i h) xi ge e le m
        else np (whenNo i (Decidable.of_not_not h)) xi ge e le m)
      (fun i le m tr le' m' =>
        (InRange (.ofCType sz sg) (value i) ∧ PTree.get dst le' = some (intValue (.ofCType sz sg) (value i))) ∧
        if h : test i ≠ 0 then yq (whenYes i h) le m tr le' m'
        else nq (whenNo i (Decidable.of_not_not h)) le m tr le' m') := by
  refine ⟨resources.transfer rfl, branchCode p left.code right.code, branchBounds p left.bounds right.bounds,
    ⟨rfl, rfl, wide, run, left.original, right.original⟩, ?_⟩
  rintro i xi ge fn k e le m ⟨matched, ready⟩
  apply Executes.branch (extras := extras) (guardCost := ctx.store) (yesCost := yc) (noCost := nc)
    (run i) matched
  · intro h
    rw [dite_eq_left h] at ready
    have actual := left.execute (whenYes i h) xi ge fn k e le m ready
    rw [sizeYes] at actual
    apply Total.weaken actual
    rintro xs last ⟨⟨le',m',eq,ok⟩,cost⟩
    exact ⟨⟨le',m',eq,resultYes i h _ _ _ _ _ ok,by rw [dite_eq_left h]; exact ok⟩,cost⟩
  · intro h
    rw [dite_eq_right (fun nz => nz h)] at ready
    have actual := right.execute (whenNo i h) xi ge fn k e le m ready
    rw [sizeNo] at actual
    apply Total.weaken actual
    rintro xs last ⟨⟨le',m',eq,ok⟩,cost⟩
    exact ⟨⟨le',m',eq,resultNo i h _ _ _ _ _ ok,by rw [dite_eq_right (fun nz => nz h)]; exact ok⟩,cost⟩

end LeanC.Native.Resource
