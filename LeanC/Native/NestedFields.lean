import LeanC.Native.FieldPath
import LeanC.Native.FieldLocation

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def annotation (s : Selection) := selectedType s.1 s.2.2.spec

variable {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef Γ S} {source : CExpr Γ α} {path : List Nat}

/-- Walk the original expression. Keep the actual declaration at each step
so that a child is always selected from its own parent's member list. -/
def lowerPath (first : Selection) {β : Type} [IsCType β] : CExpr Γ β → Option (Selection × expr)
  | .var r => some (first, localPlace (tempId r.toNat) (annotation first))
  | @CExpr.deref _ _ _ _ _ p => (variableSlot p).map fun slot =>
      (first, indirectPlace (localPlace (tempId slot) (.Tpointer (annotation first) noattr)) (annotation first))
  | @CExpr.field _ _ _ _ _ _ _ e i _ _ _ => do
      let (p, a) ← lowerPath first e
      let s ← child p i
      return (s, fieldCode a s.1 i ⟨s.2.2.spec,s.2.2.valid⟩)
  | _ => none

variable {origin : CExpr Γ S}

theorem FieldRoot.lowered (rooted : FieldRoot origin) (p : SelectionFrom origin source path)
     (first : Selection)
    (ok : Agrees first source) :
    ∃ s code, lowerPath first source = some (s,code) ∧ inspect first source = some s ∧
      resultType s = α ∧ typeof code = annotation s := by
  induction p with
  | here =>
    cases rooted with
    | direct => exact ⟨_,_,rfl,rfl,ok,rfl⟩
    | indirect => exact ⟨_,_,rfl,rfl,ok.2,rfl⟩
  | field prior i member ih =>
    obtain ⟨parent, s, found, _, result, _⟩ := ok
    obtain ⟨prev, code, lowered, input, _, _⟩ := ih parent
    rw [input, Option.bind_some] at found
    exact ⟨s, fieldCode code s.1 i ⟨s.2.2.spec,s.2.2.valid⟩, by simp [lowerPath, lowered, found],
      by simp [inspect, input, found], result, rfl⟩

theorem lowerPath_ok (p : LocalSelection base source path) (first : Selection)
    (ok : Agrees first source) :
    ∃ s code, lowerPath first source = some (s,code) ∧ inspect first source = some s ∧
      resultType s = α ∧ typeof code = annotation s :=
  (FieldRoot.direct base).lowered p first ok

variable {rows : List Row} {ge : genv} {first s : Selection} {code : expr}

/-- Lvalue semantics relative to the actual local binding. The same
mathematical byte offset determines the range, alignment and Clight pointer. -/
def Located (ge : genv) (slot : Nat) (first s : Selection) (code : expr) : Prop :=
  ∃ off bf, Slice s.2.2.spec bf ∧ SliceFits bf ∧
    Within ge.genv_cenv (annotation first) (annotation s) off ∧
    coordinates ge.genv_cenv code = some (off,bf) ∧ ∀ {e : env} {b : block},
    PTree.get (tempId slot) e = some (b, annotation first) →
    ∀ le m, ExactLocation ge e le m code b (Ptrofs.repr (zOfInt off)) bf

/-- Every field step transports an exact root location. Only the
initial expression depends on whether the object is a local or is
reached through a pointer parameter. -/
def LocatedFrom (ge : genv) (start : expr) (first s : Selection) (code : expr) : Prop :=
  ∃ off bf, Slice s.2.2.spec bf ∧ SliceFits bf ∧
    Within ge.genv_cenv (annotation first) (annotation s) off ∧
    coordinates ge.genv_cenv code = some (off,bf) ∧ ∀ {e le m b},
    ExactLocation ge e le m start b (Ptrofs.repr (zOfInt 0)) .Full →
    ExactLocation ge e le m code b (Ptrofs.repr (zOfInt off)) bf

private theorem located_child (built : Built rows ge.genv_cenv) {start : expr}
    {parent : Selection} {a : expr} {i : Nat}
    (prior : LocatedFrom ge start first parent a)
    (present : ∀ r ∈ parent.2.2.collect row, r ∈ rows)
    (ty : typeof a = annotation parent) (selected : child parent i = some s)
    (named : padding s.2.2.spec = false) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧
      LocatedFrom ge start first s (.Efield a (tempId i) (annotation s)) := by
  obtain ⟨v, _, member⟩ := parent
  cases member with
  | scalar | bits | array => cases selected
  | composite u tag vol ds =>
    obtain ⟨same, atIndex, deps⟩ := lookup_exact (vol || v) ds i s selected
    have declared := present (row u tag ds) (List.mem_append_right _ (.head _))
    refine ⟨fun r h => present r (List.mem_append_left _ (deps _ h)), ?_⟩
    obtain ⟨x, bf, shape, _, parentRange, priorCoord, loc⟩ := prior
    change bf = .Full at shape
    subst bf
    have index : (row u tag ds).2.2[i]? = some (⟨s.2.2.spec, s.2.2.valid⟩ : CheckedMember) := atIndex
    obtain ⟨_, off, slice, bits, fits, fieldRange, childCoord, place⟩ := built.field declared index named (v := vol || v) ty
    refine ⟨x + intOfZ off, slice, bits, fits, ?_, ?_, ?_⟩
    · rw [ty] at fieldRange
      unfold annotation
      rw [same]
      exact parentRange.trans fieldRange
    · unfold annotation
      rw [same]
      exact childCoord priorCoord
    · intro e le m b binding
      unfold annotation
      rw [same, ← add_offset]
      exact place (loc binding)

theorem FieldRoot.location {start : expr} (rooted : FieldRoot origin)
    (p : SelectionFrom origin source path)
    (initial : lowerPath first origin = some (first,start))
    (built : Built rows ge.genv_cenv)
    (present : ∀ r ∈ first.2.2.collect row, r ∈ rows) (whole : Slice first.2.2.spec .Full)
    (ok : Agrees first source) (lowered : lowerPath first source = some (s,code)) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧ LocatedFrom ge start first s code := by
  induction p generalizing s code with
  | here =>
    obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (initial.symm.trans lowered))
    refine ⟨present,0,.Full,whole,trivial,Within.refl _ _,?_,fun h => h⟩
    cases rooted <;> cases initial <;> rfl
  | field prior i member ih =>
    obtain ⟨parent, cur, found, _, _, named⟩ := ok
    obtain ⟨prev, a, h, input, _, ty⟩ := rooted.lowered prior first parent
    rw [input, Option.bind_some] at found
    obtain ⟨deps, loc⟩ := ih parent h
    simp [lowerPath, h, found] at lowered
    obtain ⟨rfl, rfl⟩ := lowered
    exact located_child built loc deps ty found named

theorem path_location (p : LocalSelection base source path) (built : Built rows ge.genv_cenv)
    (present : ∀ r ∈ first.2.2.collect row, r ∈ rows) (whole : Slice first.2.2.spec .Full)
    (ok : Agrees first source) (lowered : lowerPath first source = some (s,code)) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧ Located ge base.toNat first s code := by
  obtain ⟨deps,off,bf,slice,fits,inside,coord,loc⟩ :=
    (FieldRoot.direct base).location p (start := localPlace (tempId base.toNat) (annotation first))
      rfl built present whole ok lowered
  exact ⟨deps,off,bf,slice,fits,inside,coord,fun binding le m => loc (exact_local ge _ le m binding)⟩

variable {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}

/-- Both target outputs are computed from the source declaration and the
original path. A surrounding function can allocate the local in any
duplicate-free frame and use the result at any matching binding. -/
structure PathCorrect (base : CVarRef Γ S) (source : CExpr Γ α) (path : List Nat)
    (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs)
    (ce : composite_env) (out : Selection × expr) : Prop where
  original : LocalSelection base source path
  agrees : Agrees (root u' tag v ds) source
  registration : Built (declarations u' tag ds) ce
  lowering : lowerPath (root u' tag v ds) source = some out
  sourceType : resultType out.1 = α
  targetType : typeof out.2 = annotation out.1
  exact : ∀ ge : genv, ge.genv_cenv = ce →
    Located ge base.toNat (root u' tag v ds) out.1 out.2

/-- Choose the unique output of the same field traversal for either
starting expression. The caller supplies only source evidence. -/
def FieldRoot.compile (rooted : FieldRoot origin) (p : SelectionFrom origin source path)
    (first : Selection) (ok : Agrees first source) :
    {out : Selection × expr // lowerPath first source = some out ∧ inspect first source = some out.1 ∧
      resultType out.1 = α ∧ typeof out.2 = annotation out.1} := by
  have h := rooted.lowered p first ok
  have present : (lowerPath first source).isSome := by
    obtain ⟨_,_,found,_⟩ := h
    simp [found]
  refine ⟨_,(Option.some_get present).symm,?_⟩
  obtain ⟨s,a,found,prop⟩ := h
  rw [Option.some.inj ((Option.some_get present).trans found)]
  exact prop

def certifyPath (u' : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs)
    (p : LocalSelection base source path) (ok : Agrees (root u' tag v ds) source)
    (unique : UniqueTags (declarations u' tag ds) := by decide) :
    { out : composite_env × (Selection × expr) //
      PathCorrect base source path u' tag v ds out.1 out.2 } := by
  let ce := register u' tag ds unique
  let out := (FieldRoot.direct base).compile p _ ok
  obtain ⟨eq,_,result,ty⟩ := out.property
  refine ⟨(ce.val,out.val),p,ok,ce.property,eq,result,ty,?_⟩
  · intro ge same
    have built : Built (declarations u' tag ds) ge.genv_cenv := same.symm ▸ ce.property
    exact (path_location (first := root u' tag v ds) p built (fun _ h => List.mem_eraseDups.mpr h) rfl ok eq).2

end LeanC.Native.Aggregate
