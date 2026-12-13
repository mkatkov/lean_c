import LeanC.Native.CompositeOrder

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel

/-- Retain the actual member encoding and inherited qualifier. This also
keeps character and byte declarations distinct on the source side. -/
abbrev Selection := Bool × ((α : Type) × MemberEncoding α)

def root (u : Bool) (tag : Nat) (v : Bool) (ds : MemberEncodings fs) : Selection :=
  (false, ⟨_, .composite u tag v ds⟩)

def lookup (v : Bool) : {fs : List Type} → MemberEncodings fs → Nat → Option Selection
  | _, .nil, _ => none
  | _, .cons hd _, 0 => some (v, ⟨_, hd⟩)
  | _, .cons _ tl, i+1 => lookup v tl i

theorem lookup_exact (v : Bool) (ds : MemberEncodings fs) (i : Nat) (s : Selection)
    (h : lookup v ds i = some s) :
    s.1 = v ∧ ds.checked[i]? = some ⟨s.2.2.spec, s.2.2.valid⟩ ∧
      ∀ r ∈ s.2.2.collect row, r ∈ ds.collect row := by
  induction ds using MemberEncodings.rec (motive_1 := fun _ _ => True) generalizing i with
  | scalar | composite | bits | array => trivial
  | nil => cases h
  | cons hd tl _ ih =>
    cases i with
    | zero =>
      cases h
      exact ⟨rfl, rfl, fun _ h => List.mem_append_left _ h⟩
    | succ i =>
      obtain ⟨vol, found, deps⟩ := ih i h
      exact ⟨vol, found, fun _ h => List.mem_append_right _ (deps _ h)⟩

def child : Selection → Nat → Option Selection
  | (parent, ⟨_, .composite _ _ v ds⟩), i => lookup (v || parent) ds i
  | _, _ => none

def declared (s : Selection) : Type :=
  if s.1 then s.2.2.inheritVolatile else s.2.1

def resultType : Selection → Type
  | (parent, ⟨_, .bits c w _ _⟩) => c.resultType w parent
  | (parent, ⟨_, .scalar d⟩) => d.data.type parent
  | (parent, ⟨_, @MemberEncoding.array _ _ d n _⟩) => CGlobalStaticMemoryBlock (d.data.type parent) n
  | (parent, ⟨_, .composite (fields := fs) u tag v _⟩) => nativeAggregateType fs u tag (v || parent)

variable {Γ : Type u} [CContext Γ]

/-- Either the object itself occupies a slot, or the slot holds the
address of the object. The same field chain follows both roots. -/
inductive FieldRoot {Γ : Type u} [CContext Γ] : {S : Type} → [IsCType S] → CExpr Γ S → Prop where
  | direct {S : Type} [IsCType S] (r : CVarRef Γ S) : FieldRoot (.var r)
  | indirect {S : Type} [IsCType S] (p : CVarRef Γ (CPointerType S)) :
      FieldRoot (.deref (.var p) : CExpr Γ S)

def variableSlot {α : Type} [IsCType α] : CExpr Γ α → Option Nat
  | .var r => some r.toNat
  | _ => none

def inspect (first : Selection) {α : Type} [IsCType α] : CExpr Γ α → Option Selection
  | .var _ => some first
  | @CExpr.deref _ _ _ _ _ p => (variableSlot p).map (fun _ => first)
  | @CExpr.field _ _ _ _ _ _ _ e i _ _ _ => (inspect first e).bind (fun s => child s i)
  | _ => none

/-- Compare each constructor's claimed member and result types with the
original declaration. This guards against custom field tables giving a
different meaning to the same index. No Clight premise occurs here. -/
def Agrees (first : Selection) {α : Type} [IsCType α] : CExpr Γ α → Prop
  | .var _ => resultType first = α
  | @CExpr.deref _ _ _ _ _ p => (variableSlot p).isSome ∧ resultType first = α
  | @CExpr.field _ _ _ _ _ _ _ e i member _ _ =>
    Agrees first e ∧ ∃ s, (inspect first e).bind (fun p => child p i) = some s ∧
      declared s = member ∧ resultType s = α ∧ padding s.2.2.spec = false
  | _ => False

end LeanC.Native.Aggregate
