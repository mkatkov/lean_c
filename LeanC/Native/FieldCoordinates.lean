import LeanC.Native.FieldLayout

namespace LeanC.Native.Aggregate.FieldLayout
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Coqlib (align floor)
open Layout

variable {ce : composite_env} {t : Table} {rows : List Row} {ds : List CheckedMember}

open CompCert4Lean.Cfrontend.Clight

theorem ready_target (ce : composite_env) (d : NativeMember) :
    Ready (target ce) ce d := by cases d <;> first | rfl | trivial

private theorem plain_place (ce : composite_env) (ty : Ctypes.type) (pos : Z) :
    intOfZ (ZArith.BinInt.Z.div (align pos (bitalignof ce ty)) eight) =
    alignUp (intOfZ pos) (intOfZ (alignof ce ty) * 8) / 8 := by
  rw [div8,roundUp _ _ (plainAlignment ce ty),bit_alignment]

theorem place_eq {i : Nat} {d : CheckedMember} {pos off : Z} {bf : bitfield}
    (ok : layout_field ce pos (lowerMember i d) = .OK (off,bf)) :
    place (target ce) (intOfZ pos) d.val = (intOfZ off,positionOf bf) := by
  have eq := dimensions_eq i d (ready_target ce d.val)
  obtain ⟨m,h⟩ := d
  cases m with
  | bitField k w v p =>
    simp only [lowerMember,layout_field] at ok
    split at ok
    · contradiction
    split at ok
    · contradiction
    split at ok
    · rename_i le _
      cases ok
      simp only [ZArith.BinInt.Z.le,plus,boundary_eq,bitAlignment,intOfZ_zOfInt] at le
      simp only [place,ite_eq_left le,positionOf,div8,minus,boundary_eq]
    · rename_i lt _
      cases ok
      simp only [ZArith.BinInt.Z.lt, ZArith.BinInt.Z.gt,plus,boundary_eq,bitAlignment,intOfZ_zOfInt] at lt
      simp only [place,ite_eq_right (Int.not_le_of_gt lt),positionOf,div8,plus,boundary_eq,bitAlignment]
      rfl
  | scalarField m =>
    cases m
    cases ok
    simp only [place,eq]
    exact Prod.ext (plain_place _ _ _).symm rfl
  | compositeField | arrayField =>
    cases ok
    simp only [place,eq]
    exact Prod.ext (plain_place _ _ _).symm rfl

theorem offset_eq {i : Nat} {d : CheckedMember} {u : Bool} {off : Z} {bf : bitfield}
    (present : ds[i]? = some d)
    (ok : offsetFrom ce u .Z0 (tempId i) (lowerMembers 0 ds) = .OK (off,bf)) :
    offset (target ce) u ds i d.val = (intOfZ off,positionOf bf) := by
  have eq := offset_at ce u ds 0 .Z0 present
  rw [Nat.zero_add] at eq
  rw [eq] at ok
  have xy := place_eq ok
  have ready : AllReady (target ce) ce (ds.take i) := fun d _ => ready_target ce d.val
  cases u
  · simp only [position, Bool.false_eq_true, ite_false, endBits_eq ready] at xy
    exact xy
  · exact xy


variable {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef Γ S} {source : CExpr Γ α} {path : List Nat}
    {first s : Selection} {code : expr}

private theorem child_location {parent : Selection} {x : Int} {bf : bitfield} {i : Nat}
    (built : Built rows ce) (prior : coordinates ce code = some (x,bf))
    (slice : Slice parent.2.2.spec bf) (ty : typeof code = annotation parent)
    (present : ∀ r ∈ parent.2.2.collect row, r ∈ rows)
    (selected : child parent i = some s) (named : padding s.2.2.spec = false) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧
      ∃ b, Slice s.2.2.spec b ∧
        coordinates ce (.Efield code (tempId i) (annotation s)) =
          some (x + (step (target ce) parent i s).1,b) ∧
        (step (target ce) parent i s).2 = positionOf b := by
  obtain ⟨v,_,member⟩ := parent
  cases member with
  | scalar | array | bits => cases selected
  | composite u tag vol ds =>
    change bf = .Full at slice
    subst bf
    obtain ⟨_,atIndex,deps⟩ := lookup_exact (vol || v) ds i s selected
    have declared := present (row u tag ds) (List.mem_append_right _ (.head _))
    have index : (row u tag ds).2.2[i]? = some (⟨s.2.2.spec, s.2.2.valid⟩ : CheckedMember) := atIndex
    obtain ⟨co,off,b,found,placed,shape⟩ := built.offset declared index named
    have eq := coordinates_field prior ty found placed (annotation s)
    obtain ⟨_,found',fields,_⟩ := built.registered declared
    cases Option.some.inj (found'.symm.trans found)
    rw [fields] at placed
    have whereAt := offset_eq index placed
    exact ⟨fun r h => present r (List.mem_append_left _ (deps _ h)), b, shape,
      eq.trans (congrArg (fun p => some (x + p,b)) (congrArg Prod.fst whereAt).symm),
      congrArg Prod.snd whereAt⟩

theorem locate_from {origin : CExpr Γ S} (rooted : FieldRoot origin)
    (p : SelectionFrom origin source path) (built : Built rows ce)
    (present : ∀ r ∈ first.2.2.collect row, r ∈ rows) (whole : Slice first.2.2.spec .Full)
    (ok : Agrees first source) (lowered : lowerPath first source = some (s,code)) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧
      ∃ x bf, Slice s.2.2.spec bf ∧ coordinates ce code = some (x,bf) ∧
        locate (target ce) first source = some (x,positionOf bf) := by
  induction p generalizing s code with
  | here =>
    cases rooted <;> cases lowered <;> exact ⟨present,0,.Full,whole,rfl,rfl⟩
  | field prior i member ih =>
    obtain ⟨parent,cur,found,_,_,named⟩ := ok
    obtain ⟨prev,a,h,input,_,ty⟩ := rooted.lowered prior first parent
    rw [input,Option.bind_some] at found
    obtain ⟨deps,x,bf,slice,coord,src⟩ := ih parent h
    simp [lowerPath,h,found] at lowered
    obtain ⟨rfl,rfl⟩ := lowered
    obtain ⟨next,b,shape,eq,pos⟩ := child_location built coord slice ty deps found named
    exact ⟨next,_,b,shape,eq, by simp [locate,src,input,found,pos]⟩

theorem locate_eq (p : LocalSelection base source path) (built : Built rows ce)
    (present : ∀ r ∈ first.2.2.collect row, r ∈ rows) (whole : Slice first.2.2.spec .Full)
    (ok : Agrees first source) (lowered : lowerPath first source = some (s,code)) :
    (∀ r ∈ s.2.2.collect row, r ∈ rows) ∧
      ∃ x bf, Slice s.2.2.spec bf ∧ coordinates ce code = some (x,bf) ∧
        locate (target ce) first source = some (x,positionOf bf) :=
  locate_from (.direct base) p built present whole ok lowered

variable {fs : List Type} {u' v : Bool} {tag : Nat} {members : MemberEncodings fs}
    {out : Selection × expr}

theorem selected (cert : PathCorrect base source path u' tag v members ce out) :
    inspect (root u' tag v members) source = some out.1 := by
  obtain ⟨s,a,lowered,original,_,_⟩ := lowerPath_ok cert.original _ cert.agrees
  cases Option.some.inj (cert.lowering.symm.trans lowered)
  exact original

/-- The original nested field path computes both coordinates before lowering. -/
theorem exact (cert : PathCorrect base source path u' tag v members ce out) :
    ∃ x bf, coordinates ce out.2 = some (x,bf) ∧
      locate (table (declarations u' tag members)) (root u' tag v members) source =
        some (x,positionOf bf) := by
  rw [table_eq (declarations_ordered _ _ _) cert.registration]
  obtain ⟨_,x,bf,_,xy⟩ := locate_eq (first := root u' tag v members) cert.original
    cert.registration (fun _ h => List.mem_eraseDups.mpr h) rfl cert.agrees cert.lowering
  exact ⟨x,bf,xy⟩

end LeanC.Native.Aggregate.FieldLayout
