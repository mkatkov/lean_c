import LeanC.Native.FieldPath
import LeanC.FieldValue

/-!
The source layout consumes the same member encodings used by CExpr.field.
Sizes and alignments are in bytes. The struct cursor counts bits so that
padding and packed fields can share the ordinary declaration order.
-/
namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel

/-- Inherited volatility excludes ordinary reads, even for plain members. -/
def readable (s : Selection) : Option FieldRead :=
  if s.1 then none else fieldReadOf s.2.2.spec

/-- The original member must be a nonvolatile array and no enclosing
selection may have introduced volatility. -/
def PlainArray (s : Selection) (d : ScalarDecl) (n : Nat) :=
  s.1 = false ∧ s.2.2.spec = .arrayField d.kind n false

namespace FieldLayout

/-- Byte size and alignment by tag. Missing tags have the layout of an
incomplete type. Ordered declarations only consult earlier tags. -/
abbrev Table := Nat → Int × Int

def dimensions (t : Table) : NativeMember → Int × Int
  | .scalarField (.plainMember k _) => (scalarObjectBytes k, scalarObjectBytes k)
  | .arrayField k n _ => (scalarObjectBytes k * n, scalarObjectBytes k)
  | .compositeField _ tag _ => t tag
  | .bitField k _ _ _ => (scalarObjectBytes (.scalarInt k), scalarObjectBytes (.scalarInt k))

def boundary (k : IntKind) (pos : Int) := pos / width k * width k

def advance (t : Table) (pos : Int) : NativeMember → Int
  | .bitField k w _ _ =>
    let next := boundary k pos + width k
    if (w : Int) ≤ 0 then alignUp pos (width k)
    else if pos + w ≤ next then pos + w else next + w
  | d => alignUp pos ((dimensions t d).2 * 8) + (dimensions t d).1 * 8

def endBits (t : Table) (pos : Int) : List CheckedMember → Int
  | [] => pos
  | d :: tail => endBits t (advance t pos d.val) tail

def alignment (t : Table) : List CheckedMember → Int
  | [] => 1
  | d :: tail => if padding d.val then alignment t tail
      else max (dimensions t d.val).2 (alignment t tail)

def unionBytes (t : Table) : List CheckedMember → Int
  | [] => 0
  | d :: tail => max (dimensions t d.val).1 (unionBytes t tail)

def measure (t : Table) (u : Bool) (ds : List CheckedMember) : Int × Int :=
  let bytes := if u then unionBytes t ds else (endBits t 0 ds + 7) / 8
  (alignUp bytes (alignment t ds), alignment t ds)

def install (t : Table) (r : Row) : Table :=
  fun tag => if tag = r.1 then measure t r.2.1 r.2.2 else t tag

def table (rows : List Row) : Table := rows.foldl install (fun _ => (0,1))

/-- Return the carrier byte offset and the bit position within it.
A non-bit-field uses position zero. Padding is excluded by Agrees. -/
def place (t : Table) (pos : Int) : NativeMember → Int × Int
  | .bitField k w _ _ =>
    let start := boundary k pos
    let next := start + width k
    if pos + w ≤ next then (start / 8, pos - start) else (next / 8, 0)
  | d => (alignUp pos ((dimensions t d).2 * 8) / 8, 0)

def offset (t : Table) (u : Bool) (ds : List CheckedMember) (i : Nat) (d : NativeMember) :=
  place t (if u then 0 else endBits t 0 (ds.take i)) d

def step (t : Table) : Selection → Nat → Selection → Int × Int
  | (_,⟨_, .composite u _ _ ds⟩), i, s => offset t u ds.checked i s.2.2.spec
  | _, _, _ => (0,0)

variable {Γ : Type u} [CContext Γ]

def locate (t : Table) (first : Selection) {α : Type} [IsCType α] :
    CExpr Γ α → Option (Int × Int)
  | .var _ => some (0,0)
  | @CExpr.deref _ _ _ _ _ p => (variableSlot p).map (fun _ => (0,0))
  | @CExpr.field _ _ _ _ _ _ _ e i _ _ _ => do
    let (x,_) ← locate t first e
    match inspect first e with
    | none => none
    | some parent =>
      match child parent i with
      | none => none
      | some s =>
        let off := step t parent i s
        some (x + off.1, off.2)
  | _ => none

end FieldLayout
end LeanC.Native.Aggregate
