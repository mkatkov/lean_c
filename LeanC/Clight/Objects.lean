import LeanC.Clight.ScalarExpr

namespace LeanC.Clight
open IntegerModel FloatModel ScalarModel

namespace ObjectModel
open LeanC.Clight.Model (floorDiv)
open Model (bind1)
open IntTree IntKind ScalarKind BinaryFloatFormat List
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev byteCode := Char.toNat
private abbrev letters := String.toList
private abbrev nextOrdinal := Nat.succ

inductive FrameEntry where | localObject (k : ScalarKind) | temporaryValue (k : ScalarKind)
open FrameEntry
def entryKind (entry : FrameEntry) : ScalarKind :=
  match entry with
  | localObject k | temporaryValue k => k
def localKind (entry : FrameEntry) : Option ScalarKind :=
  match entry with | localObject k => Some k | temporaryValue _ => None
def scalarObjectBytes (k : ScalarKind) : Int :=
  match k with | scalarInt i => floorDiv (width i) 8 | scalarFloat binary32 => 4 | scalarFloat binary64 => 8
def readEntry (role : Nat) (k : ScalarKind) : Option FrameEntry :=
  if sameN role 76 then Some (localObject k) else
  if sameN role 84 then Some (temporaryValue k) else None
def decodeEntry (w : String) : Option FrameEntry :=
  match letters w with
  | role :: tag :: nil => bind1 (readEntry (byteCode role)) (scalarCastTag (byteCode tag))
  | _ => None
def decodeFrame (words : List String) : Option (List FrameEntry) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeFrame rest)) (decodeEntry w)
def readAddressIndex (t : IntTree) : Option Nat := match t with | intSlot u8 i => Some i | _ => None
def decodeAddressIndex (w : String) : Option Nat := bind1 readAddressIndex (decodeInt w)
private abbrev entryAt (ds : List FrameEntry) (i : Nat) := ds[i]?
def addressKind (ds : List FrameEntry) (i : Nat) : Option ScalarKind := bind1 localKind (entryAt ds i)
def countObjects (ds : List FrameEntry) : Nat :=
  match ds with
  | nil => 0 | localObject _ :: rest => nextOrdinal (countObjects rest)
  | temporaryValue _ :: rest => countObjects rest
private abbrev prefixEntries (ds : List FrameEntry) (i : Nat) := ds.take i
def objectOrdinal (ds : List FrameEntry) (i : Nat) : Nat := countObjects (prefixEntries ds i)
inductive AddressSpec where | atLocalSlot (ds : List FrameEntry) (slot : Nat) (k : ScalarKind)
open AddressSpec
def addressAt (ds : List FrameEntry) (slot : Nat) : Option AddressSpec :=
  bind1 (fun k => Some (atLocalSlot ds slot k)) (addressKind ds slot)
def readFrameAddress (ref : String) (ds : List FrameEntry) : Option AddressSpec :=
  bind1 (addressAt ds) (decodeAddressIndex ref)
def decodeLocalAddress (words : List String) (ref : String) : Option AddressSpec :=
  bind1 (readFrameAddress ref) (decodeFrame words)
end ObjectModel

deriving instance DecidableEq for ScalarKind

open ObjectModel
/-- Addressable storage and temporaries are separate Clight declaration lists. -/
inductive FrameDecl where | localVar (d : ScalarDecl) | temp (d : ScalarDecl)

namespace FrameDecl
def type : FrameDecl → Type
  | .localVar d | .temp d => d.type
def entry : FrameDecl → FrameEntry
  | .localVar d => .localObject d.kind | .temp d => .temporaryValue d.kind
def scalarTag : ScalarDecl → Char
  | .integer d => Char.ofNat (48 + kindNumber d.kind)
  | .floating .binary32 => 'S' | .floating .binary64 => 'D'
def word : FrameDecl → String
  | .localVar d => String.ofList ['L', scalarTag d] | .temp d => String.ofList ['T', scalarTag d]

theorem word_decodes (d : FrameDecl) : decodeEntry d.word = some d.entry := by
  cases d with
  | localVar d | temp d =>
    cases d with
    | floating f => cases f <;> rfl
    | integer d => cases d with
      | character => rfl
      | fixed k => cases k <;> rfl

theorem words_decode (ds : List FrameDecl) : decodeFrame (ds.map word) = some (ds.map entry) := by
  induction ds with
  | nil => rfl
  | cons d ds ih => simp only [List.map_cons, decodeFrame, word_decodes, Model.bind1, ih]
end FrameDecl

/-- The storage plan covers the exact declarations of the client context in slot order. -/
structure ObjectFrame (Γ : Type u) [CContext Γ] where
  slots : List FrameDecl
  bindings : slots.map FrameDecl.type = CContext.bindings Γ

def ObjectFrame.ofDecls (slots : List FrameDecl) : ObjectFrame (ScopedDraft (slots.map FrameDecl.type)) :=
  ⟨slots, rfl⟩

/-- The declaration determines whether a source variable has an address. -/
structure LocalObjectRef {Γ : Type u} [CContext Γ] (frame : ObjectFrame Γ) (d : ScalarDecl) where
  slot : Nat
  declared : frame.slots[slot]? = some (.localVar d)

namespace LocalObjectRef
variable {Γ : Type u} [CContext Γ] {frame : ObjectFrame Γ} {d : ScalarDecl}

def ofRef (r : CVarRef Γ d.type) (storage : frame.slots[r.toNat]? = some (.localVar d)) : LocalObjectRef frame d :=
  ⟨r.toNat, storage⟩

def ref (r : LocalObjectRef frame d) : CVarRef Γ d.type :=
  ⟨r.slot, by rw [← frame.bindings, List.getElem?_map, r.declared]; rfl⟩
def lvalue (r : LocalObjectRef frame d) : CExpr Γ d.type := .var r.ref
def address (r : LocalObjectRef frame d) : CExpr Γ (CPointerType d.type) := .addr r.ref rfl

def word (r : LocalObjectRef frame d) := (IntTree.intSlot .u8 r.slot).word

theorem word_correct (r : LocalObjectRef frame d) :
    decodeFrame (frame.slots.map FrameDecl.word) = some (frame.slots.map FrameDecl.entry) ∧
    decodeAddressIndex r.word = some r.slot ∧ addressKind (frame.slots.map FrameDecl.entry) r.slot = some d.kind := by
  refine ⟨FrameDecl.words_decode _, ?_, ?_⟩
  · unfold word decodeAddressIndex
    rw [IntegerModel.decode_word]; rfl
  · change Model.bind1 _ ((frame.slots.map FrameDecl.entry)[r.slot]?) = _
    rw [List.getElem?_map, r.declared]; rfl
theorem address_decodes (r : LocalObjectRef frame d) :
    decodeLocalAddress (frame.slots.map FrameDecl.word) r.word =
      some (.atLocalSlot (frame.slots.map FrameDecl.entry) r.ref.toNat d.kind) := by
  obtain ⟨fr, idx, k⟩ := r.word_correct
  simp only [decodeLocalAddress, fr, Model.bind1, readFrameAddress, idx, addressAt, k]
  rfl
end LocalObjectRef

end LeanC.Clight
