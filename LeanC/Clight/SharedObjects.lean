import LeanC.Clight.SharedFloat
import LeanC.Clight.Objects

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

open FrameEntry AddressSpec
example (entry : FrameEntry) :
    entryKind entry = (object_shared% "entryKind") := rfl
example (entry : FrameEntry) :
    localKind entry = (object_shared% "localKind") := rfl
example (k : ScalarKind) :
    scalarObjectBytes k = (object_shared% "scalarObjectBytes") := rfl
example (role : Nat) (k : ScalarKind) :
    readEntry role k = (object_shared% "readEntry") := rfl
example (w : String) :
    decodeEntry w = (object_shared% "decodeEntry") := rfl
example (words : List String) :
    decodeFrame words = (object_shared% "decodeFrame") := by cases words <;> rfl
example (t : IntTree) :
    readAddressIndex t = (object_shared% "readAddressIndex") := rfl
example (w : String) :
    decodeAddressIndex w = (object_shared% "decodeAddressIndex") := rfl
private abbrev entryAt (ds : List FrameEntry) (i : Nat) := ds[i]?
example (ds : List FrameEntry) (i : Nat) :
    addressKind ds i = (object_shared% "addressKind") := rfl
example (ds : List FrameEntry) :
    countObjects ds = (object_shared% "countObjects") := by
      cases ds with
      | nil => rfl
      | cons entry _ => cases entry <;> rfl
private abbrev prefixEntries (ds : List FrameEntry) (i : Nat) := ds.take i
example (ds : List FrameEntry) (i : Nat) :
    objectOrdinal ds i = (object_shared% "objectOrdinal") := rfl
example (ds : List FrameEntry) (slot : Nat) :
    addressAt ds slot = (object_shared% "addressAt") := rfl
example (ref : String) (ds : List FrameEntry) :
    readFrameAddress ref ds = (object_shared% "readFrameAddress") := rfl
example (words : List String) (ref : String) :
    decodeLocalAddress words ref = (object_shared% "decodeLocalAddress") := rfl
end ObjectModel
end LeanC.Clight
