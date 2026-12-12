import LeanC.Clight.SharedObjects
import LeanC.Clight.FieldReads
import LeanC.Clight.StaticLiterals

/- The primary declarations and arithmetic are ordinary Lean definitions.
Check every shared aggregate, read and static-storage equation in the legacy build. -/
namespace LeanC.Clight.ObjectModel.Legacy
open LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
open LeanC.Clight.Model (floorDiv zmod bind1)
open IntTree IntKind ScalarKind List PlainMember PlainProjection
open NativeMember FieldRead StaticLiteralForm
@[match_pattern] private abbrev Some {α} := @Option.some α
@[match_pattern] private abbrev None {α} := @Option.none α
private abbrev sameN (a b : Nat) := decide (a = b)
private abbrev letters := String.toList
private abbrev byteCode := Char.toNat
private abbrev zadd := Int.add
private abbrev zsub := Int.sub
private abbrev zmul := Int.mul
private abbrev maxZ := @max Int _
private abbrev both := Bool.and
private abbrev either := Bool.or
private abbrev lessZ (a b : Int) := decide (a < b)
private abbrev leZ (a b : Int) := decide (a ≤ b)
private abbrev zeroZ (a : Int) := decide (a = 0)
private abbrev toZ := Int.ofNat
private abbrev zneg := Int.neg

example (d : PlainMember) :
    memberKind d = (object_shared% "memberKind") := rfl
example (d : PlainMember) :
    memberVolatile d = (object_shared% "memberVolatile") := rfl
example (role : Nat) (k : ScalarKind) :
    readMemberTag role k = (object_shared% "readMemberTag") := rfl
example (w : String) :
    decodeMember w = (object_shared% "decodeMember") := rfl
example (words : List String) :
    decodeMembers words = (object_shared% "decodeMembers") := by cases words <;> rfl
example (d : PlainMember) :
    memberBytes d = (object_shared% "memberBytes") := rfl
example (pos size : Int) :
    alignUp pos size = (object_shared% "alignUp") := rfl
example (d : PlainMember) :
    memberBits d = (object_shared% "memberBits") := rfl
example (pos : Int) (d : PlainMember) :
    afterPlainMember pos d = (object_shared% "afterPlainMember") := rfl
example (pos : Int) (ds : List PlainMember) :
    structEnd pos ds = (object_shared% "structEnd") := by cases ds <;> rfl
example (ds : List PlainMember) (initial : Int) :
    largestMember ds initial = (object_shared% "largestMember") := by cases ds <;> rfl
example (ds : List PlainMember) :
    schemaAlignment ds = (object_shared% "schemaAlignment") := rfl
example (isUnion : Bool) (ds : List PlainMember) :
    schemaBytes isUnion ds = (object_shared% "schemaBytes") := rfl
example (isUnion : Bool) (prior : List PlainMember) (d : PlainMember) :
    memberPosition isUnion prior d = (object_shared% "memberPosition") := rfl
example (isUnion : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) :
    projectionFits isUnion ds d ofs = (object_shared% "projectionFits") := rfl
example (isUnion parentVol : Bool) (ds : List PlainMember) (d : PlainMember) (ofs : Int) :
    projectionAt isUnion parentVol ds d ofs = (object_shared% "projectionAt") := rfl
example (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) (d : PlainMember) :
    projectMember isUnion parentVol ds i d = (object_shared% "projectMember") := rfl
example (isUnion parentVol : Bool) (ds : List PlainMember) (i : Nat) :
    projectSlot isUnion parentVol ds i = (object_shared% "projectSlot") := rfl
example (isUnion parentVol : Bool) (words : List String) (ref : String) :
    decodeProjection isUnion parentVol words ref = (object_shared% "decodeProjection") := rfl
example (c tag : Nat) :
    readCompositeRole c tag = (object_shared% "readCompositeRole") := rfl
example (k : IntKind) :
    bitCarrierOK k = (object_shared% "bitCarrierOK") := rfl
example (k : IntKind) (w : Nat) (padding : Bool) :
    bitWidthOK k w padding = (object_shared% "bitWidthOK") := rfl
example (k : IntKind) :
    signedBitKind k = (object_shared% "signedBitKind") := rfl
example (k : IntKind) (w : Nat) :
    bitResultKind k w = (object_shared% "bitResultKind") := rfl
example (role : Nat) (k : ScalarKind) (w : Nat) :
    readBitTag role k w = (object_shared% "readBitTag") := rfl
example (role tag w : Nat) :
    readBitWidth role tag w = (object_shared% "readBitWidth") := rfl
example (header payload : String) :
    readScalarPayload header payload = (object_shared% "readScalarPayload") := rfl
example (role tag n : Nat) :
    readArraySize role tag n = (object_shared% "readArraySize") := rfl
example (role tag : Nat) (header payload : String) :
    readMemberPayload role tag header payload = (object_shared% "readMemberPayload") := rfl
example (header payload : String) :
    decodeNativeMember header payload = (object_shared% "decodeNativeMember") := rfl
example (words : List (String × String)) :
    decodeNativeMembers words = (object_shared% "decodeNativeMembers") := by cases words <;> rfl
example (m : NativeMember) :
    fieldReadOf m = (object_shared% "fieldReadOf") := rfl
example (r : FieldRead) :
    resultOfRead r = (object_shared% "resultOfRead") := rfl
example (signed : Bool) (w : Int) :
    windowBase signed w = (object_shared% "windowBase") := rfl
example (signed : Bool) (w x : Int) :
    windowValue signed w x = (object_shared% "windowValue") := rfl
example (k : IntKind) (w : Nat) (pos raw : Int) :
    sliceInputOK k w pos raw = (object_shared% "sliceInputOK") := rfl
example (r : FieldRead) (pos raw : Int) :
    readFieldValue r pos raw = (object_shared% "readFieldValue") := rfl
example (form : StaticLiteralForm) :
    literalKind form = (object_shared% "literalKind") := rfl
example (k : IntKind) :
    integerBytes k = (object_shared% "integerBytes") := rfl
example (k : IntKind) (t : IntTree) :
    readStaticValue k t = (object_shared% "readStaticValue") := rfl
example (k : IntKind) (w : String) :
    decodeStaticValue k w = (object_shared% "decodeStaticValue") := rfl
example (k : IntKind) (words : List String) :
    decodeStaticValues k words = (object_shared% "decodeStaticValues") := by cases words <;> rfl
example (form : StaticLiteralForm) (zs : List Int) :
    storageValues form zs = (object_shared% "storageValues") := rfl
example (k : IntKind) (zs : List Int) :
    staticBytes k zs = (object_shared% "staticBytes") := rfl
example (k : IntKind) (zs : List Int) :
    fitsStatic k zs = (object_shared% "fitsStatic") := rfl
example (k : IntKind) (zs : List Int) :
    checkStorageValues k zs = (object_shared% "checkStorageValues") := rfl
example (form : StaticLiteralForm) (zs : List Int) :
    finishStorage form zs = (object_shared% "finishStorage") := rfl
example (form : StaticLiteralForm) (words : List String) :
    decodeStorage form words = (object_shared% "decodeStorage") := rfl
example (form : StaticLiteralForm) (words : List String) (ref : String) :
    staticElement form words ref = (object_shared% "staticElement") := rfl

end LeanC.Clight.ObjectModel.Legacy
