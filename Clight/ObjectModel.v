From Stdlib Require Import ZArith String Ascii List.
From LeanCProof Require Import I32Model IntegerModel FloatModel.

(* A frame has one slot per source declaration; Clight keeps addressable
   automatic objects in fn_vars and temporaries in fn_temps. *)
Inductive FrameEntry := localObject (k : ScalarKind) | temporaryValue (k : ScalarKind).
Definition entryKind (entry : FrameEntry) := match entry with
  | localObject k | temporaryValue k => k end.
Definition localKind (entry : FrameEntry) :=
  match entry with | localObject k => Some k | temporaryValue _ => None end.
Definition scalarObjectBytes (k : ScalarKind) : Z :=
  match k with | scalarInt i => floorDiv (width i) 8 | scalarFloat binary32 => 4 | scalarFloat binary64 => 8 end.

Local Open Scope N_scope.
Definition readEntry (role : N) (k : ScalarKind) :=
  if sameN role 76 then Some (localObject k) else
  if sameN role 84 then Some (temporaryValue k) else None.
Definition decodeEntry (w : string) :=
  match letters w with
  | role :: tag :: nil => bind1 (readEntry (byteCode role)) (scalarCastTag (byteCode tag))
  | _ => None end.
Fixpoint decodeFrame (words : list string) : option (list FrameEntry) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeFrame rest)) (decodeEntry w) end.
Definition readAddressIndex (t : IntTree) :=
  match t with | intSlot u8 i => Some i | _ => None end.
Definition decodeAddressIndex (w : string) := bind1 readAddressIndex (decodeInt w).
Definition entryAt (ds : list FrameEntry) (i : N) := List.nth_error ds (N.to_nat i).
Definition addressKind (ds : list FrameEntry) (i : N) := bind1 localKind (entryAt ds i).

Definition nextOrdinal := N.succ.
Fixpoint countObjects (ds : list FrameEntry) : N :=
  match ds with
  | nil => 0 | localObject _ :: rest => nextOrdinal (countObjects rest)
  | temporaryValue _ :: rest => countObjects rest end.
Definition prefixEntries (ds : list FrameEntry) (i : N) := firstn (N.to_nat i) ds.
Definition objectOrdinal (ds : list FrameEntry) (i : N) := countObjects (prefixEntries ds i).

Inductive AddressSpec := atLocalSlot (ds : list FrameEntry) (slot : N) (k : ScalarKind).
Definition addressAt (ds : list FrameEntry) (slot : N) :=
  bind1 (fun k => Some (atLocalSlot ds slot k)) (addressKind ds slot).
Definition readFrameAddress (ref : string) (ds : list FrameEntry) :=
  bind1 (addressAt ds) (decodeAddressIndex ref).
Definition decodeLocalAddress (words : list string) (ref : string) :=
  bind1 (readFrameAddress ref) (decodeFrame words).

(* Ordinary scalar members have positional identifiers. A field records its
   own volatility separately from that of the containing lvalue. *)
Inductive PlainMember := plainMember (kind : ScalarKind) (vol : bool).
Definition memberKind (d : PlainMember) := match d with | plainMember k _ => k end.
Definition memberVolatile (d : PlainMember) := match d with | plainMember _ v => v end.
Definition readMemberTag (role : N) (k : ScalarKind) :=
  if sameN role 70 then Some (plainMember k false) else
  if sameN role 86 then Some (plainMember k true) else None.
Definition decodeMember (w : string) :=
  match letters w with
  | role :: tag :: nil => bind1 (readMemberTag (byteCode role)) (scalarCastTag (byteCode tag))
  | _ => None end.
Fixpoint decodeMembers (words : list string) : option (list PlainMember) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeMembers rest)) (decodeMember w) end.

Local Open Scope Z_scope.
Definition memberBytes (d : PlainMember) := scalarObjectBytes (memberKind d).
Definition alignUp (pos size : Z) := zmul (floorDiv (zsub (zadd pos size) 1) size) size.
Definition memberBits (d : PlainMember) := zmul (memberBytes d) 8.
Definition afterPlainMember (pos : Z) (d : PlainMember) := zadd (alignUp pos (memberBits d)) (memberBits d).
Fixpoint structEnd (pos : Z) (ds : list PlainMember) :=
  match ds with | nil => pos | d :: rest => structEnd (afterPlainMember pos d) rest end.
Fixpoint largestMember (ds : list PlainMember) (initial : Z) :=
  match ds with | nil => initial | d :: rest => maxZ (memberBytes d) (largestMember rest initial) end.
Definition schemaAlignment (ds : list PlainMember) := largestMember ds 1.
Definition schemaBytes (isUnion : bool) (ds : list PlainMember) :=
  alignUp (if isUnion then largestMember ds 0 else floorDiv (zadd (structEnd 0 ds) 7) 8) (schemaAlignment ds).
Definition memberPosition (isUnion : bool) (prior : list PlainMember) (d : PlainMember) :=
  floorDiv (alignUp (if isUnion then 0 else structEnd 0 prior) (memberBits d)) 8.
Definition memberPrefix (ds : list PlainMember) (i : N) := firstn (N.to_nat i) ds.
Definition memberSlot (ds : list PlainMember) (i : N) := nth_error ds (N.to_nat i).

(* The full extent must fit the selected 64-bit pointer representation. *)
Definition projectionFits (isUnion : bool) (ds : list PlainMember) (d : PlainMember) (ofs : Z) :=
  both (leZ 0 ofs) (both (lessZ 0 (memberBytes d))
    (both (leZ (zadd ofs (memberBytes d)) (schemaBytes isUnion ds))
    (both (zeroZ (zmod ofs (memberBytes d))) (both (zeroZ (zmod (schemaAlignment ds) (memberBytes d)))
    (leZ (schemaBytes isUnion ds) 18446744073709551616))))).
Inductive PlainProjection := plainProjection (k : ScalarKind) (vol : bool) (ofs : Z).
Definition projectionAt (isUnion parentVol : bool) (ds : list PlainMember) (d : PlainMember) (ofs : Z) :=
  if projectionFits isUnion ds d ofs then Some (plainProjection (memberKind d) (either (memberVolatile d) parentVol) ofs)
  else None.
Definition projectMember (isUnion parentVol : bool) (ds : list PlainMember) (i : N) (d : PlainMember) :=
  projectionAt isUnion parentVol ds d (memberPosition isUnion (memberPrefix ds i) d).
Definition projectSlot (isUnion parentVol : bool) (ds : list PlainMember) (i : N) :=
  bind1 (projectMember isUnion parentVol ds i) (memberSlot ds i).
Definition decodeProjection (isUnion parentVol : bool) (words : list string) (ref : string) :=
  bind1 (fun ds => bind1 (projectSlot isUnion parentVol ds) (decodeAddressIndex ref)) (decodeMembers words).

(* A string word omits the implicit terminator. The decoder supplies it, so
   embedded zero bytes and the empty payload have their normal extents. *)
Inductive StaticLiteralForm := stringStorage | tableStorage (k : IntKind).
Definition literalKind (form : StaticLiteralForm) :=
  match form with | stringStorage => u8 | tableStorage k => k end.
Definition integerBytes (k : IntKind) := scalarObjectBytes (scalarInt k).
Definition readStaticValue (k : IntKind) (t : IntTree) :=
  match t with
  | intLit src z => if sameN (kindNumber src) (kindNumber k) then checkInt k z else None
  | _ => None end.
Definition decodeStaticValue (k : IntKind) (w : string) := bind1 (readStaticValue k) (decodeInt w).
Fixpoint decodeStaticValues (k : IntKind) (words : list string) : option (list Z) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun z => bind1 (fun zs => Some (z :: zs)) (decodeStaticValues k rest)) (decodeStaticValue k w) end.
Definition terminateBytes (zs : list Z) := List.app zs (0 :: nil).
Definition storageValues (form : StaticLiteralForm) (zs : list Z) :=
  match form with | stringStorage => terminateBytes zs | tableStorage _ => zs end.
Definition elementCount (zs : list Z) := Z.of_nat (List.length zs).
Definition staticBytes (k : IntKind) (zs : list Z) := zmul (integerBytes k) (elementCount zs).
Definition fitsStatic (k : IntKind) (zs : list Z) :=
  both (lessZ 0 (elementCount zs)) (leZ (staticBytes k zs) 18446744073709551615).
Definition checkStorageValues (k : IntKind) (zs : list Z) :=
  if fitsStatic k zs then Some zs else None.
Definition finishStorage (form : StaticLiteralForm) (zs : list Z) :=
  checkStorageValues (literalKind form) (storageValues form zs).
Definition decodeStorage (form : StaticLiteralForm) (words : list string) :=
  bind1 (finishStorage form) (decodeStaticValues (literalKind form) words).

Definition staticElementAt (zs : list Z) (i : N) := nth_error zs (N.to_nat i).
Definition staticElement (form : StaticLiteralForm) (words : list string) (ref : string) :=
  bind1 (fun zs => bind1 (staticElementAt zs) (decodeAddressIndex ref)) (decodeStorage form words).

(* CompCert member references emitted from the original Lean field types. *)
Inductive NativeMember :=
  | scalarField (d : PlainMember)
  | compositeField (isUnion : bool) (tag : N) (vol : bool)
  | bitField (k : IntKind) (width : N) (vol : bool) (padding : bool)
  | arrayField (k : ScalarKind) (count : N) (vol : bool).
Definition readCompositeRole (c tag : N) :=
  if sameN c 83 then Some (compositeField false tag false) else
  if sameN c 115 then Some (compositeField false tag true) else
  if sameN c 85 then Some (compositeField true tag false) else
  if sameN c 117 then Some (compositeField true tag true) else None.
Definition bitCarrierOK (k : IntKind) :=
  match k with | s64 | u64 => false | _ => true end.
Definition bitWidthOK (k : IntKind) (w : N) (padding : bool) :=
  both (bitCarrierOK k) (both (leZ (toZ w) (width k)) (either padding (lessZ 0 (toZ w)))).
Definition signedBitKind (k : IntKind) :=
  match k with | u8 => s8 | u16 => s16 | u32 => s32 | u64 => s64 | _ => k end.
Definition bitResultKind (k : IntKind) (w : N) :=
  if lessZ (toZ w) (width k) then signedBitKind k else k.
Definition readBitTag (role : N) (k : ScalarKind) (w : N) :=
  match k with
  | scalarFloat _ => None
  | scalarInt i =>
      if sameN role 66 then (if bitWidthOK i w false then Some (bitField i w false false) else None) else
      if sameN role 98 then (if bitWidthOK i w false then Some (bitField i w true false) else None) else
      if sameN role 80 then (if bitWidthOK i w true then Some (bitField i w false true) else None) else
      if sameN role 112 then (if bitWidthOK i w true then Some (bitField i w true true) else None) else None
  end.
Definition readBitWidth (role tag : N) (w : N) := bind1 (fun k => readBitTag role k w) (scalarCastTag tag).
Definition readScalarPayload (header payload : string) :=
  match letters payload with
  | nil => bind1 (fun d => Some (scalarField d)) (decodeMember header)
  | _ => None end.
Definition readArraySize (role tag n : N) :=
  if lessZ 0 (toZ n) then bind1 (fun k => Some (arrayField k n (sameN role 97))) (scalarCastTag tag)
  else None.
Definition readMemberPayload (role tag : N) (header payload : string) :=
  if either (sameN role 70) (sameN role 86) then readScalarPayload header payload
  else if either (sameN role 65) (sameN role 97) then bind1 (readArraySize role tag) (decodeAddressIndex payload)
  else bind1 (readBitWidth role tag) (decodeAddressIndex payload).
Definition decodeNativeMember (header payload : string) :=
  match letters header with
  | c :: nil => bind1 (readCompositeRole (byteCode c)) (decodeAddressIndex payload)
  | role :: tag :: nil => readMemberPayload (byteCode role) (byteCode tag) header payload
  | _ => None end.
Definition decodeMemberPair (p : string * string) := decodeNativeMember (fst p) (snd p).
Fixpoint decodeNativeMembers (words : list (string * string)) : option (list NativeMember) :=
  match words with
  | nil => Some nil
  | w :: rest => bind1 (fun d => bind1 (fun ds => Some (d :: ds)) (decodeNativeMembers rest)) (decodeMemberPair w) end.

Record DeclarationWord := declarationWord {
  unionWord : bool; tagWord : string; memberWords : list (string * string)
}.

(* Shared input for the native nested-field example. Both kernels check
   this exact table, including the volatility on the bit-field carrier. *)
Local Open Scope string_scope.
Definition nestedFieldExample : list DeclarationWord :=
  declarationWord false "Q" (pair "F1" "" :: pair "b5" "11Q" :: nil) ::
  declarationWord true "1Q" (pair "S" "Q" :: pair "F2" "" :: nil) ::
  declarationWord false "10Q" (pair "F1" "" :: pair "U" "1Q" :: nil) :: nil.

(* A read of ordinary memory observes an initialized scalar or an initialized
   bit-field carrier. Float inputs are their IEEE encodings. The signedness
   used to extract a slice is the declaration's, even when its result type
   is signed because the field is narrower than its unsigned carrier. *)
Inductive FieldRead := plainRead (k : ScalarKind) | sliceRead (k : IntKind) (w : N).
Definition fieldReadOf (m : NativeMember) :=
  match m with
  | scalarField (plainMember k false) => Some (plainRead k)
  | bitField k w false false => if bitWidthOK k w false then Some (sliceRead k w) else None
  | _ => None end.
Definition resultOfRead (r : FieldRead) :=
  match r with | plainRead k => k | sliceRead k w => scalarInt (bitResultKind k w) end.
Definition windowBase (signed : bool) (w : Z) :=
  if signed then zneg (shiftScale (zsub w 1)) else 0.
Definition windowValue (signed : bool) (w x : Z) :=
  zadd (zmod (zsub x (windowBase signed w)) (shiftScale w)) (windowBase signed w).
Definition sliceInputOK (k : IntKind) (w : N) (pos raw : Z) :=
  both (bitWidthOK k w false) (both (leZ 0 pos) (both (leZ (zadd pos (toZ w)) (width k))
    (both (leZ 0 raw) (lessZ raw (span k))))).
Definition readFieldValue (r : FieldRead) (pos raw : Z) :=
  match r with
  | plainRead (scalarInt k) => if zeroZ pos then checkInt k raw else None
  | plainRead (scalarFloat f) => if zeroZ pos then checkInt (floatBitsKind f) raw else None
  | sliceRead k w => if sliceInputOK k w pos raw then
      Some (windowValue (lessZ (lowerBound k) 0) (toZ w) (floorDiv raw (shiftScale pos))) else None end.

(* Both three-bit fields share one initialized byte on the selected target. *)
Definition fieldReadExample : list DeclarationWord :=
  declarationWord false "Q" (pair "B1" "11Q" :: pair "B0" "11Q" :: nil) :: nil.
