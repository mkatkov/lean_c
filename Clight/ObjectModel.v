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
