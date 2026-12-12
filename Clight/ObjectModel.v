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
