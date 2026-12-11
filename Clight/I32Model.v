From Stdlib Require Import ZArith List String Ascii.
Import ListNotations.
Local Open Scope Z_scope.

(* Lean also elaborates the definition bodies of the decoder and the partial
   evaluator. Keep their terms in the common functional syntax of both kernels. *)
Inductive Op := plusOp | minusOp | timesOp | quotOp | remOp.
Inductive Tree :=
  | slot (index : N)
  | literal (value : Z)
  | neg (operand : Tree)
  | binary (op : Op) (left right : Tree).

Definition zadd := Z.add. Definition zsub := Z.sub. Definition zmul := Z.mul.
Definition zquot := Z.quot. Definition zrem := Z.rem. Definition zneg := Z.opp.
Definition toZ := Z.of_N. Definition leZ := Z.leb. Definition zeroZ z := Z.eqb z 0.
Definition both := andb.
Definition checked (z : Z) : option Z :=
  if both (leZ (zneg 2147483648) z) (leZ z 2147483647) then Some z else None.
Definition bind1 {A B} (f : A -> option B) (x : option A) :=
  match x with | Some v => f v | None => None end.
Definition bind2 {A B} (f : A -> A -> option B) (x y : option A) :=
  match x, y with | Some l, Some r => f l r | _, _ => None end.
Definition division (x y result : Z) : option Z :=
  if zeroZ y then None else bind1 (fun _ => checked result) (checked (zquot x y)).
Definition chooseOp {A} (op : Op) (a s m q r : A) :=
  match op with | plusOp => a | minusOp => s | timesOp => m | quotOp => q | remOp => r end.

Definition applyOp (op : Op) (x y : Z) : option Z :=
  chooseOp op (checked (zadd x y)) (checked (zsub x y)) (checked (zmul x y))
              (division x y (zquot x y)) (division x y (zrem x y)).

Definition checkedNeg (z : Z) :=
  checked (zneg z).
Fixpoint foldTree {A} (var : N -> A) (lit : Z -> A) (un : A -> A)
    (bin : Op -> A -> A -> A) (t : Tree) : A :=
  match t with
  | slot n => var n | literal z => lit z
  | neg a => un (foldTree var lit un bin a)
  | binary op l r => bin op (foldTree var lit un bin l) (foldTree var lit un bin r)
  end.

Definition meaning (lookup : N -> option Z) (t : Tree) : option Z :=
  foldTree (fun i => bind1 checked (lookup i)) checked (bind1 checkedNeg)
           (fun op => bind2 (applyOp op)) t.

(* Postfix ASCII with binary operands. A pending numeral must be consumed by
   a leaf. Stack operations pop the right operand first. *)
Record State := state { digits : option N; stack : list Tree }.
Local Open Scope N_scope.
Definition magnitude (s : State) : N :=
  match digits s with | Some n => n | None => 0 end.
Definition digit (bit : N) (s : State) : option State :=
  Some (state (Some (2 * magnitude s + bit)) (stack s)).
Definition push (leaf : N -> Tree) (s : State) : option State :=
  Some (state None (leaf (magnitude s) :: stack s)).
Definition positiveLit (n : N) :=
  literal (toZ n).
Definition negativeLit (n : N) :=
  literal (zsub (zneg 1) (toZ n)).
Definition unary (s : State) :=
  match digits s, stack s with
  | None, t :: rest => Some (state None (neg t :: rest)) | _, _ => None end.
Definition pairOp (op : Op) (s : State) :=
  match digits s, stack s with
  | None, r :: l :: rest => Some (state None (binary op l r :: rest)) | _, _ => None end.
Definition wireStep (c : N) (s : State) : option State :=
  match c with
  | 48 => digit 0 s | 49 => digit 1 s
  | 118 => push slot s | 105 => push positiveLit s | 106 => push negativeLit s
  | 126 => unary s
  | 43 => pairOp plusOp s | 45 => pairOp minusOp s | 42 => pairOp timesOp s
  | 47 => pairOp quotOp s | 37 => pairOp remOp s
  | _ => None
  end.

Definition byteCode := N_of_ascii.
Definition letters := list_ascii_of_string.

Fixpoint scan (w : list ascii) (s : State) : option State :=
  match w with
  | nil => Some s
  | c :: rest => bind1 (scan rest) (wireStep (byteCode c) s)
  end.
Definition decode (w : string) : option Tree :=
  match scan (letters w) (state None nil) with
  | Some (state None (t :: nil)) => Some t | _ => None end.

Definition wordValue (lookup : N -> option Z) (w : string) :=
  bind1 (meaning lookup) (decode w).
