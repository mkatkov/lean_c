From Stdlib Require Import ZArith Lia String.
From compcert Require Import Maps Integers AST Values Memory Ctypes Cop Clight Clightdefs.
From LeanCProof Require Import I32Model CertifiedExpr Execution.
Local Open Scope Z_scope.
Local Notation iv z := (Vint (Int.repr z)).

Definition targetOp op := chooseOp op Oadd Osub Omul Odiv Omod.
Definition tempId := N.succ_pos.
Definition scalarType k := match k with signedInt => tint | unsignedByte => tuchar end.

Fixpoint lowerScalar t :=
  match t with
  | slot i => Etempvar (tempId i) tint | literal z => Econst_int (Int.repr z) tint
  | neg a => Eunop Oneg (lowerScalar a) tint
  | binary op l r => Ebinop (targetOp op) (lowerScalar l) (lowerScalar r) tint
  | byteSlot i => Etempvar (tempId i) tuchar
  | byteLiteral n => Econst_int (Int.repr (Z.of_N n)) tuchar
  | narrow a => Ecast (lowerScalar a) tuchar
  | promote a => Ecast (lowerScalar a) tint
  end.

Lemma lowerScalar_type t : typeof (lowerScalar t) = scalarType (resultKind t).
Proof. destruct t; reflexivity. Qed.

(* Existing signed-int clients request a signed result even for a byte root. *)
Definition lower t := match resultKind t with
  | signedInt => lowerScalar t | unsignedByte => Ecast (lowerScalar t) tint end.
Lemma lower_type t : typeof (lower t) = tint.
Proof. destruct t; reflexivity. Qed.

Definition matches (lookup : N -> option Z) (le : temp_env) :=
  forall i z, lookup i = Some z -> PTree.get (tempId i) le = Some (iv z).

Lemma checked_some x z : checked x = Some z <-> x = z /\ fits_i32 z.
Proof.
  unfold checked, both, leZ, zneg. change (Z.opp 2147483648) with (-2147483648).
  unfold fits_i32. change Int.min_signed with (-2147483648). change Int.max_signed with 2147483647.
  destruct ((-2147483648 <=? x) && (x <=? 2147483647))%bool eqn:E.
  - apply Bool.andb_true_iff in E. rewrite !Z.leb_le in E. split; intuition congruence.
  - apply Bool.andb_false_iff in E. rewrite !Z.leb_gt in E. split; [discriminate|intros [-> B]; lia].
Qed.

Lemma division_some x y result z : division x y result = Some z ->
  result = z /\ fits_i32 z /\ y <> 0 /\ (x <> Int.min_signed \/ y <> -1).
Proof.
  unfold division, zeroZ, zquot. destruct (Z.eqb y 0) eqn:E; [discriminate|apply Z.eqb_neq in E].
  destruct (checked (Z.quot x y)) eqn:Q; [|discriminate].
  apply checked_some in Q. cbn [bind1]. rewrite checked_some. intros [-> B]. split; [reflexivity|]. split; [exact B|]. split; [exact E|].
  destruct (Z.eq_dec x Int.min_signed), (Z.eq_dec y (-1)); subst; try tauto.
  destruct Q as [<- R]. change (-2147483648 <= 2147483648 <= 2147483647) in R. lia.
Qed.

Lemma binary_correct ce m op x y z (X : fits_i32 x) (Y : fits_i32 y)
    (D : applyOp op x y = Some z) :
  fits_i32 z /\ sem_binary_operation ce (targetOp op) (iv x) tint (iv y) tint m = Some (iv z).
Proof.
  destruct op; cbn [applyOp chooseOp] in D.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.add (Int.repr x) (Int.repr y))) = Some (iv (x + y))).
    rewrite Int.add_signed, !Int.signed_repr by assumption. reflexivity.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.sub (Int.repr x) (Int.repr y))) = Some (iv (x - y))).
    rewrite Int.sub_signed, !Int.signed_repr by assumption. reflexivity.
  - apply checked_some in D as [<- B]. split; [exact B|].
    change (Some (Vint (Int.mul (Int.repr x) (Int.repr y))) = Some (iv (x * y))).
    rewrite Int.mul_signed, !Int.signed_repr by assumption. reflexivity.
  - apply division_some in D as [<- [B [NZ Safe]]]. split; [exact B|].
    change ((if (Int.eq (Int.repr y) Int.zero ||
      Int.eq (Int.repr x) (Int.repr Int.min_signed) && Int.eq (Int.repr y) Int.mone)%bool
      then None else Some (Vint (Int.divs (Int.repr x) (Int.repr y)))) = Some (iv (Z.quot x y))).
    rewrite (signed_division_guard x y X Y NZ Safe). unfold Int.divs.
    rewrite !Int.signed_repr by assumption. reflexivity.
  - apply division_some in D as [<- [B [NZ Safe]]]. split; [exact B|].
    apply signed_rem; assumption.
Qed.

Definition fitsKind k z := match k with
  | signedInt => fits_i32 z | unsignedByte => 0 <= z <= 255 end.
Lemma fits_signed k z : fitsKind k z -> fits_i32 z.
Proof. destruct k; cbn; [auto|]. unfold fits_i32. change Int.min_signed with (-2147483648).
  change Int.max_signed with 2147483647. lia. Qed.

Lemma checkedByte_some x z : checkedByte x = Some z <-> x = z /\ 0 <= z <= 255.
Proof.
  unfold checkedByte, both, leZ. destruct ((0 <=? x) && (x <=? 255))%bool eqn:E.
  - apply Bool.andb_true_iff in E. rewrite !Z.leb_le in E. split; intuition congruence.
  - apply Bool.andb_false_iff in E. rewrite !Z.leb_gt in E. split; [discriminate|intros [-> B]; lia].
Qed.

Lemma zero_ext_byte z : Int.zero_ext 8 (Int.repr z) = Int.repr (byteValue z).
Proof.
  rewrite <- (Int.repr_unsigned (Int.zero_ext _ _)), Int.zero_ext_mod by (change (0 <= 8 < 32); lia).
  rewrite Int.unsigned_repr_eq. change (Int.repr (z mod 4294967296 mod 256) = Int.repr (z mod 256)).
  f_equal. apply Z.mod_mod_divide. exists 16777216. reflexivity.
Qed.

Lemma narrow_preserves_byte z (H : 0 <= z <= 255) : byteValue z = z.
Proof. apply Z.mod_small. lia. Qed.

Lemma cast_byte_value k z m :
  sem_cast (iv z) (scalarType k) tuchar m = Some (iv (byteValue z)).
Proof. destruct k; change (Some (Vint (Int.zero_ext 8 (Int.repr z))) = Some (iv (byteValue z)));
  rewrite zero_ext_byte; reflexivity. Qed.

(* The root type and its mathematical range are recovered from the same tree. *)
Theorem lowerScalar_correct t lookup le (M : matches lookup le) ge e m z
    (D : meaning lookup t = Some z) :
  fitsKind (resultKind t) z /\ eval_expr ge e le m (lowerScalar t) (iv z).
Proof.
  revert z D. induction t as [i|v|a IH|op l L r R|i|n|a IH|a IH]; intros z D.
  - change (bind1 checked (lookup i) = Some z) in D.
    destruct (lookup i) as [v|] eqn:E; [|discriminate].
    apply checked_some in D as [-> B]. split; [exact B|]. apply eval_Etempvar. exact (M i z E).
  - apply checked_some in D as [-> B]. split; [exact B|constructor].
  - cbn [meaning] in D. destruct (meaning lookup a) as [x|]; [|discriminate].
    apply checked_some in D as [<- B]. destruct (IH x eq_refl) as [_ HX].
    split; [exact B|]. eapply eval_Eunop; [exact HX|]. rewrite lowerScalar_type.
    destruct (resultKind a); change (Some (Vint (Int.neg (Int.repr x))) = Some (iv (-x)));
      rewrite Int.neg_repr; reflexivity.
  - cbn [meaning] in D. destruct (meaning lookup l) as [x|], (meaning lookup r) as [y|]; try discriminate.
    destruct (L x eq_refl) as [X HX]. destruct (R y eq_refl) as [Y HY].
    destruct (binary_correct ge m op x y z (fits_signed _ _ X) (fits_signed _ _ Y) D) as [B S].
    split; [exact B|]. eapply eval_Ebinop; [exact HX|exact HY|]. rewrite !lowerScalar_type.
    destruct op, (resultKind l), (resultKind r); exact S.
  - cbn [meaning] in D. destruct (lookup i) as [v|] eqn:E; [|discriminate].
    apply checkedByte_some in D as [-> B]. split; [exact B|]. apply eval_Etempvar. exact (M i z E).
  - apply checkedByte_some in D as [<- B]. split; [exact B|constructor].
  - cbn [meaning] in D. destruct (meaning lookup a) as [x|]; inversion D; subst.
    split; [pose proof (Z.mod_pos_bound x 256 ltac:(lia)); change (0 <= x mod 256 <= 255); lia|].
    eapply eval_Ecast; [exact (proj2 (IH x eq_refl))|]. rewrite lowerScalar_type. apply cast_byte_value.
  - destruct (IH z D) as [B E]. split; [exact (fits_signed _ _ B)|].
    eapply eval_Ecast; [exact E|]. rewrite lowerScalar_type. destruct (resultKind a); reflexivity.
Qed.

Theorem lower_correct t lookup le (M : matches lookup le) ge e m z
    (D : meaning lookup t = Some z) :
  fits_i32 z /\ eval_expr ge e le m (lower t) (iv z).
Proof.
  destruct (lowerScalar_correct t lookup le M ge e m z D) as [B E].
  split; [exact (fits_signed _ _ B)|]. unfold lower. destruct (resultKind t) eqn:K; [exact E|].
  eapply eval_Ecast; [exact E|]. rewrite lowerScalar_type, K. reflexivity.
Qed.

Definition ScalarWordCorrect w k ast : Prop :=
  typeof ast = scalarType k /\ forall lookup le, matches lookup le -> forall ge e m z,
    wordValue lookup w = Some z -> fitsKind k z /\
    forall v, eval_expr ge e le m ast v <-> v = iv z.

Theorem scalarWord_correct w t (syntax : decode w = Some t) :
    ScalarWordCorrect w (resultKind t) (lowerScalar t).
Proof.
  split; [apply lowerScalar_type|]. intros lookup le M ge e m z D. unfold wordValue in D.
  rewrite syntax in D. destruct (lowerScalar_correct t lookup le M ge e m z D) as [B E].
  split; [exact B|]. intro v. split.
  - intro H. exact (proj1 (evaluation_unique ge e le m) _ _ H _ E).
  - intros ->. exact E.
Qed.

Local Definition certifyDecodedScalar w d (D : decode w = d) :
    option { k : Kind & { ast : expr | ScalarWordCorrect w k ast } }.
Proof. destruct d as [t|].
  - exact (Some (existT _ (resultKind t) (exist _ (lowerScalar t) (scalarWord_correct w t D)))).
  - exact None.
Defined.

Definition certifyScalarWord w := certifyDecodedScalar w (decode w) eq_refl.

Theorem certifyScalarWord_exact w t (D : decode w = Some t) :
  option_map (fun p => (projT1 p, proj1_sig (projT2 p))) (certifyScalarWord w) =
    Some (resultKind t, lowerScalar t).
Proof.
  assert (project : forall d (E : decode w = d),
    option_map (fun p => (projT1 p, proj1_sig (projT2 p))) (certifyDecodedScalar w d E) =
    option_map (fun a => (resultKind a, lowerScalar a)) d).
  { intros [a|] E; reflexivity. }
  unfold certifyScalarWord. rewrite project, D. reflexivity.
Qed.

(* Both results for arbitrary byte-valued subexpressions and initialized
   inputs. The two evaluations may be used independently by a client. *)
Theorem byte_add_and_narrow l r lookup le ge e m x y
    (M : matches lookup le) (L : resultKind l = unsignedByte) (R : resultKind r = unsignedByte)
    (X : meaning lookup l = Some x) (Y : meaning lookup r = Some y) :
  let sum := binary plusOp l r in
  typeof (lowerScalar sum) = tint /\ typeof (lowerScalar (narrow sum)) = tuchar /\
  (forall v, eval_expr ge e le m (lowerScalar sum) v <-> v = iv (x + y)) /\
  (forall v, eval_expr ge e le m (lowerScalar (narrow sum)) v <-> v = iv ((x + y) mod 256)).
Proof.
  pose proof (proj1 (lowerScalar_correct l lookup le M ge e m x X)) as BX.
  pose proof (proj1 (lowerScalar_correct r lookup le M ge e m y Y)) as BY.
  rewrite L in BX. rewrite R in BY. cbn [fitsKind] in BX, BY.
  assert (S : meaning lookup (binary plusOp l r) = Some (x + y)).
  { cbn [meaning]. rewrite X, Y. apply checked_some. split; [reflexivity|].
    change (-2147483648 <= x + y <= 2147483647). lia. }
  assert (N : meaning lookup (narrow (binary plusOp l r)) = Some ((x + y) mod 256)).
  { change (bind1 (fun z => Some (byteValue z)) (meaning lookup (binary plusOp l r)) = Some ((x + y) mod 256)). rewrite S. reflexivity. }
  pose proof (proj2 (lowerScalar_correct _ lookup le M ge e m _ S)) as E.
  pose proof (proj2 (lowerScalar_correct _ lookup le M ge e m _ N)) as B.
  split; [reflexivity|]. split; [reflexivity|]. split; intro v; split;
    first [intros ->; assumption | intro V; eapply (proj1 (evaluation_unique ge e le m)); eassumption].
Qed.

Corollary all_byte_sums (x y : N) (X : (x < 256)%N) (Y : (y < 256)%N) ge e le m :
  let sum := binary plusOp (byteLiteral x) (byteLiteral y) in
  let z := Z.of_N x + Z.of_N y in
  (forall v, eval_expr ge e le m (lowerScalar sum) v <-> v = iv z) /\
  (forall v, eval_expr ge e le m (lowerScalar (narrow sum)) v <-> v = iv (z mod 256)).
Proof.
  pose (empty := fun _ : N => @None Z).
  assert (M : matches empty le) by (intros i z H; discriminate).
  assert (B : forall n : N, (n < 256)%N -> meaning empty (byteLiteral n) = Some (Z.of_N n)).
  { intros n H. apply checkedByte_some. split; [reflexivity|lia]. }
  exact (proj2 (proj2 (byte_add_and_narrow (byteLiteral x) (byteLiteral y) empty le ge e m _ _ M eq_refl eq_refl
    (B x X) (B y Y)))).
Qed.

Definition compileWord (w : string) := option_map lower (decode w).

Definition WordCorrect (w : string) (ast : expr) : Prop :=
  typeof ast = tint /\
  forall lookup le, matches lookup le -> forall ge e m z, wordValue lookup w = Some z ->
    fits_i32 z /\ (forall v, eval_expr ge e le m ast v <-> v = iv z).

(* The AST depends only on the exact input word. Existence and uniqueness
   concern the actual Clight semantics, including in open expressions. *)
Theorem compileWord_correct w t (syntax : decode w = Some t) :
  compileWord w = Some (lower t) /\ WordCorrect w (lower t).
Proof.
  unfold compileWord, WordCorrect, wordValue. rewrite syntax. split; [reflexivity|].
  split; [apply lower_type|]. intros lookup le M ge e m z D.
  destruct (lower_correct t lookup le M ge e m z D) as [B E]. split; [exact B|].
  intros v. split; [intro H; exact (proj1 (evaluation_unique ge e le m) _ _ H _ E)|intros ->; exact E].
Qed.

(* Decoding is independent of runtime inputs. A successful construction
   already contains the all-input proof about its data projection. *)
Local Definition certifyDecoded w d (D : decode w = d) : option { ast : expr | WordCorrect w ast }.
Proof.
  destruct d as [t|].
  - exact (Some (exist _ (lower t) (proj2 (compileWord_correct w t D)))).
  - exact None.
Defined.

Definition certifyWord w := certifyDecoded w (decode w) eq_refl.

Lemma certifyWord_code w :
  option_map (@proj1_sig _ (WordCorrect w)) (certifyWord w) = compileWord w.
Proof.
  assert (code_for : forall d (D : decode w = d),
    option_map (@proj1_sig _ (WordCorrect w)) (certifyDecoded w d D) = option_map lower d).
  { intros [t|] D; reflexivity. }
  apply code_for.
Qed.

Lemma meaning_range t lookup z (D : meaning lookup t = Some z) : fits_i32 z.
Proof.
  revert z D. induction t as [i|v|a IH|op l L r R|i|n|a IH|a IH]; intros z D.
  - change (bind1 checked (lookup i) = Some z) in D.
    destruct (lookup i); [apply checked_some in D; tauto|discriminate].
  - apply checked_some in D; tauto.
  - change (bind1 checkedNeg (meaning lookup a) = Some z) in D.
    destruct (meaning lookup a); [apply checked_some in D; tauto|discriminate].
  - change (bind2 (applyOp op) (meaning lookup l) (meaning lookup r) = Some z) in D.
    destruct (meaning lookup l), (meaning lookup r); try discriminate.
    destruct op; cbn [bind2 applyOp chooseOp] in D;
      first [apply checked_some in D; tauto | apply division_some in D; tauto].
  - cbn [meaning] in D. destruct (lookup i); [|discriminate].
    apply checkedByte_some in D. exact (fits_signed unsignedByte _ (proj2 D)).
  - apply checkedByte_some in D. exact (fits_signed unsignedByte _ (proj2 D)).
  - cbn [meaning] in D. destruct (meaning lookup a) as [x|]; inversion D; subst.
    apply (fits_signed unsignedByte). change (0 <= x mod 256 <= 255).
    pose proof (Z.mod_pos_bound x 256 ltac:(lia)); lia.
  - exact (IH _ D).
Qed.

(* Constructor for clients with an application-level input contract. *)
Definition checkedWord {A} {P : A -> temp_env -> Prop} {value : A -> Z}
    w t (syntax : decode w = Some t) (bindings : A -> N -> option Z)
    (initialized : forall x le, P x le -> matches (bindings x) le)
    (defined : forall x le, P x le -> wordValue (bindings x) w = Some (value x)) :
    CheckedI32 P value.
Proof.
  refine {| code := lower t; code_type := lower_type t |}.
  - intros x le H. pose proof (defined x le H) as D. unfold wordValue in D. rewrite syntax in D.
    exact (meaning_range t (bindings x) (value x) D).
  - intros x le H ge e m. pose proof (defined x le H) as D.
    unfold wordValue in D. rewrite syntax in D.
    exact (proj2 (lower_correct t (bindings x) le (initialized x le H) ge e m (value x) D)).
Defined.
