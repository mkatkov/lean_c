From Stdlib Require Import List ZArith Lia.
From compcert Require Import Coqlib Maps AST Integers Values Memory Ctypes Clight.
From LeanCProof Require Import Execution.
Import ListNotations.
Local Open Scope Z_scope.

(* The nth declaration gets the nth fresh CompCert block. This uses the order
   of fn_vars, which can differ from the source slot when temporaries intervene. *)
Fixpoint frameBlock (first : block) (n : nat) : block :=
  match n with O => first | S i => frameBlock (Pos.succ first) i end.

Lemma frameBlock_number first n : Pos.to_nat (frameBlock first n) = (Pos.to_nat first + n)%nat.
Proof. revert first. induction n; intros first; cbn [frameBlock]; [lia|rewrite IHn, Pos2Nat.inj_succ; lia]. Qed.

Lemma frameBlock_injective first i j : frameBlock first i = frameBlock first j -> i = j.
Proof. intro H. apply (f_equal Pos.to_nat) in H. rewrite !frameBlock_number in H. lia. Qed.

Definition objectExtent m b bytes := forall ofs k p, Mem.perm m b ofs k p <-> 0 <= ofs < bytes.

Lemma alloc_variables_exists ge e m vars : exists e' m', alloc_variables ge e m vars e' m'.
Proof.
  revert e m. induction vars as [|[id ty] tail IH]; intros e m; [eexists; eexists; constructor|].
  destruct (Mem.alloc m 0 (sizeof ge ty)) as [m1 b] eqn:A.
  destruct (IH (PTree.set id (b,ty) e) m1) as [e' [m' T]]. eauto using alloc_variables_cons.
Qed.

Theorem frame_block_count ge e m vars e' m' (A : alloc_variables ge e m vars e' m') :
    Mem.nextblock m' = frameBlock (Mem.nextblock m) (List.length vars).
Proof.
  induction A; [reflexivity|]. cbn [List.length frameBlock].
  rewrite <- (Mem.nextblock_alloc _ _ _ _ _ H). exact IHA.
Qed.

Local Lemma alloc_keeps_lookup ge e m vars e' m' id (A : alloc_variables ge e m vars e' m')
    (I : ~In id (map fst vars)) : PTree.get id e' = PTree.get id e.
Proof.
  induction A; [reflexivity|]. cbn in I. rewrite IHA by tauto. apply PTree.gso. intuition congruence.
Qed.

Local Lemma alloc_keeps_block ge e m vars e' m' b (A : alloc_variables ge e m vars e' m')
    (B : Mem.valid_block m b) :
    Mem.valid_block m' b /\ forall ofs k p, Mem.perm m' b ofs k p <-> Mem.perm m b ofs k p.
Proof.
  induction A; [tauto|].
  assert (V : Mem.valid_block m1 b) by (eapply Mem.valid_block_alloc; eauto).
  destruct (IHA V) as [F P]. split; [exact F|]. intros. rewrite P. split; intro K.
  - eapply Mem.perm_alloc_4; eauto. intro E. subst. eapply Mem.fresh_block_alloc; eauto.
  - eapply Mem.perm_alloc_1; eauto.
Qed.

Theorem local_allocation ge e m vars e' m' n id ty (A : alloc_variables ge e m vars e' m')
    (N : NoDup (map fst vars)) (D : nth_error vars n = Some (id,ty)) :
    let b := frameBlock (Mem.nextblock m) n in
    PTree.get id e' = Some (b,ty) /\ Mem.valid_block m' b /\ objectExtent m' b (sizeof ge ty).
Proof.
  revert n id ty N D. induction A; intros n i t N D; [destruct n; discriminate|].
  inversion N as [|key keys NI NT]; subst. destruct n as [|n].
  - injection D as <- <-. cbn [frameBlock]. rewrite <- (Mem.alloc_result _ _ _ _ _ H).
    rewrite (alloc_keeps_lookup _ _ _ _ _ _ _ A NI), PTree.gss.
    destruct (alloc_keeps_block _ _ _ _ _ _ _ A (Mem.valid_new_block _ _ _ _ _ H)) as [V P].
    split; [reflexivity|]. split; [exact V|]. intros ofs k p. rewrite P. split.
    + eapply Mem.perm_alloc_3; exact H.
    + intro R. apply Mem.perm_implies with Freeable; [eapply Mem.perm_alloc_2; eauto|constructor].
  - cbn [frameBlock]. rewrite <- (Mem.nextblock_alloc _ _ _ _ _ H). eapply IHA; eauto.
Qed.

Lemma local_fresh m n : ~Mem.valid_block m (frameBlock (Mem.nextblock m) n).
Proof. unfold Mem.valid_block, Plt. intro L. apply Pos2Nat.inj_lt in L. rewrite frameBlock_number in L. lia. Qed.

Definition localAddress id ty := Eaddrof (Evar id ty) (Tpointer ty noattr).

Theorem local_location ge e m le id ty b (L : PTree.get id e = Some (b,ty)) :
  (forall l ofs bf, eval_lvalue ge e le m (Evar id ty) l ofs bf <->
                     l = b /\ ofs = Ptrofs.zero /\ bf = Full) /\
  (forall v, eval_expr ge e le m (localAddress id ty) v <-> v = Vptr b Ptrofs.zero).
Proof.
  pose proof (eval_Evar_local ge e le m id b ty L) as V.
  assert (A : eval_expr ge e le m (localAddress id ty) (Vptr b Ptrofs.zero)) by (constructor; exact V).
  split.
  - intros l ofs bf. split; [intro E; exact (proj2 (evaluation_unique ge e le m) _ _ _ _ E _ _ _ V)|].
    intros [-> [-> ->]]. exact V.
  - intro v. split; [intro E; exact (proj1 (evaluation_unique ge e le m) _ _ E _ A)|intros ->; exact A].
Qed.

Lemma local_release ge e id ty b m m' (L : PTree.get id e = Some (b,ty))
    (F : Mem.free_list m (blocks_of_env ge e) = Some m') :
    forall ofs k p, 0 <= ofs < sizeof ge ty -> ~ Mem.perm m' b ofs k p.
Proof.
  assert (I : In (b,0,sizeof ge ty) (blocks_of_env ge e)).
  { unfold blocks_of_env. apply in_map_iff. exists (id,(b,ty)). split; [reflexivity|now apply PTree.elements_correct]. }
  intros ofs k p R P. destruct (Mem.perm_free_list _ _ _ _ _ _ _ F P) as [_ Gone]. eauto.
Qed.

Local Lemma allocation_origin ge e m vars e' m' id b ty (A : alloc_variables ge e m vars e' m')
    (L : PTree.get id e' = Some (b,ty)) : PTree.get id e = Some (b,ty) \/ In (id,ty) vars.
Proof.
  induction A; [now left|]. destruct (IHA L) as [K|K]; [|right; now right].
  rewrite PTree.gsspec in K. destruct (peq id id0) as [->|NE]; [injection K as -> ->; right; now left|now left].
Qed.

Local Lemma allocated_index ge m vars e m' id b ty (A : alloc_variables ge empty_env m vars e m')
    (L : PTree.get id e = Some (b,ty)) (N : NoDup (map fst vars)) :
    exists i, nth_error vars i = Some (id,ty) /\ b = frameBlock (Mem.nextblock m) i.
Proof.
  destruct (allocation_origin _ _ _ _ _ _ _ _ _ A L) as [H|I]; [rewrite PTree.gempty in H; discriminate|].
  apply In_nth_error in I as [i E]. exists i. split; [exact E|].
  destruct (local_allocation _ _ _ _ _ _ _ _ _ A N E) as [K _]. congruence.
Qed.

Local Lemma map_distinct_by {A B C} (f : A -> B) (g : A -> C) xs
    (N : NoDup (map f xs)) (K : forall x y, In x xs -> In y xs -> g x = g y -> f x = f y) :
    NoDup (map g xs).
Proof.
  induction xs as [|a xs IH]; [constructor|]. inversion N as [|? ? F T]; subst. constructor.
  - intros I. apply in_map_iff in I as [b [E I]]. apply F, in_map_iff. exists b. split; [apply K|]; simpl; auto.
  - apply IH; [assumption|]. intros. apply K; simpl; auto.
Qed.

Local Lemma free_distinct_ranges rs m
    (N : NoDup (map (fun '(b,_,_) => b) rs))
    (P : forall b lo hi, In (b,lo,hi) rs -> Mem.range_perm m b lo hi Cur Freeable) :
    exists m', Mem.free_list m rs = Some m'.
Proof.
  revert m P. induction rs as [|[[b lo] hi] tail IH]; intros m P; [exists m; reflexivity|].
  inversion N as [|? ? F T]; subst. destruct (Mem.range_perm_free m b lo hi (P _ _ _ (or_introl eq_refl))) as [m1 A].
  cbn [Mem.free_list]. rewrite A. apply IH; [assumption|].
  intros z low high I ofs R. eapply Mem.perm_free_1; [exact A| |apply P with low high; simpl; auto].
  left. intros ->. apply F, in_map_iff. exists (b,low,high). split; [reflexivity|exact I].
Qed.

Theorem allocated_frame_releases ge m vars e m' (A : alloc_variables ge empty_env m vars e m')
    (N : NoDup (map fst vars)) : exists released, Mem.free_list m' (blocks_of_env ge e) = Some released.
Proof.
  apply free_distinct_ranges.
  - unfold blocks_of_env. rewrite map_map.
    apply (map_distinct_by fst).
    + assert (K : forall (xs : list ident), list_norepet xs -> NoDup xs).
      { intros xs H. induction H; constructor; auto. } exact (K _ (PTree.elements_keys_norepet e)).
    + intros [i [b ty]] [j [d t]] I J E. cbn in E. subst d.
      apply PTree.elements_complete in I. apply PTree.elements_complete in J.
      destruct (allocated_index _ _ _ _ _ _ _ _ A I N) as [n [X B]].
      destruct (allocated_index _ _ _ _ _ _ _ _ A J N) as [k [Y D]].
      rewrite B in D. apply frameBlock_injective in D. subst k. congruence.
  - intros b lo hi I. apply in_map_iff in I as [[id [d ty]] [E I]]. injection E as -> <- <-.
    apply PTree.elements_complete in I. destruct (allocated_index _ _ _ _ _ _ _ _ A I N) as [n [D ->]].
    destruct (local_allocation _ _ _ _ _ _ _ _ _ A N D) as [_ [_ P]]. intros ofs R. now apply P.
Qed.
