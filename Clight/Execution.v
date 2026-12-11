From Stdlib Require Import List ZArith Lia.
From compcert Require Import Coqlib Maps Integers AST Values Memory Events Globalenvs
  Smallstep Ctypes Cop Clight.
Import ListNotations.

Section Evaluation.
Variable (ge : genv) (e : env) (le : temp_env) (m : mem).

Lemma deref_unique ty b ofs bf v w :
  deref_loc ty m b ofs bf v -> deref_loc ty m b ofs bf w -> v = w.
Proof.
  intros A B. inversion A; subst; inversion B; subst; try congruence.
  match goal with X: load_bitfield _ _ _ _ _ _ _ _, Y: load_bitfield _ _ _ _ _ _ _ _ |- _ =>
    inversion X; inversion Y; subst; congruence end.
Qed.

Lemma evaluation_unique :
  (forall a v (D : eval_expr ge e le m a v), forall w, eval_expr ge e le m a w -> v = w) /\
  (forall a b o bf (D : eval_lvalue ge e le m a b o bf), forall b' o' bf',
     eval_lvalue ge e le m a b' o' bf' -> b = b' /\ o = o' /\ bf = bf').
Proof.
  apply eval_expr_lvalue_ind; intros.
  all: match goal with
    | D: eval_expr _ _ _ _ _ ?w |- _ = ?w => inversion D; subst; clear D
    | D: eval_lvalue _ _ _ _ _ ?b ?o ?bf |- _ = ?b /\ _ = ?o /\ _ = ?bf => inversion D; subst; clear D end;
       try solve [congruence | repeat split; congruence].
  all: try solve [multimatch goal with D: eval_lvalue _ _ _ _ _ _ _ _ |- _ => solve [inversion D] end].
  all: repeat match goal with
    | IH: forall w, eval_expr _ _ _ _ ?a w -> ?v = w, D: eval_expr _ _ _ _ ?a ?u |- _ =>
        tryif constr_eq v u then fail 1 else idtac;
        let H := fresh in pose proof (IH _ D) as H; clear IH
    | IH: forall b o bf, eval_lvalue _ _ _ _ ?a b o bf -> ?b0 = b /\ ?o0 = o /\ ?bf0 = bf, D: eval_lvalue _ _ _ _ ?a ?b1 ?o1 ?bf1 |- _ =>
        tryif constr_eq (b0,o0,bf0) (b1,o1,bf1) then fail 1 else idtac;
        let H := fresh in destruct (IH _ _ _ D) as [? [? ?]]; clear IH
    end; subst; try solve [congruence | repeat split; congruence | eapply deref_unique; eassumption].
Qed.

Lemma args_unique al tys vs ws :
  eval_exprlist ge e le m al tys vs -> eval_exprlist ge e le m al tys ws -> vs = ws.
Proof.
  intros A. revert ws. induction A; intros ws B; inversion B; subst; auto.
  f_equal; [pose proof (proj1 evaluation_unique _ _ H _ ltac:(eassumption)); congruence|auto].
Qed.
End Evaluation.

Lemma assign_unique ce ty m b ofs bf v ma mb :
  assign_loc ce ty m b ofs bf v ma -> assign_loc ce ty m b ofs bf v mb -> ma = mb.
Proof.
  intros A B. inversion A; subst; inversion B; subst; try congruence.
  match goal with X: store_bitfield _ _ _ _ _ _ _ _ _ _, Y: store_bitfield _ _ _ _ _ _ _ _ _ _ |- _ =>
    inversion X; inversion Y; subst; congruence end.
Qed.

Lemma locals_unique ge e m vars e1 m1 e2 m2 :
  alloc_variables ge e m vars e1 m1 -> alloc_variables ge e m vars e2 m2 -> e1 = e2 /\ m1 = m2.
Proof.
  intros A. revert e2 m2. induction A; intros e' m' B; inversion B; subst; auto.
  match goal with X: Mem.alloc _ _ _ = _, Y: Mem.alloc _ _ _ = _ |- _ =>
    rewrite X in Y; inversion Y; subst end. auto.
Qed.

Lemma params_unique ge e m ids vs ma mb :
  bind_parameters ge e m ids vs ma -> bind_parameters ge e m ids vs mb -> ma = mb.
Proof.
  intros A. revert mb. induction A; intros mb B; inversion B; subst; auto.
  apply IHA. match goal with
  | X: assign_loc _ _ _ ?b1 _ _ _ ?m1, Y: assign_loc _ _ _ ?b2 _ _ _ ?m2 |- _ =>
      assert (b1 = b2) by congruence; subst;
      pose proof (assign_unique _ _ _ _ _ _ _ _ _ X Y); subst; assumption end.
Qed.

Lemma entry_unique ge f vs m e1 l1 m1 e2 l2 m2 :
  function_entry1 ge f vs m e1 l1 m1 -> function_entry1 ge f vs m e2 l2 m2 ->
  e1 = e2 /\ l1 = l2 /\ m1 = m2.
Proof.
  intros A B. inversion A; inversion B; subst.
  match goal with X: alloc_variables _ _ _ _ _ _, Y: alloc_variables _ _ _ _ _ _ |- _ =>
    destruct (locals_unique _ _ _ _ _ _ _ _ X Y); subst end.
  repeat split; eapply params_unique; eassumption.
Qed.

Ltac agree_values :=
  repeat match goal with
  | X: eval_expr ?g ?e ?le ?m ?a ?v1, Y: eval_expr ?g ?e ?le ?m ?a ?v2 |- _ =>
      tryif constr_eq v1 v2 then fail 1 else idtac;
      pose proof (proj1 (evaluation_unique g e le m) _ _ X _ Y); clear X; subst
  | X: eval_lvalue ?g ?e ?le ?m ?a _ _ _, Y: eval_lvalue ?g ?e ?le ?m ?a _ _ _ |- _ =>
      destruct (proj2 (evaluation_unique g e le m) _ _ _ _ X _ _ _ Y) as [? [? ?]]; clear X; subst
  | X: eval_exprlist _ _ _ _ _ _ _, Y: eval_exprlist _ _ _ _ _ _ _ |- _ =>
      pose proof (args_unique _ _ _ _ _ _ _ _ X Y); clear X; subst
  | X: assign_loc _ _ _ _ _ _ _ _, Y: assign_loc _ _ _ _ _ _ _ _ |- _ =>
      pose proof (assign_unique _ _ _ _ _ _ _ _ _ X Y); clear X; subst
  | X: function_entry1 _ _ _ _ _ _ _, Y: function_entry1 _ _ _ _ _ _ _ |- _ =>
      destruct (entry_unique _ _ _ _ _ _ _ _ _ _ X Y) as [? [? ?]]; clear X; subst
  | X: ?lhs = Some ?v1, Y: ?lhs = Some ?v2 |- _ =>
      tryif constr_eq v1 v2 then fail 1 else idtac;
      assert (v1 = v2) by congruence; clear X; subst
  | X: ?lhs = fun_case_f _ _ _, Y: ?lhs = fun_case_f _ _ _ |- _ =>
      rewrite X in Y; inversion Y; clear X Y; subst
  end.

Lemma transitions_agree ge s t a u b :
  step1 ge s t a -> step1 ge s u b ->
  match_traces ge t u /\ (t = u -> a = b).
Proof.
  intros A B. unfold step1 in *. inversion A; subst; inversion B; subst;
    repeat match goal with H : _ \/ _ |- _ => destruct H; subst end;
    try discriminate; try contradiction;
    try solve [split; [constructor | intros; congruence]].
  all: agree_values; try solve [split; [constructor | intros; congruence]].
  all: match goal with X: external_call _ _ _ _ _ _ _, Y: external_call _ _ _ _ _ _ _ |- _ =>
    destruct (external_call_determ _ _ _ _ _ _ _ _ _ _ X Y) as [T D];
    split; [exact T|intro E; destruct (D E); congruence] end.
Qed.

Lemma split_matching ge t u tx ux :
  match_traces ge t u -> t ++ tx = u ++ ux -> t = u /\ tx = ux.
Proof. intros M. inversion M; subst; simpl; intro E; split; congruence. Qed.

(* A terminating witness bounds every execution prefix compatible with its
   input trace. It also supplies the remaining execution from that very state. *)
Lemma complete_prefix ge k s consumed reached (P : starN step1 ge k s consumed reached) :
  forall n whole last rest, starN step1 ge n s whole last -> nostep step1 ge last ->
    consumed ++ rest = whole ->
    exists remaining, n = (k + remaining)%nat /\ starN step1 ge remaining reached rest last.
Proof.
  induction P as [s|k s t t1 middle t2 reached first tail IH trace_eq].
  - intros n whole last rest run stop E. simpl in E. subst. exists n. auto.
  - intros n whole last rest run stop E. subst t. inversion run; subst.
    + exfalso. eapply stop; eauto.
    + destruct (transitions_agree _ _ _ _ _ _ first H) as [matched same].
      change ((t1 ++ t2) ++ rest = t0 ++ t3) in H1. rewrite <- app_assoc in H1.
      destruct (split_matching _ _ _ _ _ matched H1) as [T R].
      specialize (same T). subst s'. destruct (IH _ _ _ _ H0 stop R) as [left [N run_left]].
      exists left. split; [lia|exact run_left].
Qed.

Lemma initial_unique p s s' : initial_state p s -> initial_state p s' -> s = s'.
Proof. intros A B. inversion A; inversion B; subst. subst ge ge0. f_equal; congruence. Qed.

Lemma final_stops ge s r : final_state s r -> nostep step1 ge s.
Proof. intros F t next T. inversion F; subst; inversion T. Qed.
