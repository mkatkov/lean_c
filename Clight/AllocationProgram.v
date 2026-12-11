From Stdlib Require Import ZArith List String.
From compcert Require Import AST Integers Ctypes Cop Clight Clightdefs.
Import ListNotations.
Local Open Scope Z_scope.

(* The two volatile globals give a single fixed main(void) observable inputs.
   One is the count, the other admits or declines the request before malloc. *)
Definition count_id := 1%positive.
Definition grant_id := 2%positive.
Definition pointer_id := 3%positive.
Definition answer_id := 4%positive.
Definition count_port := 5%positive.
Definition grant_port := 6%positive.
Definition malloc_id := 7%positive.
Definition free_id := 8%positive.
Definition main_id := 9%positive.

Definition input_port : globvar type :=
  {| gvar_info := tvolatile tint; gvar_init := [Init_int32 Int.zero];
     gvar_readonly := false; gvar_volatile := true |}.
Definition size_type := if Archi.ptr64 then tulong else tuint.
Definition malloc_fn : Clight.fundef := External EF_malloc [size_type] (tptr tvoid) cc_default.
Definition free_fn : Clight.fundef := External EF_free [tptr tvoid] tvoid cc_default.
Definition pointer_expr := Etempvar pointer_id (tptr tuchar).
Definition first_byte := Ederef pointer_expr tuchar.
Definition ret (n : Z) := Sreturn (Some (Econst_int (Int.repr n) tint)).
Definition read_port (dest port : ident) :=
  let ty := tptr (tvolatile tint) in
  Sbuiltin (Some dest) (EF_vload Mint32) [ty]
    [Eaddrof (Evar port (tvolatile tint)) ty].
Definition allocate (n : expr) :=
  Scall (Some pointer_id) (Evar malloc_id (type_of_fundef malloc_fn)) [n].
Definition release :=
  Scall None (Evar free_id (type_of_fundef free_fn)) [pointer_expr].

Definition success (n byte : expr) :=
  Ssequence (allocate n)
   (Ssequence (Sassign first_byte byte)
    (Ssequence (Sset answer_id first_byte)
     (Ssequence release (Sreturn (Some (Etempvar answer_id tint)))))).
Definition allocation_main (n byte : expr) : function :=
  {| fn_return := tint; fn_callconv := cc_default; fn_params := []; fn_vars := [];
     fn_temps := [(count_id, tint); (grant_id, tint);
                  (pointer_id, tptr tuchar); (answer_id, tint)];
     fn_body := Ssequence (read_port count_id count_port)
       (Sifthenelse n
          (Ssequence (read_port grant_id grant_port)
             (Sifthenelse (Etempvar grant_id tint) (success n byte) (ret 127)))
          (ret 0)) |}.

Definition allocation_program (n byte : expr) : Clight.program :=
  mkprogram [] [(count_port, Gvar input_port); (grant_port, Gvar input_port);
                (malloc_id, Gfun malloc_fn); (free_id, Gfun free_fn);
                (main_id, Gfun (Internal (allocation_main n byte)))]
    [count_port; grant_port; main_id] main_id I.

Definition count_expr : expr := (Etempvar 1%positive tint).
Definition byte_expr : expr := (Ebinop Omod (Etempvar 1%positive tint) (Econst_int (Int.repr (127)%Z) tint) tint).
Definition prog : Clight.program := allocation_program count_expr byte_expr.

Definition count_word := "v"%string.
Definition byte_word := "v1111111i%"%string.
