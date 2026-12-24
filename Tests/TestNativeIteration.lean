import LeanC.Native.ByteTransfer
import LeanC.Native.StatementCost
import Tests.TestByteTransfer

namespace LeanC.Native.TestIteration
open LeanC.Clight.IntegerModel LeanC.Native.Resource
open LeanC.Native.Heap.Copy (remaining counter counter_value)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend.Ctypes (noattr)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def publish (slot dst : ident) : statement :=
  .Sassign (.Ederef (.Etempvar dst (.Tpointer (intType .u64) noattr)) (intType .u64))
    (.Ebinop .Oadd (counter slot) (integerLiteral .u64 1) (intType .u64))

/-- Store 1 through n to a live 64-bit word. Nonempty loops leave n in
memory. A zero extent preserves the initial memory without accessing it. -/
theorem publishCount {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont} {e : env}
    {le : temp_env} {m : mem} {slot dst : ident} {b : block} {off : ptrofs} {n : Nat}
    (fits : InRange .u64 n) (distinct : dst ≠ slot)
    (ptr : PTree.get dst le = some (.Vptr b off))
    (access : n > 0 → Mem.valid_access m .Mint64 b (Ptrofs.unsigned off) .Writable) :
    Executes standard (Iteration.bounds ⟨fun _ => 1⟩ CResource.zero) n xi ge fn k e le m
      (Iteration.code slot (integerLiteral .u64 n) (publish slot dst))
      (fun tr out after => tr = E0 ∧ out = remaining le slot n ∧
        (n = 0 → after = m) ∧
        (n > 0 → Mem.load .Mint64 after b (Ptrofs.unsigned off) = some (intValue .u64 n))) := by
  let I := fun (i : Nat) (l : temp_env) (w : mem) =>
    l = le ∧ (n > 0 → Mem.valid_access w .Mint64 b (Ptrofs.unsigned off) .Writable) ∧
    (i = 0 → w = m) ∧
    (i > 0 → Mem.load .Mint64 w b (Ptrofs.unsigned off) = some (intValue .u64 i))
  have body : ∀ i : Fin n, ∀ l w, I i.val l w → ∀ c,
      Executes standard pureCosts n xi ge fn c e (remaining l slot i.val) w (publish slot dst)
        (fun more out after => more = E0 ∧ ∃ next,
          out = remaining next slot i.val ∧ I (i.val+1) next after) := by
    rintro i l w ⟨same,valid,_,_⟩ c
    subst l
    have live := valid (Nat.zero_lt_of_lt i.isLt)
    obtain ⟨after,store⟩ := Mem.valid_access_store _ _ _ _ (intValue .u64 (i.val+1 : Nat)) live
    have addr : ExactValue ge e (remaining le slot i.val) w
        (.Etempvar dst (.Tpointer (intType .u64) noattr)) (.Vptr b off) :=
      temp_exact _ ((PTree.gso _ _ distinct).trans ptr)
    have rhs := Scan.next_value fits i.isLt rfl (counter_value ge e le w slot i.val)
    have step := Heap.assign_step (Static.deref_exact (intType .u64) addr) rfl rhs rfl store xi fn c
    refine Executes.store (ctx := emptyDraft) (extras := .nil) store step ?_ n
    refine ⟨rfl,le,rfl,rfl,fun _ => Mem.store_valid_access_1 _ _ _ _ _ _ store _ _ _ _ live,
      fun bad => (Nat.succ_ne_zero _ bad).elim,fun _ => ?_⟩
    rw [Mem.load_store_same _ _ _ _ _ _ store]
    rfl
  have run := Iteration.run (k := k) (extent := integerLiteral .u64 n) (stateInv := I)
    fits rfl (fun _ _ _ _ _ => integerLiteral_exact .u64 n) body
    (le := le) (m := m) ⟨rfl,access,fun _ => rfl,fun bad => (Nat.lt_irrefl _ bad).elim⟩
  apply Total.weaken run
  rintro _ _ ⟨⟨out,after,rfl,silent,_,eq,rfl,_,empty,read⟩,bound⟩
  exact ⟨⟨out,after,rfl,silent,eq,empty,read⟩,bound⟩

example (peak : CellCost) (t : StepCost) :
    Iteration.cost standard pureCosts (costs t peak CResource.zero) 0 =
      costs ⟨fun _ => 6⟩ CResource.zero CResource.zero := by
  rw [Iteration.cost_standard]
  simp only [Nat.zero_mul]
  rfl

open LeanC.Native.Heap Tests.ArgumentBinding Tests.ByteTransfer
open CompCert4Lean.Common.Globalenvs

/-- Realize the source heap and bind both addresses into one allocation.
The backwards loop moves [7,3] one cell to the right. -/
theorem overlap (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env) (initial : mem) :
    ∃ ids le m, Realizes heap ids m ∧ Agrees heap data ids m ∧
    ExecutesRecorded standard Transfer.bounds 2 xi ge fn k e le m (Transfer.transferCode true)
      (fun xs out after => Transfer.result right ids (tempId 2) le m (events xs) out after ∧
        WriteThrough.Records ge ids original xs [((original.id,2),3),((original.id,1),7)] ∧
        ¬ WriteThrough.Records ge ids original xs [((original.id,1),7),((original.id,2),3)] ∧
        ¬ WriteThrough.Records ge ids original xs [((original.id,2),7),((original.id,1),7)] ∧
        (∀ log, ¬ WriteThrough.Records ge ids twin xs log) ∧
        Heap.Initialized ids after original (0 : Fin 3) 7 ∧ Heap.Initialized ids after original (1 : Fin 3) 7 ∧
        Heap.Initialized ids after original (2 : Fin 3) 3) := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  let ids := frameBlock initial.nextblock
  let le := PTree.set (tempId 3) (intValue .u64 2)
    (PTree.set (tempId 0) (ptrValue LibcBuffer.byte (ids original.id) 1)
      (PTree.set (tempId 1) (ptrValue LibcBuffer.byte (ids original.id) 0) (create_undef_temps [])))
  refine ⟨ids,le,m,live,known,?_⟩
  have run := Transfer.runTransferRecorded (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
    (le := le) (by decide) valid frontSlice (ByteTransfer.move_safe original 1 original 0 2)
    live known rfl rfl rfl
  apply Total.weaken run
  rintro xs _ ⟨⟨out,after,rfl,post,unique⟩,bound⟩
  have read : Agrees heap right.final ids after := post.2.2.2.1
  have seen : WriteThrough.Records ge ids original xs [((original.id,2),3),((original.id,1),7)] :=
    (unique _).mpr rfl
  refine ⟨⟨out,after,rfl,post,seen,?_,?_,?_,read original (0 : Fin 3) rfl,
    read original (1 : Fin 3) rfl,read original (2 : Fin 3) rfl⟩,bound⟩
  · intro wrong
    have eq := seen.unique wrong
    contradiction
  · intro wrong
    have eq := seen.unique wrong
    contradiction
  · intro _ wrong
    exact (by decide : original.id ≠ twin.id) (seen.sameTarget live wrong (by decide))

/-- Fill an uninitialized byte via signed-to-unsigned conversion. -/
theorem convert (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env) (initial : mem) :
    ∃ ids le m, Realizes heap ids m ∧ Agrees heap data ids m ∧
    Executes standard Transfer.bounds 2 xi ge fn k e le m Transfer.fillCode
      (fun tr out after => Transfer.result allOnes ids (tempId 1) le m tr out after ∧
        Heap.Initialized ids after other (0 : Fin 3) 3 ∧ Heap.Initialized ids after other (1 : Fin 3) 255 ∧
        Heap.Initialized ids after other (2 : Fin 3) 255) := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  let ids := frameBlock initial.nextblock
  let le := PTree.set (tempId 3) (intValue .u64 2)
    (PTree.set (tempId 0) (ptrValue LibcBuffer.byte (ids other.id) 1)
      (PTree.set (tempId 2) (intValue .s32 (-1)) (create_undef_temps [])))
  refine ⟨ids,le,m,live,known,?_⟩
  have run := Transfer.runFill (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
    (le := le) (dst := other) (start := 1) (n := 2) (c := -1) (by decide) (by decide)
    live known valid rfl rfl rfl
  apply Total.weaken run
  rintro _ _ ⟨⟨out,after,rfl,post⟩,bound⟩
  have read : Agrees heap allOnes.final ids after := post.2.2.2.1
  exact ⟨⟨out,after,rfl,post,read other (0 : Fin 3) rfl,read other (1 : Fin 3) rfl,
    read other (2 : Fin 3) rfl⟩,bound⟩

/-- Move the source pointer to slot four and use slot five as the cursor.
The pointer setup, counted loop and combined caller are deliberately
priced at different input sizes. -/
theorem retarget (ge : genv) (xi : ExternalCalls) (fn : function) (k : cont) (e : env) (initial : mem) :
    ∃ ids le m, Realizes heap ids m ∧ Agrees heap data ids m ∧
    Executes standard (StatementCost.cost 24) 42 xi ge fn k e le m
      (.Ssequence (.Sset (tempId 4) (.Etempvar (tempId 1) (ptrType LibcBuffer.byte)))
        (.Ssequence (.Sset (tempId 3) (integerLiteral .u64 2)) (Transfer.transferAt (tempId 5) 4 true)))
      (fun tr _ after => tr = E0 ∧ Agrees heap right.final ids after) := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv ge.genv_genv) initial).mp valid
  let ids := frameBlock initial.nextblock
  let source := ptrValue LibcBuffer.byte (ids original.id) 0
  let le := PTree.set (tempId 0) (ptrValue LibcBuffer.byte (ids original.id) 1)
    (PTree.set (tempId 1) source (create_undef_temps []))
  let next := PTree.set (tempId 4) source le
  let init := PTree.set (tempId 3) (intValue .u64 2) next
  let arm := Transfer.transferAt (tempId 5) 4 true
  let code := statement.Ssequence (.Sset (tempId 3) (integerLiteral .u64 2)) arm
  refine ⟨ids,le,m,live,known,?_⟩
  have first : Executes standard (StatementCost.cost 1) 7 xi ge fn (.Kseq code k) e le m
      (.Sset (tempId 4) (.Etempvar (tempId 1) (ptrType LibcBuffer.byte)))
      (fun tr l w => tr = E0 ∧ l = next ∧ w = m) :=
    Executes.set (v := source) (temp_exact _ rfl) (standard_tick 7 _ _ rfl) ⟨rfl,rfl,rfl⟩
  have loop := Transfer.runTransferAt (tempId 5) 4 (ge := ge) (xi := xi) (fn := fn)
    (k := k) (e := e) (le := init) (by decide) valid frontSlice
    (ByteTransfer.move_safe original 1 original 0 2) live known rfl rfl rfl
    (by decide) (by decide) (by decide)
  rw [Transfer.bounds_eq] at loop
  have second := StatementCost.setThen (dst := tempId 3) (le := next)
    (integerLiteral_exact .u64 2) loop
  have both := StatementCost.seq 42 (P := fun l w => l = next ∧ w = m) first
    (fun l w eq => by obtain ⟨rfl,rfl⟩ := eq; exact second)
  apply Total.weaken both
  rintro _ _ ⟨⟨out,after,rfl,quiet,_,_,agree,_⟩,paid⟩
  exact ⟨⟨out,after,rfl,quiet,agree⟩,paid⟩

end LeanC.Native.TestIteration
