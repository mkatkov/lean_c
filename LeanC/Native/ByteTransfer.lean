import LeanC.Native.ByteAssignment
import LeanC.Contract.ByteOffset

/-! Execution of typed byte transfers through the scalar assignment rule.
The extent lives in temporary 3. The cursor is temporary 1 for a fill,
temporary 2 for a transfer, as in the respective source scopes. -/
namespace LeanC.Native.Transfer
open LeanC.Native.Resource LeanC.Native.Heap LeanC.ByteTransfer
open LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.LibcBuffer (byte)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {h : CHeap scalarTarget} {dn sn : Int} {start off n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w : Contents} {xs : LibcScan.Bytes n} {ids : Blocks}
    {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem} {slot : ident}

def extent := Copy.counter (tempId 3)

private def operand (slot : ident) (i : Nat) (k : IntKind) : expr :=
  .Etempvar (if i = 2 then slot else tempId i) (intType k)

def address (slot : ident) (backward : Bool) (base : Nat) :=
  addCode byte (.Etempvar (tempId base) (ptrType byte))
    (lowerIntegerWith (operand slot) (ByteOffset.offset backward).tree)

def code (slot : ident) (backward : Bool) (rhs : expr) :=
  Iteration.code slot extent
    (.Sassign (Pointer.loadCode byte (address slot backward 0)) rhs)

def fillCode := code (tempId 1) false (lowerInteger LibcMemchr.needle.tree)

def transferAt (slot : ident) (base : Nat) (backward : Bool) :=
  code slot backward (Pointer.loadCode byte (address slot backward base))

def transferCode := transferAt (tempId 2) 1

def bounds := Iteration.bounds ⟨fun _ => 1⟩ CResource.zero

theorem bounds_eq :
    bounds = costs ⟨fun n => n * 6 + 6⟩ CResource.zero CResource.zero := by
  unfold bounds Iteration.bounds
  rw [show (fun n => if n = 0 then 0 else (CResource.zero : CellCost).val n) =
      (fun _ => 0) by funext n; split <;> rfl]
  rfl

/-- The offset uses the current cursor and the live extent. The same
proof covers increasing and decreasing addresses in either operand. -/
theorem address_exact (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (fits : start+n ≤ dn.toNat)
    (backward : Bool) (i : Fin n) {base : Nat}
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId base) le = some (ptrValue byte (ids ref.id) start))
    (countFresh : tempId 3 ≠ slot) (rootFresh : tempId base ≠ slot) :
    ExactValue ge e (Copy.remaining le slot i.val) m (address slot backward base)
      (ptrValue byte (ids ref.id) (start + (index backward i).val)) := by
  have limit := LibcLimits.extent_bound ref fits
  have ev := ByteOffset.evaluate (by omega) backward i
  have typed : ∀ j k, typeof (operand slot j k) = intType k := fun _ _ => rfl
  have value := integer_exact_with (ge := ge) (e := e) (m := m)
    (le := Copy.remaining le slot i.val) ev typed
  refine shift_exact (i := start) (kind := .u64) (x := (index backward i).val)
    (temp_exact _ ((PTree.gso _ _ rootFresh).trans root)) rfl (value ?_) ?_ ev.range (by omega)
  · intro j kind x bound
    unfold ByteOffset.bindings at bound
    split at bound
    · rename_i eq
      subst j
      cases bound
      exact Copy.counter_value _ _ _ _ _ _
    · split at bound
      · rename_i eq
        subst j
        cases bound
        exact temp_exact _ ((PTree.gso _ _ countFresh).trans count)
      · contradiction
  · rw [lowerIntegerWith_type typed,IntegerTerm.tree_kind]
    rfl

def outside (m : mem) (b : block) (start n : Nat) (q : block) (i : Z) :=
  Mem.valid_block m q ∧ (q ≠ b ∨ intOfZ i < start ∨ start+n ≤ intOfZ i)

/-- Preserve every old byte outside the destination, including bytes
whose contents are unknown to the source model. -/
def result (p : Plan w dst start n) (ids : Blocks) (slot : ident) (le : temp_env) (m : mem) :
    Post := fun tr out after =>
  tr = E0 ∧ out = Copy.remaining le slot n ∧ Realizes h ids after ∧ Agrees h p.final ids after ∧
  Mem.unchanged_on (outside m (ids dst.id) start n) m after ∧ (n = 0 → after = m)

/-- Exactly one source log describes the concrete assignment transitions.
Matching covers both addresses and stored values in execution order. -/
def recorded (ge : genv) (p : Plan w dst start n) (ids : Blocks) (slot : ident)
    (le : temp_env) (m : mem) (history : History) (out : temp_env) (after : mem) :=
  result p ids slot le m (events history) out after ∧
    ∀ log, WriteThrough.Records ge ids dst history log ↔ log = List.ofFn p.event

private theorem forgetHistory {p : Plan w dst start n} {stmt : statement}
    (run : ExecutesRecorded standard bounds n xi ge fn k e le m stmt (recorded ge p ids slot le m)) :
    Executes standard bounds n xi ge fn k e le m stmt (result p ids slot le m) := by
  apply Total.weaken run
  rintro _ _ ⟨⟨out,after,rfl,done,_⟩,bound⟩
  exact ⟨⟨out,after,rfl,done⟩,bound⟩

theorem runRecorded (p : Plan w dst start n) {rhs : expr}
    (world : Realizes h ids m) (agree : Agrees h w ids m) (ok : ValidContents h w)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (countFresh : tempId 3 ≠ slot) (rootFresh : tempId 0 ≠ slot)
    (rhsTy : typeof rhs = intType .u8)
    (read : ∀ (i : Fin n) now current, p.Inv i.val now →
      Realizes h ids current → Agrees h now ids current →
      ExactValue ge e (Copy.remaining le slot i.val) current rhs (intValue .u8 (p.value i))) :
    ExecutesRecorded standard bounds n xi ge fn k e le m (code slot p.backward rhs)
      (recorded ge p ids slot le m) := by
  let frame := outside m (ids dst.id) start n
  let I := fun i y current =>
    p.Inv i y ∧ Mem.unchanged_on frame m current ∧ (i = 0 → current = m)
  have fits : InRange .u64 n := by
    have bound := LibcLimits.extent_bound dst p.fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  have body := Agrees.assignLoopRecorded (inv := I) (slot := slot) (extent := extent)
    (ptr := address slot p.backward 0) (xi := xi) (fn := fn) (k := k)
    (le := le) (ge := ge) (e := e) agree world dst p.cell p.value
    (fun i => p.range (p.pos i)) fits rfl
    (fun _ _ _ _ _ _ _ => temp_exact _ ((PTree.gso _ _ countFresh).trans count))
    (rhs := rhs) rhsTy
    (fun i now current inv live known =>
      ⟨address_exact dst p.fits p.backward i count root countFresh rootFresh,
        read i now current inv.1 live known⟩)
  have step : ∀ (i : Fin n) now current after, I i.val now current →
      Store ids current dst (p.cell i) (p.value i) after →
      WriteThrough.Effect ids dst (p.cell i) now (p.value i) current after →
      I (i.val+1) (Heap.write now dst (p.cell i) (p.value i)) after := by
    rintro i now current after ⟨inv,kept,_⟩ _ effect
    refine ⟨p.step inv,Mem.unchanged_on_trans _ _ _ _ kept ?_,fun bad => (Nat.succ_ne_zero _ bad).elim⟩
    apply effect.outside frame
    · exact fun b _ member => Mem.valid_block_unchanged_on _ _ _ b kept member.1
    · intro j inside hit
      change (((start + (p.pos i).val) * 1 : Nat) : Int) ≤ intOfZ j ∧
        intOfZ j < (((start + (p.pos i).val) * 1 : Nat) : Int) + 1 at inside
      have lt := (p.pos i).isLt
      rcases hit.2 with ne | lo | hi
      · exact ne rfl
      · omega
      · omega
  apply Total.weaken (body step ⟨p.initial ok,Mem.unchanged_on_refl _ _,fun _ => rfl⟩)
  rintro _ _ ⟨⟨out,after,rfl,⟨silent,eq,live,final,⟨inv,kept,empty⟩,known⟩,seen⟩,bound⟩
  rw [p.end_eq inv] at known
  exact ⟨⟨out,after,rfl,⟨silent,eq,live,known,kept,empty⟩,seen.iff⟩,bound⟩

theorem run (p : Plan w dst start n) {rhs : expr}
    (world : Realizes h ids m) (agree : Agrees h w ids m) (ok : ValidContents h w)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (countFresh : tempId 3 ≠ slot) (rootFresh : tempId 0 ≠ slot)
    (rhsTy : typeof rhs = intType .u8)
    (read : ∀ (i : Fin n) now current, p.Inv i.val now →
      Realizes h ids current → Agrees h now ids current →
      ExactValue ge e (Copy.remaining le slot i.val) current rhs (intValue .u8 (p.value i))) :
    Executes standard bounds n xi ge fn k e le m (code slot p.backward rhs)
      (result p ids slot le m) := by
  exact forgetHistory (runRecorded p world agree ok count root countFresh rootFresh rhsTy read)

/-- The incoming integer is read from its original slot and converted
by the same typed byte term used by the source construction. -/
theorem runFillRecorded {c : Int} (fits : start+n ≤ dn.toNat) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m) (ok : ValidContents h w)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 2) le = some (intValue .s32 c)) :
    ExecutesRecorded standard bounds n xi ge fn k e le m fillCode
      (recorded ge (fill w dst start n fits c) ids (tempId 1) le m) := by
  apply runRecorded (fill w dst start n fits c) world agree ok count root (by decide) (by decide) rfl
  intro i now current _ _ _
  have ev : LibcMemchr.needle.Evaluates (LibcLoop.env c i) (convertInt .u8 c) :=
    .cast .u8 (.temp _ rfl arg)
  apply integer_exact ev _ ge e current
  intro j kind x bound
  unfold LibcLoop.env LibcBuffer.bindings at bound
  split at bound
  · rename_i eq
    subst j
    cases bound
    exact (PTree.gso _ _ (by decide : tempId 2 ≠ tempId 1)).trans input
  · split at bound
    · rename_i eq
      subst j
      cases bound
      exact PTree.gss _ _ _
    · contradiction

theorem runFill {c : Int} (fits : start+n ≤ dn.toNat) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m) (ok : ValidContents h w)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 2) le = some (intValue .s32 c)) :
    Executes standard bounds n xi ge fn k e le m fillCode
      (result (fill w dst start n fits c) ids (tempId 1) le m) := by
  exact forgetHistory (runFillRecorded fits arg world agree ok count root input)

/-- Load from the post-state of the preceding store. Safe order supplies
the needed source byte even if the two slices overlap. The direction
is fixed by the caller before entering the loop. -/
theorem runTransferAtRecorded (slot : ident) (base : Nat) {backward : Bool}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (safe : SafeOrder dst start src off n backward)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId base) le = some (ptrValue byte (ids src.id) off))
    (countFresh : tempId 3 ≠ slot) (rootFresh : tempId 0 ≠ slot) (baseFresh : tempId base ≠ slot) :
    ExecutesRecorded standard bounds n xi ge fn k e le m (transferAt slot base backward)
      (recorded ge (fromSlice dst start fits ok source safe) ids slot le m) := by
  let p := fromSlice dst start fits ok source safe
  apply runRecorded p world agree ok count root countFresh rootFresh rfl
  intro i now current inv live known
  let j : Fin sn.toNat := ⟨off + (p.pos i).val,
    Nat.lt_of_lt_of_le (Nat.add_lt_add_left (p.pos i).isLt off) source.1⟩
  have loaded : read? now src (j.val : Int) = some (p.value i) := p.load inv
  obtain ⟨loc,same,byteAt⟩ := read_some.mp loaded
  have eq : loc = j := Fin.ext (Int.ofNat_inj.mp same.symm)
  subst loc
  exact live.read (known src j byteAt)
    (address_exact src source.1 backward i count input countFresh baseFresh)

theorem runTransferAt (slot : ident) (base : Nat) {backward : Bool}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (safe : SafeOrder dst start src off n backward)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId base) le = some (ptrValue byte (ids src.id) off))
    (countFresh : tempId 3 ≠ slot) (rootFresh : tempId 0 ≠ slot) (baseFresh : tempId base ≠ slot) :
    Executes standard bounds n xi ge fn k e le m (transferAt slot base backward)
      (result (fromSlice dst start fits ok source safe) ids slot le m) := by
  exact forgetHistory (runTransferAtRecorded slot base fits ok source safe world agree count root input
    countFresh rootFresh baseFresh)

theorem runTransferRecorded {backward : Bool}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (safe : SafeOrder dst start src off n backward)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 1) le = some (ptrValue byte (ids src.id) off)) :
    ExecutesRecorded standard bounds n xi ge fn k e le m (transferCode backward)
      (recorded ge (fromSlice dst start fits ok source safe) ids (tempId 2) le m) := by
  exact runTransferAtRecorded (tempId 2) 1 fits ok source safe world agree count root input
    (by decide) (by decide) (by decide)

theorem runTransfer {backward : Bool}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (safe : SafeOrder dst start src off n backward)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start))
    (input : PTree.get (tempId 1) le = some (ptrValue byte (ids src.id) off)) :
    Executes standard bounds n xi ge fn k e le m (transferCode backward)
      (result (fromSlice dst start fits ok source safe) ids (tempId 2) le m) := by
  exact forgetHistory (runTransferRecorded fits ok source safe world agree count root input)

end LeanC.Native.Transfer
