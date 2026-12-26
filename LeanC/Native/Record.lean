import LeanC.Native.StatementCost
import LeanC.Contract.RecordSetup
import LeanC.Native.ScanBranch
import LeanC.Native.ByteTransfer
import LeanC.Contract.RecordExecution
import LeanC.Native.ByteProbe

/-! The record consumer is one Clight statement with six typed
temporaries. Slots 0, 2 and 3 contain the root, delimiter and count.
Slot 1 holds the scan cursor, then the cut and finally the clear cursor.
Slot 4 saves the suffix pointer. Slot 5 retains the transfer cursor as
the output length. The miss path writes the original length there. -/
namespace LeanC.Native.Record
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

open LeanC.LibcDifference (Slice)
open LeanC.LibcScan LeanC.ConsumeRecord

variable {h : CHeap scalarTarget} {dn c : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    {ids : Blocks} {ge : genv} {xi : ExternalCalls} {fn : function} {k : cont}
    {e : env} {le : temp_env} {m : mem}

def probe := Scan.compareBytes .equalTo
  (Pointer.loadCode byte (Transfer.address (tempId 1) false 0))
  (lowerInteger LibcMemchr.needle.tree)

theorem test (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 2) le = some (intValue .s32 c)) (i : Fin n) :
    ExactValue ge e (Copy.remaining le (tempId 1) i.val) m probe
      (intValue .s32 (truthInt (matchByte xs c i).isSome)) := by
  let j : Fin dn.toNat := ⟨start+i.val,
    Nat.lt_of_lt_of_le (Nat.add_lt_add_left i.isLt start) s.1⟩
  have load := world.read (ge := ge) (e := e) (agree ref j (s.2 i))
    (Transfer.address_exact (slot := tempId 1) ref s.1 false i count root (by decide) (by decide))
  have value : ExactValue ge e (Copy.remaining le (tempId 1) i.val) m
      (lowerInteger LibcMemchr.needle.tree) (intValue .u8 (convertInt .u8 c)) :=
    cast_exact _ (temp_exact (intType .s32)
      ((PTree.gso _ _ (by decide : tempId 2 ≠ tempId 1)).trans needle)) (int_cast _ _ arg m)
  have cmp := Scan.compareBytes_exact .equalTo rfl rfl load value (s.range ok i) (convert_range _ _)
  change ExactValue _ _ _ _ probe (intValue .s32 (truthInt (decide (xs i = convertInt .u8 c)))) at cmp
  by_cases eq : xs i = convertInt .u8 c <;> simpa [matchByte,eq] using cmp

theorem frame {mid after : mem} {b : block} {a d : Nat}
    (split : a+d = n)
    (left : Mem.unchanged_on (Transfer.outside m b start a) m mid)
    (right : Mem.unchanged_on (Transfer.outside mid b (start+a) d) mid after) :
    Mem.unchanged_on (Transfer.outside m b start n) m after := by
  refine Mem.unchanged_on_trans _ _ mid _ ?_ ?_
  · apply Mem.unchanged_on_implies _ _ _ _ left
    rintro q j ⟨valid,apart⟩ _
    refine ⟨valid,?_⟩
    rcases apart with ne | lo | hi
    · exact .inl ne
    · exact .inr (.inl lo)
    · exact .inr (.inr (by omega))
  · apply Mem.unchanged_on_implies _ _ _ _ right
    rintro q j ⟨valid,apart⟩ _
    refine ⟨Mem.valid_block_unchanged_on _ _ _ _ left valid,?_⟩
    rcases apart with ne | lo | hi
    · exact .inl ne
    · exact .inr (.inl (by omega))
    · exact .inr (.inr (by omega))

def post (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) (c : Int)
    (w : Contents) (ids : Blocks) (m : mem) : Resource.Post := fun tr out after =>
  tr = E0 ∧ Realizes h ids after ∧
  Mem.unchanged_on (Transfer.outside m (ids ref.id) start n) m after ∧
  (memchr xs c = none → after = m) ∧
  ∃ y, Agrees h y ids after ∧
    runs ref start xs ⟨c,w,length (memchr xs c),y,
      (List.range (LibcMemchr.endOfReads (memchr xs c)),trace ref start xs (memchr xs c))⟩ ∧
    PTree.get (tempId 5) out = some (intValue .u64 (length (memchr xs c)))

def advanceBy (slot : Nat) :=
  addCode byte (.Etempvar (tempId 0) (ptrType byte)) (Copy.counter (tempId slot))

def prepareClear (body : statement) : statement :=
  .Ssequence (.Sset (tempId 0) (advanceBy 3))
    (.Ssequence (.Sset (tempId 3) (lowerInteger RecordSetup.cursor.tree))
      (.Ssequence (.Sset (tempId 2) (lowerInteger RecordSetup.clearValue.tree)) body))

def clear := prepareClear Transfer.fillCode

def both : statement := .Ssequence (Transfer.transferAt (tempId 5) 4 false) clear

def prepareMove (body : statement) : statement :=
  .Ssequence (.Sset (tempId 1) (lowerInteger RecordSetup.cut.tree))
    (.Ssequence (.Sset (tempId 4) (advanceBy 1))
      (.Ssequence (.Sset (tempId 3) (lowerInteger RecordSetup.keep.tree)) body))

def onHit := prepareMove both

def onMiss : statement := .Sset (tempId 5) (lowerInteger RecordSetup.count.tree)

def code := ScanBranch.hitCode (tempId 1) Transfer.extent probe onHit onMiss

private def time : StepCost := ⟨fun n => n*6 + 6⟩

private theorem advance {a j : Nat}
    (range : InRange .u64 a)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (arg : PTree.get (tempId j) le = some (intValue .u64 a)) :
    ExactValue ge e le m (advanceBy j) (ptrValue byte (ids ref.id) (start+a)) :=
  shift_exact (temp_exact _ root) rfl (temp_exact _ arg) rfl range (by omega)

variable {ctx : ScopedDraft LibcBuffer.scope} {i : Fin n}

/-- The result saved before clearing survives operand preparation. -/
theorem stageClear {body : statement} {post : Resource.Post} {peak : CellCost} (t : Nat)
    (s : Slice w ref start xs) (i : Fin n)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (cut : PTree.get (tempId 1) le = some (intValue .u64 (i.val+1 : Nat)))
    (len : PTree.get (tempId 3) le = some (intValue .u64 (remaining i)))
    (res : PTree.get (tempId 5) le = some (intValue .u64 (remaining i)))
    (next : ∀ l,
      PTree.get (tempId 3) l = some (intValue .u64 (i.val+1 : Nat)) →
      PTree.get (tempId 0) l = some (ptrValue byte (ids ref.id) (start+remaining i)) →
      PTree.get (tempId 2) l = some (intValue .s32 0) →
      PTree.get (tempId 5) l = some (intValue .u64 (remaining i)) →
      Executes standard (costs ⟨fun _ => t⟩ peak CResource.zero) (i.val+1)
        xi ge fn k e l m body post) :
    Executes standard (costs ⟨fun _ => t+9⟩ peak CResource.zero) (i.val+1)
      xi ge fn k e le m (prepareClear body) post := by
  have bound := s.bound
  have a := advance (ge := ge) (e := e) (m := m) (ref := ref) (ids := ids)
    (RecordSetup.keep_eval (by omega) i).range root len
  apply StatementCost.setThenPeak (t := ⟨fun _ => t+6⟩) a
  apply StatementCost.setThenPeak (t := ⟨fun _ => t+3⟩)
    (temp_exact (intType .u64) ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 0)).trans cut))
  apply StatementCost.setThenPeak (t := ⟨fun _ => t⟩) (integerLiteral_exact .s32 0)
  exact next _
    ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 2)).trans (PTree.gss _ _ _))
    ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 2)).trans
      ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 3)).trans (PTree.gss _ _ _)))
    (PTree.gss _ _ _)
    ((PTree.gso _ _ (by decide : tempId 5 ≠ tempId 2)).trans
      ((PTree.gso _ _ (by decide : tempId 5 ≠ tempId 3)).trans
        ((PTree.gso _ _ (by decide : tempId 5 ≠ tempId 0)).trans res)))

private theorem runClear {mid : mem} (paid : Admitted ctx n)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (found : memchr xs c = some i) (live : Realizes h ids mid)
    (moved : Agrees h (movePlan ok s i).final ids mid)
    (kept : Mem.unchanged_on (Transfer.outside m (ids ref.id) start (remaining i)) m mid)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (cut : PTree.get (tempId 1) le = some (intValue .u64 (i.val+1 : Nat)))
    (len : PTree.get (tempId 3) le = some (intValue .u64 (remaining i)))
    (res : PTree.get (tempId 5) le = some (intValue .u64 (remaining i))) :
    Executes standard (StatementCost.cost (time.val (i.val+1)+9)) (i.val+1)
      xi ge fn k e le mid clear (post ref start xs c w ids m) := by
  apply stageClear (time.val (i.val+1)) s i root cut len res
  intro l count dst zero saved
  let p := movePlan ok s i
  let q := clearPlan s i p.final
  have done := Transfer.runFill (ge := ge) (xi := xi) (fn := fn) (k := k) (e := e)
    (dst := ref) (start := start+remaining i) (n := i.val+1) (c := 0)
    q.fits (by decide) live moved (p.final_valid ok) count dst zero
  rw [Transfer.bounds_eq] at done
  apply Total.weaken (StatementCost.reprice (u := ⟨fun _ => time.val (i.val+1)⟩)
    (N := i.val+1) done (Nat.le_refl _))
  rintro _ _ ⟨⟨out,after,rfl,silent,rfl,world,known,untouched,_⟩,budget⟩
  refine ⟨⟨_,after,rfl,silent,world,frame (partition i) kept untouched,
    fun miss => False.elim (by rw [miss] at found; contradiction),q.final,known,?_,?_⟩,budget⟩
  · apply (runs_iff paid _).mpr
    refine ⟨⟨ok,s,arg⟩,?_,rfl⟩
    change ConsumeRecord.Post w ref start xs c (length (memchr xs c)) q.final
    rw [found]
    exact hit ok s found (mid := p.final) rfl rfl
  · rw [found]
    exact (PTree.gso _ _ (by decide : tempId 5 ≠ tempId 1)).trans saved

private theorem runBoth (paid : Admitted ctx n)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (found : memchr xs c = some i) (world : Realizes h ids m) (agree : Agrees h w ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (cut : PTree.get (tempId 1) le = some (intValue .u64 (i.val+1 : Nat)))
    (len : PTree.get (tempId 3) le = some (intValue .u64 (remaining i)))
    (input : PTree.get (tempId 4) le =
      some (ptrValue byte (ids ref.id) (start+(i.val+1)))) :
    Executes standard (StatementCost.cost (n*6+23)) n xi ge fn k e le m both
      (post ref start xs c w ids m) := by
  let p := movePlan ok s i
  have move := Transfer.runTransferAt (tempId 5) 4 (ge := ge) (xi := xi) (fn := fn)
    (k := .Kseq clear k) (e := e) (le := le) (dst := ref) (start := start) p.fits ok
    (suffix_slice s i) (forward_iff.mpr (forward ok s i)) world agree len root input
    (by decide) (by decide) (by decide)
  rw [Transfer.bounds_eq] at move
  have eq : n*6+23 = time.val (remaining i) + (time.val (i.val+1)+9) + 2 := by
    have := partition i
    simp [time]
    omega
  rw [eq]
  refine StatementCost.seq n (n := remaining i) (r := i.val+1) (t := time)
    (u := ⟨fun _ => time.val (i.val+1)+9⟩)
    (P := fun l mid => l = Copy.remaining le (tempId 5) (remaining i) ∧
      Realizes h ids mid ∧ Agrees h p.final ids mid ∧
      Mem.unchanged_on (Transfer.outside m (ids ref.id) start (remaining i)) m mid ∧
      (remaining i = 0 → mid = m)) move ?_
  rintro _ mid ⟨rfl,live,known,kept,_⟩
  exact runClear paid ok s arg found live known kept
    ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 5)).trans root)
    ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 5)).trans cut)
    ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 5)).trans len) (PTree.gss _ _ _)

/-- Establish the cut, the suffix address and the retained count
before any continuation, including one that calls another function. -/
theorem stageMove {body : statement} {post : Resource.Post} {peak : CellCost} (t : Nat)
    (s : Slice w ref start xs) (i : Fin n)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (next : ∀ l,
      PTree.get (tempId 0) l = some (ptrValue byte (ids ref.id) start) →
      PTree.get (tempId 1) l = some (intValue .u64 (i.val+1 : Nat)) →
      PTree.get (tempId 3) l = some (intValue .u64 (remaining i)) →
      PTree.get (tempId 4) l = some (ptrValue byte (ids ref.id) (start+(i.val+1))) →
      Executes standard (costs ⟨fun _ => t⟩ peak CResource.zero) n xi ge fn k e l m body post) :
    Executes standard (costs ⟨fun _ => t+9⟩ peak CResource.zero) n xi ge fn k e
      (Copy.remaining le (tempId 1) i.val) m (prepareMove body) post := by
  have bound := s.bound
  have cut := RecordSetup.cut_eval (by omega) i
  have keep := RecordSetup.keep_eval (by omega) i
  let scanned := Copy.remaining le (tempId 1) i.val
  let l := PTree.set (tempId 1) (intValue .u64 (i.val+1 : Nat)) scanned
  have cutHeld : PTree.get (tempId 1) l = some (intValue .u64 (i.val+1 : Nat)) :=
    PTree.gss _ _ _
  have rootHeld : PTree.get (tempId 0) l = some (ptrValue byte (ids ref.id) start) :=
    (PTree.gso _ _ (by decide : tempId 0 ≠ tempId 1)).trans
      ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 1)).trans root)
  let l' := PTree.set (tempId 4) (ptrValue byte (ids ref.id) (start+(i.val+1))) l
  have countHeld : PTree.get (tempId 3) l' = some (intValue .u64 n) :=
    (PTree.gso _ _ (by decide : tempId 3 ≠ tempId 4)).trans
      ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans
        ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans count))
  have before : IntegerMatches (RecordSetup.bindings i) scanned := by
    intro j kind x eq
    unfold RecordSetup.bindings at eq
    split at eq
    · rename_i h
      subst j
      cases eq
      exact PTree.gss _ _ _
    · split at eq
      · rename_i h
        subst j
        cases eq
        exact (PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans count
      · contradiction
  have after : IntegerMatches (RecordSetup.afterCut i) l' := by
    intro j kind x eq
    unfold RecordSetup.afterCut RecordSetup.bindings at eq
    split at eq
    · rename_i h
      subst j
      cases eq
      exact (PTree.gso _ _ (by decide : tempId 1 ≠ tempId 4)).trans cutHeld
    · split at eq
      · rename_i h
        subst j
        cases eq
        exact countHeld
      · contradiction
  apply StatementCost.setThenPeak (t := ⟨fun _ => t+6⟩) (integer_exact cut before ge e m)
  apply StatementCost.setThenPeak (t := ⟨fun _ => t+3⟩)
    (advance (ref := ref) (ids := ids) cut.range rootHeld cutHeld)
  apply StatementCost.setThenPeak (t := ⟨fun _ => t⟩) (integer_exact keep after ge e m)
  exact next _
    ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 3)).trans
      ((PTree.gso _ _ (by decide : tempId 0 ≠ tempId 4)).trans rootHeld))
    ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 3)).trans
      ((PTree.gso _ _ (by decide : tempId 1 ≠ tempId 4)).trans cutHeld))
    (PTree.gss _ _ _)
    ((PTree.gso _ _ (by decide : tempId 4 ≠ tempId 3)).trans (PTree.gss _ _ _))

private theorem runHit (paid : Admitted ctx n)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (found : memchr xs c = some i) (world : Realizes h ids m) (agree : Agrees h w ids m)
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (count : PTree.get (tempId 3) le = some (intValue .u64 n)) :
    Executes standard (StatementCost.cost (n*6+32)) n xi ge fn k e
      (Copy.remaining le (tempId 1) i.val) m onHit (post ref start xs c w ids m) := by
  exact stageMove (n*6+23) s i root count (fun _ => runBoth paid ok s arg found world agree)

private theorem runMiss (paid : Admitted ctx n)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (absent : memchr xs c = none) (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n)) :
    Executes standard (StatementCost.cost (n*6+32)) n xi ge fn k e
      (Copy.remaining le (tempId 1) n) m onMiss (post ref start xs c w ids m) := by
  apply StatementCost.reprice (n := n) (t := ⟨fun _ => 1⟩) _ (by change 1 ≤ n*6+32; omega)
  refine Executes.set (v := intValue .u64 n)
    (temp_exact (intType .u64) ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans count))
    (standard_tick n _ _ rfl)
    ⟨rfl,world,Mem.unchanged_on_refl _ _,fun _ => rfl,w,agree,?_,?_⟩
  · apply (runs_iff paid _).mpr
    refine ⟨⟨ok,s,arg⟩,?_,rfl⟩
    change ConsumeRecord.Post w ref start xs c (length (memchr xs c)) w
    rw [absent]
    exact miss ok s absent
  · rw [absent]
    exact PTree.gss _ _ _

def bounds (n : Nat) := ScanBranch.cost (StatementCost.cost (n*6+32))

/-- Admission covers setup as well as the loops. The proof uses the
actual prefix visited on this slice and returns a source execution in
agreement with the resulting Clight memory. -/
theorem run (paid : RecordSetup.Admitted ctx n)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (count : PTree.get (tempId 3) le = some (intValue .u64 n))
    (root : PTree.get (tempId 0) le = some (ptrValue byte (ids ref.id) start))
    (needle : PTree.get (tempId 2) le = some (intValue .s32 c)) :
    Executes standard (bounds n) n xi ge fn k e le m code (post ref start xs c w ids m) := by
  have visits := LiveSearch.visits s (LiveSearch.execute ok s arg paid.loops.search)
  apply ScanBranch.runHit visits s.length rfl rfl
  · intro j _
    exact temp_exact _ ((PTree.gso _ _ (by decide : tempId 3 ≠ tempId 1)).trans count)
  · exact fun i _ => test ok s arg world agree count root needle i
  · change Executes standard _ n xi ge fn k e
      (Copy.remaining le (tempId 1) (Scan.cursor (BoundedScan.scan (matchByte xs c) 0))) m
      (if (BoundedScan.scan (matchByte xs c) 0).isSome then onHit else onMiss) _
    cases answer : BoundedScan.scan (matchByte xs c) 0 with
    | none =>
      exact runMiss paid.loops ok s arg (by rw [memchr,answer]; rfl) world agree count
    | some pair =>
      exact runHit (i := pair.1) paid.loops ok s arg (by rw [memchr,answer]; rfl) world agree root count

end LeanC.Native.Record
