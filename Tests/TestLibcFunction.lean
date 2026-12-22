import Tests.TestLibcLimits
import Tests.TestLibcLink
import LeanC.Native.LibraryExport
import LeanC.Native.BoundedScan
import LeanC.Native.ByteProbe
import LeanC.Native.PointerReturn
import LeanC.Native.HeapCallStore

/-!
Does the same admitted byte traversal implement a library invocation for
all inputs, including interior pointers and zero-length slices? Use the
existing function image, parameter frame, pointer and bounded-loop rules.
The delivery here is a library function. It supplies no main or hosted
startup and does not change the executable scalar registry.
-/
namespace Tests.LibcFunction
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open Tests.LibcScan Tests.LibcMemchr Tests.LibcLimits
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Require admission at every size before constructing a single function.
Include the return and the three live formal parameters. -/
def Ready (ctx : Nat → ScopedDraft slots) :=
  ∀ n, BoundedScan.Admitted ((ctx n).forActivation 3) probeExpr n

def limitsAt (n : Nat) := limits n (4 + n * 10) 4 n

theorem ready : Ready limitsAt := by
  intro n
  have inner := (admission_iff n (4+n*10) 4 n).mpr (by omega)
  constructor
  · intro pos
    have single := inner.body pos
    refine CExpr.ResourceProof.derive ⟨single.accepted,?_⟩ ⟨single.additional,?_⟩
    · exact ⟨trivial,(show 7+1 ≤ 4+n*10 by omega),(by decide : 3 ≤ 4)⟩
    · exact ⟨trivial,(show 1+0 ≤ n from pos)⟩
  · refine ⟨inner.accepted,trivial,?_,?_⟩
    · change (scanWork probeExpr).val n + 1 ≤ 4 + n*10
      rw [exact_work]
      omega
    · exact Nat.add_le_add_right (bounds n).2 3
  · exact ⟨inner.additional,trivial,Nat.le_trans (Nat.le_of_eq (Nat.add_zero _)) inner.additional.2⟩

theorem rejects_short_frame : ¬ Ready (fun n => limits n (4+n*10) 3 n) := by
  intro h
  have bad := (h 0).accepted.2.2
  exact (by decide : ¬ 4 ≤ 3) bad.2

abbrev symbol := tempId 4
abbrev baseId := tempId 0
abbrev needleId := tempId 1
abbrev extentId := tempId 2
abbrev cursorId := tempId 3

def params := [(baseId,voidPtr),(needleId,intType .s32),(extentId,intType .u64)]
def prototype := Ctypes.Tfunction [voidPtr,intType .s32,intType .u64] voidPtr cc_default

private def base := localPlace baseId voidPtr
private def extent := localPlace extentId (intType .u64)
private def search := localPlace needleId (intType .s32)
private def counter := Copy.counter cursorId
private def test := Scan.probe base counter search
private def found := Scan.hit base counter
private def hit := statement.Sreturn (some found)
private def miss := statement.Sreturn (some Scan.nullPtr)

variable {ctx : Nat → ScopedDraft slots}

def definition (_paid : Ready ctx) : function :=
  { functionBody params voidPtr (Scan.init cursorId extent test hit miss) with
    fn_temps := [(cursorId,intType .u64)] }

def linked (paid : Ready ctx) := functionImage (definition paid) symbol Pointer.callLayouts

theorem imported (paid : Ready ctx) :
    checkedImport (linked paid) symbol prototype = some (definition paid) := by
  apply (checkedImport_iff (by change [symbol].Nodup; simp)).mpr
  exact ⟨.head _,.head _,rfl⟩

def arguments (b : block) (start n : Nat) (c : Int) : List val :=
  [.Vptr b (sizeWord start), intValue .s32 c, intValue .u64 n]

def bindings (b : block) (start : Nat) {n : Nat} {c : Int}
    (arg : InRange .s32 c) (size : InRange .u64 n) : List Binding :=
  [.address baseId .Tvoid b (sizeWord start),
   .mk needleId (.integer (.fixed .s32)) c arg, .mk extentId (.integer (.fixed .u64)) n size]

theorem frame_size (g : genv) : frameBytes g params = 20 := by rfl

variable {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem}

/-- A library invocation preserves every caller block, including any
other aliases. New parameter slots are released. A hit designates a
live caller byte, and a miss returns the target null value. -/
def Executes (fn : function) (ge : genv) (xi : ExternalCalls) (k : cont)
    (b : block) (start : Nat) (c : Int) (m : mem) : Prop :=
  let result := scan (matchByte xs c) 0
  let answer := LibcBuffer.address b start (result.map Prod.fst)
  let entry := state.Callstate (.Internal fn) (arguments b start n c) k m
  Total xi ge entry fun log last => ∃ after,
    last = .Returnstate answer k after ∧ events log = E0 ∧ log.length = Scan.steps result + 2 ∧
    Budget entry log last (Scan.steps result + 2) 20 0 ∧
    Mem.unchanged_on (fun blk _ => Mem.valid_block m blk) m after

private theorem execute_visits (paid : Ready ctx)
    (fits : start + n ≤ count.toNat) (ok : domain c xs)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    {r : Option (Fin n × Unit)} {tr : List Nat} (v : Visits (matchByte xs c) 0 r tr)
    (ge : genv) (xi : ExternalCalls) (k : cont) (resume : call_cont k = k) :
    Executes xs (definition paid) ge xi k (ids ref.id) start c m := by
  let b := ids ref.id
  let ps := bindings b start ok.1 ok.2.1
  have distinct : (ps.map Binding.id).Nodup := by
    change [baseId,needleId,extentId].Nodup
    decide
  obtain ⟨e,alloc,mid,after,frame⟩ := frame_exists ge m distinct
  let le := create_undef_temps (definition paid).fn_temps
  have ptr (t : temp_env) : ExactValue ge e t mid base (.Vptr b (sizeWord start)) :=
    frame.bound.read (a := .address baseId .Tvoid b (sizeWord start)) (.head _) t
  have arg (t : temp_env) : ExactValue ge e t mid search (intValue .s32 c) :=
    frame.bound.read (a := .mk needleId (.integer (.fixed .s32)) c ok.1) (.tail _ (.head _)) t
  have len (i : Nat) (_hi : i ≤ n) :
      ExactValue ge e (Copy.remaining le cursorId i) mid extent (intValue .u64 n) :=
    frame.bound.read (a := .mk extentId (.integer (.fixed .u64)) n ok.2.1)
      (.tail _ (.tail _ (.head _))) _
  have capacity := extent_bound ref fits
  have compare (i : Fin n) (_hi : i.val ∈ tr) :
      ExactValue ge e (Copy.remaining le cursorId i.val) mid test
        (intValue .s32 (truthInt (matchByte xs c i).isSome)) := by
    have read := (frame.loadv (LibcBuffer.load ref xs fits world agree i)).1
    have cmp : ExactValue ge e (Copy.remaining le cursorId i.val) mid test
        (intValue .s32 (truthInt (decide (xs i = convertInt .u8 c)))) :=
      Scan.probe_exact rfl rfl (ptr _) (Copy.counter_value _ _ le _ cursorId i.val)
        (by omega) rfl (arg _) ok.1 (ok.2.2 i) read
    by_cases eq : xs i = convertInt .u8 c <;> simpa [matchByte,eq] using cmp
  have walk := Scan.run v ok.2.1 rfl rfl len compare xi (definition paid) k hit miss
  unfold Executes
  rw [← v.spec.1]
  cases r with
  | none =>
    have ret := frame.returnFromBody (fn := definition paid) (a := Scan.nullPtr)
      (out := Vnullptr) rfl rfl walk resume Scan.null_exact rfl
    exact ret.weaken (fun _ _ h => ⟨after,h⟩)
  | some p =>
    obtain ⟨i,_⟩ := p
    have address : ExactValue ge e (Copy.remaining le cursorId i.val) mid found
        (ptrValue Copy.byte b (start + i.val)) :=
      Scan.hit_exact rfl rfl (ptr _) (Copy.counter_value _ _ le _ cursorId i.val) (by omega)
    have ret := frame.returnFromBody (fn := definition paid) (a := found)
      (out := ptrValue Copy.byte b (start+i.val)) rfl rfl walk resume address rfl
    exact ret.weaken (fun _ _ h => ⟨after,h⟩)

include ref in
/-- Source admission establishes the actual visits used in the
implementation proof. Neither an arbitrary predicate nor a call-site
assumption about the expected result is an input to the lowering. -/
theorem visits (paid : Ready ctx)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c) :
    domain c xs ∧ ∃ tr, Visits (matchByte xs c) 0 (scan (matchByte xs c) 0) tr := by
  have ok : domain c xs := ⟨arg,by
    have capacity := extent_bound ref fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega,range⟩
  have cert := LibcLoop.checked ref xs fits (paid n)
  obtain ⟨r,run,_,rfl⟩ := cert.covers () c ok
  have v := (LibcLoop.reference ref xs fits run).2.2
  exact ⟨ok,_,v.spec.1 ▸ v⟩

theorem executes (paid : Ready ctx)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i)) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h (LibcBuffer.contents ref xs start) ids m)
    (ge : genv) (xi : ExternalCalls) (k : cont) (resume : call_cont k = k) :
    Executes xs (definition paid) ge xi k (ids ref.id) start c m := by
  obtain ⟨ok,_,v⟩ := visits ref xs paid fits range arg
  exact execute_visits ref xs paid fits ok world agree v ge xi k resume

open CompCert4Lean.Common.Globalenvs CompCert4Lean.Lib.Maps

/-- Every permitted slice can be realized by the memory model of the
linked library image. This includes an empty slice at the end. -/
def Covered (p : program) :=
  ∃ initial, Genv.init_mem (Static.image p) = some initial ∧
    ∀ {n start : Nat} {h : CHeap scalarTarget} {count : Int}
      (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n),
      start + n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) →
      ∃ m, let ids := frameBlock initial.nextblock
           Realizes h ids m ∧ Agrees h (LibcBuffer.contents ref xs start) ids m

structure Implements (ctx : Nat → ScopedDraft slots) (p : program) : Prop where
  admitted : Ready ctx
  exactCode : p = linked admitted
  checked : checkedImport p symbol prototype = some (definition admitted)
  covered : Covered p
  invocation : ∀ {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem},
    start + n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) → InRange .s32 c →
    Realizes h ids m → Agrees h (LibcBuffer.contents ref xs start) ids m →
    ∀ (xi : ExternalCalls) (k : cont), call_cont k = k →
      Executes xs (definition admitted) (globalenv p) xi k (ids ref.id) start c m

def deliver (paid : Ready ctx) : {p : program // Implements ctx p} := by
  refine ⟨linked paid,paid,rfl,imported paid,?_,?_⟩
  · obtain ⟨initial,init⟩ := function_initialized (definition paid) symbol Pointer.callLayouts
    refine ⟨initial,init,?_⟩
    intro n start h count ref xs fits range
    obtain ⟨m,world,agree,_⟩ := LibcBuffer.coverage ref xs fits range
      (Volatile.symbols (globalenv (linked paid))) initial
    exact ⟨m,world,agree⟩
  · intro n start h count ref xs c ids m fits range arg world agree
    exact executes ref xs paid fits range arg world agree _

theorem delivery_iff : (∃ p, Implements ctx p) ↔ Ready ctx :=
  ⟨fun ⟨_,h⟩ => h.admitted, fun a => ⟨_,(deliver a).property⟩⟩

/-- Any caller with a visible binding and correctly evaluated arguments
enters the very function for which invocation is proved. -/
theorem dispatch {p : program} (ok : Implements ctx p) {e le args values}
    (visible : PTree.get symbol e = none)
    (actual : ExactArgs (globalenv p) e le m args [voidPtr,intType .s32,intType .u64] values)
    (xi : ExternalCalls) caller k dst tr next :
    step1 xi (globalenv p) (.State caller
        (callCode dst symbol [voidPtr,intType .s32,intType .u64] voidPtr args) k e le m) tr next ↔
    tr = E0 ∧ next = .Callstate (.Internal (definition ok.admitted)) values (.Kcall dst caller e le k) m :=
  checkedImport_entry (by rw [ok.exactCode]; change [symbol].Nodup; simp)
    ok.checked visible actual xi caller k dst tr next

end Tests.LibcFunction
