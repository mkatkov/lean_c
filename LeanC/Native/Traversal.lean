import LeanC.Native.ByteBuffer
import LeanC.Native.IntegerCall
import LeanC.Native.BoundedScan
import LeanC.Native.ByteProbe
import LeanC.Native.PointerReturn
import LeanC.Native.HeapCallStore

/-! Implementation of the admitted traversals, using the common loop
and frame proofs. Symbols and library assembly are separate. -/
namespace LeanC.LibcFunction
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.LibcScan LeanC.LibcMemchr LeanC.LibcLimits
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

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

end LeanC.LibcFunction

namespace LeanC.LibcCompare
open LeanC.LibcScan LeanC LeanC.BoundedScan LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Values CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {n : Nat} {slot : ident} {ge : genv} {e : env} {le : temp_env} {m : mem}
    {extent a b : expr} {xs ys : Bytes n}

/-- A read-only view of one parameter in this environment. Block and
offset may coincide with those of another view. -/
def readable (ge : genv) (e : env) (le : temp_env) (m : mem) (slot : ident)
    (base : expr) (xs : Bytes n) :=
  typeof base = voidPtr ∧ ∃ (blk : block) (start : Nat),
    start + n ≤ 18446744073709551615 ∧
    ∀ i : Fin n, InRange .u8 (xs i) ∧
      ExactValue ge e (Copy.remaining le slot i.val) m base (.Vptr blk (sizeWord start)) ∧
      Mem.loadv .Mint8unsigned m (ptrValue Copy.byte blk (start+i.val)) =
        some (scalarDatum Copy.byte.kind (xs i))

def readAt (slot : ident) (base : expr) :=
  Pointer.loadCode Copy.byte (Scan.byteAddress base (Copy.counter slot))

theorem read_exact (ok : readable ge e le m slot a xs) (i : Fin n) :
    InRange .u8 (xs i) ∧ ExactValue ge e (Copy.remaining le slot i.val) m
      (readAt slot a) (intValue .u8 (xs i)) := by
  obtain ⟨ty,blk,start,cap,each⟩ := ok
  obtain ⟨range,base,load⟩ := each i
  exact ⟨range,Scan.load_byte (Scan.address_exact ty rfl base
    (Copy.counter_value _ _ le _ slot i.val) (by omega)) load⟩

end LeanC.LibcCompare

namespace LeanC.LibcMemcmp
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open LeanC.LibcDifference LeanC.LibcScan LeanC.LibcCompare
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

abbrev leftId := tempId 0
abbrev rightId := tempId 1
abbrev extentId := tempId 2
abbrev cursorId := tempId 3
abbrev savedId := tempId 4
abbrev symbol := tempId 5

def params := [(leftId,voidPtr),(rightId,voidPtr),(extentId,intType .u64)]
def prototype := Ctypes.Tfunction [voidPtr,voidPtr,intType .u64] (intType .s32) cc_default

def subtractBytes (x y : expr) :=
  expr.Ebinop (ringOperator .differenceOp) (intCastCode .s32 x)
    (intCastCode .s32 y) (intType .s32)

def delta (slot : ident) (a b : expr) :=
  subtractBytes (readAt slot a) (readAt slot b)

private def left := localPlace leftId voidPtr
private def right := localPlace rightId voidPtr
private def extent := localPlace extentId (intType .u64)
private def saved := expr.Etempvar savedId (intType .s32)
private def zero := intCastCode .s32 (integerLiteral .u64 0)
private def hit := statement.Sreturn (some saved)
private def miss := statement.Sreturn (some zero)

variable {ctx : Nat → ScopedDraft LibcLimits.pairSlots}

def definition (_paid : Ready ctx) : function :=
  { functionBody params (intType .s32)
      (Scan.initSaved cursorId savedId extent (delta cursorId left right) hit miss) with
    fn_temps := [(cursorId,intType .u64),(savedId,intType .s32)] }

variable {n : Nat} {xs ys : Bytes n} {h : CHeap scalarTarget} {w : Contents}
    {count count' : Int} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩} {start off : Nat}
    {ge : genv} {e : env} {ids : Blocks} {m : mem}

theorem load_slice (s : Slice w a start xs)
    (world : Realizes h ids m) (agree : Agrees h w ids m) (i : Fin n) :
    Mem.loadv .Mint8unsigned m (ptrValue byte (ids a.id) (start+i.val)) =
      some (scalarDatum byte.kind (xs i)) := by
  have fits := s.1
  have read := agree a ⟨start+i.val,by omega⟩ (s.2 i)
  rw [ptrValue,Mem.loadv,world.unsigned a (by omega)]
  exact read.load

/-- Lift a window in the common source description across frame entry. -/
theorem readable_in_frame {ps : List Binding} {alloc mid after : mem} {base : expr}
    (ok : ValidContents h w) (s : Slice w a start xs)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (frame : Frame ge ps m e alloc mid after)
    (ty : typeof base = voidPtr)
    (ptr : ∀ l, ExactValue ge e l mid base (.Vptr (ids a.id) (sizeWord start)))
    (slot : ident) (l : temp_env) : readable ge e l mid slot base xs := by
  refine ⟨ty,ids a.id,start,s.bound,?_⟩
  intro i
  exact ⟨s.range ok i,ptr _,(frame.loadv (load_slice s world agree i)).1⟩

/-- Promotion and subtraction depend only on the two byte values,
independently of how their addresses were computed. -/
theorem subtractBytes_exact {l : temp_env} {p q : expr} {a b : Int}
    (tp : typeof p = intType .u8) (tq : typeof q = intType .u8)
    (x : ExactValue ge e l m p (intValue .u8 a)) (y : ExactValue ge e l m q (intValue .u8 b))
    (hx : InRange .u8 a) (hy : InRange .u8 b) :
    InRange .s32 (a-b) ∧ ExactValue ge e l m (subtractBytes p q) (intValue .s32 (a-b)) := by
  have wide {z : Int} (hz : InRange .u8 z) : InRange .s32 z := by
    rw [← (show convertInt .s32 z = z from promotion_value hz)]
    exact convert_range _ _
  have sub := subtract hx hy
  exact ⟨finish_range (k := .s32) sub,binary_exact _ (Scan.promote_byte tp x hx)
    (Scan.promote_byte tq y hy)
    (ring_correct ge.genv_cenv m .differenceOp rfl (wide hx) (wide hy) sub)⟩

theorem delta_exact {l : temp_env} {slot : ident} {p q : expr}
    (xp : readable ge e l m slot p xs) (yp : readable ge e l m slot q ys) (i : Fin n) :
    InRange .s32 (xs i - ys i) ∧
    ExactValue ge e (Copy.remaining l slot i.val) m (delta slot p q) (intValue .s32 (xs i-ys i)) := by
  obtain ⟨hx,x⟩ := read_exact xp i
  obtain ⟨hy,y⟩ := read_exact yp i
  exact subtractBytes_exact rfl rfl x y hx hy

def calleeCost := Resource.costs ⟨fun n => 9*n+7⟩ ⟨fun _ => 24⟩ CResource.zero

def arguments (l r : block) (start off n : Nat) : List val :=
  [.Vptr l (sizeWord start),.Vptr r (sizeWord off),intValue .u64 n]

def result (xs ys : Bytes n) (m : mem) : ReturnPost := fun tr v after =>
  tr = E0 ∧ v = intValue .s32 (memcmp xs ys) ∧
  Mem.unchanged_on (fun blk _ => Mem.valid_block m blk) m after

theorem returns (paid : Ready ctx) (ok : ValidContents h w)
    (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (xi : ExternalCalls) (ge : genv) :
    Returns standard calleeCost n xi ge (.Internal (definition paid))
      (arguments (ids a.id) (ids b.id) start off n) m (result xs ys m) := by
  intro k resume
  obtain ⟨r,tr,v,answer,_⟩ := visits ok sa sb paid
  let x := Binding.address leftId .Tvoid (ids a.id) (sizeWord start)
  let y := Binding.address rightId .Tvoid (ids b.id) (sizeWord off)
  let z := Binding.mk extentId (.integer (.fixed .u64)) n sa.length
  have distinct : ([x,y,z].map Binding.id).Nodup := by
    change [leftId,rightId,extentId].Nodup
    decide
  obtain ⟨e,alloc,mid,after,frame⟩ := frame_exists ge m distinct
  let le := create_undef_temps (definition paid).fn_temps
  have len (l : temp_env) (i : Nat) (_ : i ≤ n) :
      ExactValue ge e (Copy.remaining l cursorId i) mid extent (intValue .u64 n) :=
    frame.bound.read (a := z) (.tail _ (.tail _ (.head _))) _
  have diff (l : temp_env) (i : Fin n) (_ : i.val ∈ tr) :
      ∃ d : Int, InRange .s32 d ∧ (if d = 0 then none else some d) = difference xs ys i ∧
        ExactValue ge e (Copy.remaining l cursorId i.val) mid (delta cursorId left right)
          (intValue .s32 d) := by
    have xp := readable_in_frame (base := left) ok sa world agree frame rfl
      (frame.bound.read (a := x) (.head _)) cursorId l
    have yp := readable_in_frame (base := right) ok sb world agree frame rfl
      (frame.bound.read (a := y) (.tail _ (.head _))) cursorId l
    obtain ⟨range,exact⟩ := delta_exact xp yp i
    exact ⟨_,range,rfl,exact⟩
  obtain ⟨out,walk,kept⟩ := Scan.runSaved (le := le) v (by decide : cursorId ≠ savedId)
    sa.length rfl rfl len diff xi (definition paid) k hit miss
  let ret := if r.isSome then saved else zero
  have read : ExactValue ge e out mid ret (intValue .s32 (memcmp xs ys)) := by
    rw [← answer]
    cases r with
    | none => exact cast_exact _ (integerLiteral_exact .u64 0) rfl
    | some p => exact kept p.1 p.2 rfl
  rw [show (if r.isSome then hit else miss) = statement.Sreturn (some ret) by
    unfold ret; split <;> rfl] at walk
  have ty : typeof ret = intType .s32 := by unfold ret; split <;> rfl
  have endCall := frame.returnFromBody (fn := definition paid)
    (out := intValue .s32 (memcmp xs ys)) rfl rfl walk resume read (by rw [ty]; rfl)
  apply Total.weaken endCall
  rintro log last ⟨eq,silent,_,cost,same⟩
  exact ⟨⟨_,_,eq,silent,rfl,same⟩,standard_iff.mpr
    (cost.relax (Nat.add_le_add_right (Scan.savedSteps_le r) 2) (Nat.le_refl _) (Nat.le_refl _))⟩

end LeanC.LibcMemcmp


namespace LeanC.Traversal
open LeanC.Clight LeanC.Clight.IntegerModel LibcScan
open Native Native.Heap Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Memory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

def lower (op : Traversal) {ctx : Nat → ScopedDraft op.scope}
    (paid : op.Ready ctx) : function := by
  cases op with
  | search => exact LibcFunction.definition paid
  | compare => exact LibcMemcmp.definition paid

/-- An implementation must have the expected prototype and implement
the operation at every valid size, including zero, in any global environment. -/
def Implements (op : Traversal) (fn : function) : Prop :=
  match op with
  | .search => type_of_fundef (.Internal fn) = LibcFunction.prototype ∧
    ∀ ge : genv, ∀ {n start : Nat} {h : CHeap scalarTarget} {count : Int}
    (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (xs : Bytes n)
    {c : Int} {ids : Blocks} {m : mem},
    start + n ≤ count.toNat → (∀ i, InRange .u8 (xs i)) → InRange .s32 c →
    Realizes h ids m → Agrees h (LibcBuffer.contents ref xs start) ids m →
    ∀ (xi : ExternalCalls) (k : cont), call_cont k = k →
      LibcFunction.Executes xs fn ge xi k (ids ref.id) start c m
  | .compare => type_of_fundef (.Internal fn) = LibcMemcmp.prototype ∧
    ∀ ge : genv, ∀ {n : Nat} {xs ys : Bytes n} {h : CHeap scalarTarget} {w : Contents}
    {count count' : Int} {a : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count'⟩} {start off : Nat} {ids : Blocks} {m : mem},
    ValidContents h w → LibcDifference.Slice w a start xs → LibcDifference.Slice w b off ys → Realizes h ids m → Agrees h w ids m →
    ∀ xi, Returns standard LibcMemcmp.calleeCost n xi ge (.Internal fn)
      (LibcMemcmp.arguments (ids a.id) (ids b.id) start off n) m (LibcMemcmp.result xs ys m)

theorem lowering (op : Traversal) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :
    op.Implements (op.lower paid) := by
  cases op with
  | search =>
    refine ⟨rfl,?_⟩
    intro ge n start h count ref xs c ids m fits range arg world agree xi k resume
    exact LibcFunction.executes ref xs paid fits range arg world agree ge xi k resume
  | compare =>
    refine ⟨rfl,?_⟩
    intro ge n xs ys h w count count' a b start off ids m ok sa sb world agree xi
    exact LibcMemcmp.returns paid ok sa sb world agree xi ge

end LeanC.Traversal
