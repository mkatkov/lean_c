import Tests.TestLibcDifference
import Tests.TestLibcCompare
import LeanC.Native.LibraryExport
import LeanC.Native.PointerReturn
import LeanC.Native.HeapCallStore

/-!
Does one saved probe suffice to implement the complete signed comparison?
The source certificate supplies the visits. The generic loop stores each
difference once and the return reads only that temporary or a literal.
-/
namespace Tests.LibcMemcmp
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap LeanC.Native.Aggregate LeanC.Native.Parameters
open LeanC.Native.Resource LeanC.Native.IntegerCall
open Tests.LibcDifference Tests.LibcScan Tests.LibcCompare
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

def linked (paid : Ready ctx) := functionImage (definition paid) symbol Pointer.callLayouts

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

open CompCert4Lean.Common.Globalenvs CompCert4Lean.Lib.Maps

/-- The selected library image must realize every consistent partial
heap, including inputs whose slices refer to the same allocation. -/
def Covered (p : program) :=
  ∃ initial, Genv.init_mem (Static.image p) = some initial ∧
    ∀ {h : CHeap scalarTarget} {w : Contents}, ValidContents h w →
      ∃ m, let ids := frameBlock initial.nextblock
           Realizes h ids m ∧ Agrees h w ids m

structure Implements (ctx : Nat → ScopedDraft LibcLimits.pairSlots) (p : program) : Prop where
  admitted : Ready ctx
  exactCode : p = linked admitted
  checked : checkedImport p symbol prototype = some (definition admitted)
  covered : Covered p
  invocation : ∀ {n : Nat} {xs ys : Bytes n} {h : CHeap scalarTarget} {w : Contents}
    {count count' : Int} {a : CDynamicMemoryBlock h ⟨byte,count⟩}
    {b : CDynamicMemoryBlock h ⟨byte,count'⟩} {start off : Nat} {ids : Blocks} {m : mem},
    ValidContents h w → Slice w a start xs → Slice w b off ys → Realizes h ids m → Agrees h w ids m →
    ∀ xi, Returns standard calleeCost n xi (globalenv p) (.Internal (definition admitted))
      (arguments (ids a.id) (ids b.id) start off n) m (result xs ys m)

def deliver (paid : Ready ctx) : {p : program // Implements ctx p} := by
  refine ⟨linked paid,paid,rfl,?_,?_,?_⟩
  · apply (checkedImport_iff (by change [symbol].Nodup; simp)).mpr
    exact ⟨.head _,.head _,rfl⟩
  · obtain ⟨initial,init⟩ := function_initialized (definition paid) symbol Pointer.callLayouts
    exact ⟨initial,init,fun ok =>
      (contents_iff (Volatile.symbols (globalenv (linked paid))) initial).mp ok⟩
  · intro n xs ys h w count count' a b start off ids m ok sa sb world agree xi
    exact returns paid ok sa sb world agree xi _

theorem delivery_iff : (∃ p, Implements ctx p) ↔ Ready ctx :=
  ⟨fun ⟨_,ok⟩ => ok.admitted,fun paid => ⟨_,(deliver paid).property⟩⟩

/-- Use the same checked definition in an actual call statement. -/
theorem invoke {p : program} (lib : Implements ctx p) (ok : ValidContents h w)
    (sa : Slice w a start xs) (sb : Slice w b off ys)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    {le : temp_env} {args : List expr} (visible : PTree.get symbol e = none)
    (actual : ExactArgs (globalenv p) e le m args [voidPtr,voidPtr,intType .u64]
      (arguments (ids a.id) (ids b.id) start off n))
    (xi : ExternalCalls) (caller : function) (k : cont) (dst : ident) :
    Resource.Executes standard (invocationCost standard pureCosts calleeCost) n xi (globalenv p)
      caller k e le m (callCode (some dst) symbol [voidPtr,voidPtr,intType .u64] (intType .s32) args)
      (fun tr out after => ∃ v, out = PTree.set dst v le ∧ result xs ys m tr v after) := by
  have unique : ((Static.image p).prog_defs.map Prod.fst).Nodup := by
    rw [lib.exactCode]
    change [symbol].Nodup
    simp
  exact Resource.Executes.call (standard_tick _)
    (checkedImport_resolves unique lib.checked visible) actual
    (lib.invocation ok sa sb world agree xi) (fun _ _ _ done => ⟨_,rfl,done⟩)

end Tests.LibcMemcmp
