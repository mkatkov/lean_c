import LeanC.MemoryWriter
import LeanC.Native.MoveDirection
import LeanC.Native.StatementCost
import LeanC.Native.PointerReturn

/-! Callable byte writers. A shared frame proof copies the three parameters
into the loop's typed temporaries and returns the original destination.
Only the second parameter and choice of loop vary between the writers. -/
namespace LeanC.Native.Writer
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.ByteTransfer
open LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def inputType (op : MemoryWriter) := if op = .fill then intType .s32 else voidPtr
def inputTemp (op : MemoryWriter) := if op = .fill then intType .s32 else ptrType byte
def inputSlot (op : MemoryWriter) := if op = .fill then tempId 2 else tempId 1
def cursor (op : MemoryWriter) := if op = .fill then tempId 1 else tempId 2

def params (op : MemoryWriter) :=
  [(tempId 6,voidPtr),(tempId 7,inputType op),(tempId 8,intType .u64)]

def prototype (op : MemoryWriter) :=
  Ctypes.type.Tfunction [voidPtr,inputType op,intType .u64] voidPtr cc_default

def temps (op : MemoryWriter) :=
  [(tempId 0,ptrType byte),(inputSlot op,inputTemp op),(cursor op,intType .u64),(tempId 3,intType .u64)]

def body : MemoryWriter → statement
  | .fill => Transfer.fillCode
  | .copy => Transfer.transferCode false
  | .move => Transfer.moveCode

def action (op : MemoryWriter) : statement :=
  .Ssequence (.Sset (tempId 0) (.Ecast (localPlace (tempId 6) voidPtr) (ptrType byte)))
    (.Ssequence (.Sset (inputSlot op)
      (.Ecast (localPlace (tempId 7) (inputType op)) (inputTemp op)))
      (.Ssequence (.Sset (tempId 3) (localPlace (tempId 8) (intType .u64))) (body op)))

def result := expr.Etempvar (tempId 0) (ptrType byte)

def definition (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (_paid : op.Ready ctx) :
    function :=
  { functionBody (params op) voidPtr (.Ssequence (action op) (.Sreturn (some result))) with
    fn_temps := temps op }

theorem signature (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :
    type_of_fundef (.Internal (definition op paid)) = prototype op := rfl

def bodyTime : MemoryWriter → StepCost
  | .fill | .copy => ⟨fun n => n*6 + 6⟩
  | .move => ⟨fun n => 12*n+18⟩

def bytes (op : MemoryWriter) := if op = .fill then 20 else 24
def ticks (op : MemoryWriter) : StepCost := ⟨fun n => (bodyTime op).val n + 13⟩
def bounds (op : MemoryWriter) := costs (ticks op) ⟨fun _ => bytes op⟩ CResource.zero

theorem frame_size (op : MemoryWriter) (ge : genv) : frameBytes ge (params op) = bytes op := by
  cases op <;> rfl

variable {h : CHeap scalarTarget} {dn sn c : Int} {start off n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w : Contents} {xs : LibcScan.Bytes n} {ids : Blocks} {m : mem}

def effect (p : Plan w dst start n) (ids : Blocks) (m after : mem) :=
  Realizes h ids after ∧ Agrees h p.final ids after ∧
  Mem.unchanged_on (Transfer.outside m (ids dst.id) start n) m after

private theorem release {initial changed after : mem} {p : Plan w dst start n}
    (world : Realizes h ids initial)
    (entry : Mem.unchanged_on (fun b _ => Mem.valid_block initial b) initial m)
    (done : effect p ids m changed)
    (kept : Mem.unchanged_on (fun b _ => Mem.valid_block initial b) changed after) :
    effect p ids initial after := by
  refine ⟨done.1.kept kept world.valid,Agrees.kept done.2.1 kept (fun i lt _ => world.valid i lt),
    Mem.unchanged_on_trans _ _ changed _ (Mem.unchanged_on_trans _ _ m _ ?_ ?_) ?_⟩
  · exact Mem.unchanged_on_implies _ _ _ _ entry (fun _ _ h _ => h.1)
  · exact Mem.unchanged_on_implies _ _ _ _ done.2.2 (fun b _ h _ =>
      ⟨Mem.valid_block_unchanged_on _ _ _ b entry h.1,h.2⟩)
  · exact Mem.unchanged_on_implies _ _ _ _ kept (fun _ _ h _ => h.1)

/-- The same argument and postcondition convention applies to all
three implementations, including the empty one-past case. -/
def ExecutesCall (op : MemoryWriter) (fn : function) (p : Plan w dst start n)
    (arg : val) (ids : Blocks) (m : mem) (xi : ExternalCalls) (ge : genv) :=
  let dest := ptrValue byte (ids dst.id) start
  Returns standard (bounds op) n xi ge (.Internal fn) [dest,arg,intValue .u64 n] m
    (fun tr v after => tr = E0 ∧ v = dest ∧ effect p ids m after)

private theorem runFrame (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope}
    (paid : op.Ready ctx) (p : Plan w dst start n)
    (arg : Binding) (id : arg.id = tempId 7) (ty : arg.type = inputType op)
    (cast : ∀ mid, Cop.sem_cast arg.datum (inputType op) (inputTemp op) mid = some arg.datum)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (xi : ExternalCalls) (ge : genv)
    (run : ∀ f k e le mid, Realizes h ids mid → Agrees h w ids mid →
      PTree.get (tempId 3) le = some (intValue .u64 n) →
      PTree.get (tempId 0) le = some (ptrValue byte (ids dst.id) start) →
      PTree.get (inputSlot op) le = some arg.datum →
      Executes standard (costs (bodyTime op) CResource.zero CResource.zero) n xi ge f k e le mid
        (body op) (Transfer.result p ids (cursor op) le mid)) :
    ExecutesCall op (definition op paid) p arg.datum ids m xi ge := by
  have size : InRange .u64 n := by
    have bound := LibcLimits.extent_bound dst p.fits
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega
  let dest := Binding.address (tempId 6) .Tvoid (ids dst.id) (sizeWord (offset byte start))
  let len := Binding.mk (tempId 8) (.integer (.fixed .u64)) n size
  let ps := [dest,arg,len]
  have unique : (ps.map Binding.id).Nodup := by
    change [tempId 6,arg.id,tempId 8].Nodup
    rw [id]
    decide
  have parameters : formals ps = params op := by
    change [(tempId 6,voidPtr),(arg.id,arg.type),(tempId 8,intType .u64)] = _
    rw [id,ty]
    rfl
  obtain ⟨e,before,mid,after,frame⟩ := frame_exists ge m unique
  have parent := frame.entry_preserves
  have active := world.unchanged parent
  have known : Agrees h w ids mid := Agrees.unchanged agree parent
  unfold ExecutesCall definition bounds
  rw [← parameters,← frame_size op ge,← parameters]
  apply frame.returnAfterWithTemps (temps op)
    (t := ⟨fun n => (bodyTime op).val n + 9⟩) (peak := CResource.zero)
  intro f k
  let l := create_undef_temps (temps op)
  let first := PTree.set (tempId 0) dest.datum l
  let second := PTree.set (inputSlot op) arg.datum first
  let init := PTree.set (tempId 3) len.datum second
  have root : PTree.get (tempId 0) init = some dest.datum :=
    (PTree.gso _ _ (by decide : tempId 0 ≠ tempId 3)).trans
      ((PTree.gso _ _ (by cases op <;> decide : tempId 0 ≠ inputSlot op)).trans (PTree.gss _ _ _))
  have input : PTree.get (inputSlot op) init = some arg.datum :=
    (PTree.gso _ _ (by cases op <;> decide : inputSlot op ≠ tempId 3)).trans (PTree.gss _ _ _)
  have loop := run f k e init mid active known (PTree.gss _ _ _) root input
  have rhs := frame.bound.read (a := arg) (.tail _ (.head _)) first
  rw [id,ty] at rhs
  have staged := StatementCost.setThen (dst := tempId 3)
    (frame.bound.read (a := len) (.tail _ (.tail _ (.head _))) second) loop
  have staged' := StatementCost.setThen (dst := inputSlot op)
    (cast_exact (inputTemp op) rhs (cast mid)) staged
  have full := StatementCost.setThen (dst := tempId 0)
    (cast_exact (ptrType byte) (frame.bound.read (a := dest) (.head _) l) rfl) staged'
  apply Total.weaken full
  rintro log last ⟨⟨out,changed,rfl,silent,rfl,live,final,outside,_⟩,budget⟩
  refine ⟨⟨_,changed,rfl,silent,?_,?_,dest.datum,?_,rfl⟩,budget⟩
  · apply Mem.unchanged_on_implies _ _ _ _ outside
    intro blk j localBlock valid
    exact ⟨valid,.inl (fun same => localBlock (same.symm ▸ world.valid _ dst.id_lt_next))⟩
  · exact fun _ kept => release world parent ⟨live,final,outside⟩ kept
  · exact temp_exact _ ((PTree.gso _ _ (by cases op <;> decide : tempId 0 ≠ cursor op)).trans root)

theorem runFill {ctx : Nat → ScopedDraft LibcBuffer.scope}
    (paid : MemoryWriter.Ready .fill ctx) (fits : start+n ≤ dn.toNat) (arg : InRange .s32 c)
    (world : Realizes h ids m) (agree : Agrees h w ids m) (ok : ValidContents h w)
    (xi : ExternalCalls) (ge : genv) :
    ExecutesCall .fill (definition .fill paid) (fill w dst start n fits c)
      (intValue .s32 c) ids m xi ge := by
  let second := Binding.mk (tempId 7) (.integer (.fixed .s32)) c arg
  apply runFrame .fill paid _ second rfl rfl second.self_cast world agree xi ge
  intro f k e le mid live known count root input
  rw [show costs (bodyTime .fill) CResource.zero CResource.zero = Transfer.bounds from
    Transfer.bounds_eq.symm]
  exact Transfer.runFill fits arg live known ok count root input

theorem runCopy {ctx : Nat → ScopedDraft ByteOffset.scope}
    (paid : MemoryWriter.Ready .copy ctx) (fits : start+n ≤ dn.toNat)
    (ok : ValidContents h w) (source : LibcDifference.Slice w src off xs)
    (apart : Disjoint dst start src off n)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (xi : ExternalCalls) (ge : genv) :
    ExecutesCall .copy (definition .copy paid) (copy dst start fits ok source apart)
      (ptrValue byte (ids src.id) off) ids m xi ge := by
  let second := Binding.address (tempId 7) .Tvoid (ids src.id) (sizeWord (offset byte off))
  apply runFrame .copy paid _ second rfl rfl (fun _ => rfl) world agree xi ge
  intro f k e le mid live known count root input
  rw [show costs (bodyTime .copy) CResource.zero CResource.zero = Transfer.bounds from
    Transfer.bounds_eq.symm]
  exact Transfer.runTransfer fits ok source (apart.safe false) live known count root input

theorem move_time : costs (bodyTime .move) CResource.zero CResource.zero = Transfer.moveBounds := by
  rw [Transfer.moveBounds,Transfer.bounds_eq]
  change costs ⟨fun n => 12*n+18⟩ CResource.zero CResource.zero =
    costs ⟨fun n => 1 + (6*n+9 + (1+(1+(n*6+6))))⟩ CResource.zero CResource.zero
  congr 2
  funext n
  omega

theorem runMove {ctx : Nat → ScopedDraft ByteOffset.scope}
    (paid : MemoryWriter.Ready .move ctx) (fits : start+n ≤ dn.toNat)
    (ok : ValidContents h w) (source : LibcDifference.Slice w src off xs)
    (world : Realizes h ids m) (agree : Agrees h w ids m)
    (xi : ExternalCalls) (ge : genv) :
    ExecutesCall .move (definition .move paid) (move dst start fits ok source)
      (ptrValue byte (ids src.id) off) ids m xi ge := by
  let second := Binding.address (tempId 7) .Tvoid (ids src.id) (sizeWord (offset byte off))
  apply runFrame .move paid _ second rfl rfl (fun _ => rfl) world agree xi ge
  intro f k e le mid live known count root input
  rw [move_time]
  exact Transfer.runMove fits ok source (paid.body n) live known count root input

/-- The implementation respects the precise frame, returned pointer
and memory effect for every call admitted by the byte contract. -/
def Implements (op : MemoryWriter) (fn : function) : Prop :=
  type_of_fundef (.Internal fn) = prototype op ∧
  ∀ {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {ids : Blocks} {m : mem}
    (fits : start+n ≤ dn.toNat) (ok : ValidContents h w),
    Realizes h ids m → Agrees h w ids m → ∀ xi ge,
    match op with
    | .fill => ∀ c, InRange .s32 c →
      ExecutesCall .fill fn (fill w dst start n fits c) (intValue .s32 c) ids m xi ge
    | .copy => ∀ {sn : Int} {src : CDynamicMemoryBlock h ⟨byte,sn⟩} {off : Nat}
        {xs : LibcScan.Bytes n} (source : LibcDifference.Slice w src off xs)
        (apart : Disjoint dst start src off n),
      ExecutesCall .copy fn (copy dst start fits ok source apart)
        (ptrValue byte (ids src.id) off) ids m xi ge
    | .move => ∀ {sn : Int} {src : CDynamicMemoryBlock h ⟨byte,sn⟩} {off : Nat}
        {xs : LibcScan.Bytes n} (source : LibcDifference.Slice w src off xs),
      ExecutesCall .move fn (move dst start fits ok source)
        (ptrValue byte (ids src.id) off) ids m xi ge

abbrev lower (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :=
  definition op paid

theorem lowering (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :
    Implements op (definition op paid) := by
  refine ⟨rfl,?_⟩
  intro h dn start n dst w ids m fits ok world agree xi ge
  cases op with
  | fill => exact fun _ arg => runFill paid fits arg world agree ok xi ge
  | copy => exact fun source apart => runCopy paid fits ok source apart world agree xi ge
  | move => exact fun source => runMove paid fits ok source world agree xi ge

end LeanC.Native.Writer

namespace LeanC.MemoryWriter
open Native

abbrev Implements := Writer.Implements
abbrev lower (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :=
  Writer.definition op paid

theorem lowering (op : MemoryWriter) {ctx : Nat → ScopedDraft op.scope} (paid : op.Ready ctx) :
    op.Implements (op.lower paid) := Writer.lowering op paid

end LeanC.MemoryWriter
