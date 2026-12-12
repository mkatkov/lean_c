import LeanC.Native.HeapPrefix
import LeanC.Native.PointerOffset
import LeanC.Native.VolatileStep

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Copy

/-- The same statement works for every length. CompCert's memcpy
builtin takes a static size, so each iteration moves one memval. -/
def counter (slot : ident) := expr.Etempvar slot (intType .u64)
def remaining (le : temp_env) (slot : ident) (n : Nat) :=
  PTree.set slot (intValue .u64 n) le

def previous (slot : ident) := expr.Ebinop .Osub (counter slot) (integerLiteral .u64 1) (intType .u64)
abbrev byte := ScalarDecl.integer (.fixed .u8)

def atByte (slot id : ident) (d : ScalarDecl) :=
  addCode byte (.Ecast (.Etempvar id (ptrType d)) (ptrType byte)) (previous slot)

def move (slot toId fromId : ident) (d old : ScalarDecl) :=
  statement.Sbuiltin none (.EF_memcpy (zOfInt 1) (zOfInt 1)) [voidPtr,voidPtr]
    [atByte slot toId d,atByte slot fromId old]

def body (slot toId fromId : ident) (d old : ScalarDecl) :=
  statement.Sifthenelse (counter slot) (move slot toId fromId d old) .Sbreak

def advance (slot : ident) := statement.Sset slot (previous slot)

def loop (slot toId fromId : ident) (d old : ScalarDecl) :=
  statement.Sloop (body slot toId fromId d old) (advance slot)

variable {slot id toId fromId : ident} {d old : ScalarDecl} {i : Nat}
    {ge : genv} {e : env} {le : temp_env} {m next : mem} {src dst b : block}

theorem counter_value (ge : genv) (e : env) (le : temp_env) (m : mem) (slot : ident) (n : Nat) :
    ExactValue ge e (remaining le slot n) m (counter slot) (intValue .u64 n) :=
  temp_exact _ (PTree.gss _ _ _)

theorem previous_value (ge : genv) (e : env) (le : temp_env) (m : mem) (slot : ident)
    (bound : i+1 ≤ 18446744073709551615) :
    ExactValue ge e (remaining le slot (i+1)) m (previous slot) (intValue .u64 i) := by
  have a : InRange .u64 ((i+1 : Nat) : Int) := by
    change 0 ≤ _ ∧ _ < 18446744073709551616
    omega
  have b : InRange .u64 1 := by decide
  have ok : ringAt .differenceOp .u64 (i+1 : Nat) 1 = some (i : Int) := by
    rw [ringAt,convert_preserves a,convert_preserves b]
    change some (convertInt .u64 (((i+1 : Nat) : Int) - 1)) = _
    rw [show ((i+1 : Nat) : Int) - 1 = i by omega]
    exact congrArg some (convert_preserves (by change 0 ≤ _ ∧ _ < 18446744073709551616; omega))
  exact binary_exact _ (counter_value ge e le m slot _)
    (integerLiteral_exact .u64 1) (ring_correct _ _ .differenceOp rfl a b ok)

theorem address (ge : genv) (e : env) (m : mem) (d : ScalarDecl)
    (base : PTree.get id le = some (.Vptr b Ptrofs.zero)) (fresh : id ≠ slot)
    (bound : i+1 ≤ 18446744073709551615) :
    ExactValue ge e (remaining le slot (i+1)) m (atByte slot id d) (.Vptr b (sizeWord i)) := by
  have saved : PTree.get id (remaining le slot (i+1)) = some (.Vptr b Ptrofs.zero) :=
    (PTree.gso _ _ fresh).trans base
  have raw : ExactValue ge e (remaining le slot (i+1)) m
      (.Ecast (.Etempvar id (ptrType d)) (ptrType byte)) (ptrValue byte b 0) :=
    cast_exact _ (temp_exact _ saved) rfl
  have fits : InRange .u64 i := by change 0 ≤ _ ∧ _ < 18446744073709551616; omega
  have shifted := shift_exact (j := i) raw rfl (previous_value ge e le m slot bound) rfl fits (by omega)
  have same : offset byte i = i := Nat.mul_one _
  rw [ptrValue,same] at shifted
  exact shifted

theorem move_step (toPtr : PTree.get toId le = some (.Vptr dst Ptrofs.zero))
    (fromPtr : PTree.get fromId le = some (.Vptr src Ptrofs.zero))
    (a : toId ≠ slot) (b : fromId ≠ slot) (bound : i+1 ≤ 18446744073709551615)
    (copy : ExactCall (extcall_memcpy_sem (zOfInt 1) (zOfInt 1)) (Volatile.symbols ge)
      [.Vptr dst (sizeWord i),.Vptr src (sizeWord i)] m .Vundef next)
    (xi : ExternalCalls) fn k (e : env) (d old : ScalarDecl) tr t :
    step1 xi ge (.State fn (move slot toId fromId d old) k e (remaining le slot (i+1)) m) tr t ↔
      tr = E0 ∧ t = .State fn .Sskip k e (remaining le slot (i+1)) next := by
  have args : ExactArgs ge e (remaining le slot (i+1)) m
      [atByte slot toId d,atByte slot fromId old] [voidPtr,voidPtr]
      [.Vptr dst (sizeWord i),.Vptr src (sizeWord i)] :=
    .cons (address _ _ _ _ toPtr a bound) rfl (.cons (address _ _ _ _ fromPtr b bound) rfl .nil)
  rw [move,Volatile.builtin_step args]
  constructor
  · rintro ⟨v,out,call,rfl⟩
    obtain ⟨rfl,rfl,rfl⟩ := (copy _ _ _).mp call
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨_,_,(copy _ _ _).mpr ⟨rfl,rfl,rfl⟩,rfl⟩

end Copy
end LeanC.Native.Heap
