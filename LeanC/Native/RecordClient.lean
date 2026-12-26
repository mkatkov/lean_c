import LeanC.Contract.RecordClient
import LeanC.Native.Record
import LeanC.Native.GuardedRead
import LeanC.Native.StaticPool
import LeanC.Native.PointerReturn
import LeanC.Native.MoveDirection

/-! A client of three library calls. The first pointer is saved and
compared with live addresses to recover its offset. Pointer subtraction
would require the offset to be representable in ptrdiff_t. -/
namespace LeanC.Native.RecordClient
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.LibcBuffer (byte)
open LeanC.LibcDifference (Slice)
open LeanC.LibcScan LeanC.ConsumeRecord
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def params := [(tempId 7,voidPtr),(tempId 8,intType .s32),(tempId 9,intType .u64)]
def prototype := Ctypes.type.Tfunction [voidPtr,intType .s32,intType .u64] (intType .u64) cc_default
def temps := [(tempId 0,ptrType byte),(tempId 1,intType .u64),(tempId 2,intType .s32),
  (tempId 3,intType .u64),(tempId 4,ptrType byte),(tempId 5,intType .u64),(tempId 6,voidPtr)]

def root := expr.Etempvar (tempId 0) (ptrType byte)
def needle := expr.Etempvar (tempId 2) (intType .s32)
def suffixPtr := expr.Etempvar (tempId 4) (ptrType byte)
def find := callCode (some (tempId 6)) (Static.poolId 0 1) [voidPtr,intType .s32,intType .u64]
  voidPtr [root,needle,Transfer.extent]
def move := callCode none (Static.poolId 0 4) [voidPtr,voidPtr,intType .u64]
  voidPtr [root,suffixPtr,Transfer.extent]
def fill := callCode none (Static.poolId 0 2) [voidPtr,intType .s32,intType .u64]
  voidPtr [root,needle,Transfer.extent]

def locate : expr := .Ebinop .Oeq (.Ecast (.Etempvar (tempId 6) voidPtr) (ptrType byte))
  (Transfer.address (tempId 1) false 0) (intType .s32)

def clear := statement.Ssequence Record.onMiss (Record.prepareClear fill)
def update := Record.prepareMove (.Ssequence move clear)

def useResult : statement :=
  .Sifthenelse (GuardedRead.test (tempId 6)) Record.onMiss
    (ScanBranch.hitCode (tempId 1) Transfer.extent locate update Record.onMiss)

def code := statement.Ssequence find useResult

def action : statement :=
  .Ssequence (.Sset (tempId 0) (.Ecast (localPlace (tempId 7) voidPtr) (ptrType byte)))
    (.Ssequence (.Sset (tempId 2) (localPlace (tempId 8) (intType .s32)))
      (.Ssequence (.Sset (tempId 3) (localPlace (tempId 9) (intType .u64))) code))

variable {ctx : Nat → LeanC.RecordClient.Local}

def definition (_paid : LeanC.RecordClient.Ready ctx) : function :=
  { functionBody params (intType .u64)
    (.Ssequence action (.Sreturn (some (Copy.counter (tempId 5))))) with fn_temps := temps }

theorem signature (paid : LeanC.RecordClient.Ready ctx) :
    type_of_fundef (.Internal (definition paid)) = prototype := rfl

end LeanC.Native.RecordClient
