import Tests.TestLibcScan
import LeanC.Native.BoundedScan
import LeanC.Native.ByteProbe

/-!
Can the identical Clight loop stop at the first mismatch between two
buffers? Both reads use the same memory. The test deliberately allows
aliasing. Reaching that cursor alone cannot determine the sign of memcmp.
-/
namespace Tests.LibcCompare
open Tests.LibcScan LeanC LeanC.BoundedScan LeanC.Clight.IntegerModel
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

def mismatch (slot : ident) (a b : expr) :=
  Scan.compareBytes .differentFrom (readAt slot a) (readAt slot b)

/-- The memory proof is shared. No execution proof for a new loop
structure is necessary when both sides of the comparison are loads. -/
theorem first_difference (left : readable ge e le m slot a xs)
    (right : readable ge e le m slot b ys)
    (size : InRange .u64 n) (ty : typeof extent = intType .u64)
    (len : ∀ i, i ≤ n → ExactValue ge e (Copy.remaining le slot i) m extent (intValue .u64 n))
    (xi : ExternalCalls) (fn : function) (k : cont) (hit miss : statement) :
    let answer := scan (difference xs ys) 0
    let probe := mismatch slot a b
    Copy.Runs xi ge (Scan.steps answer)
      (.State fn (Scan.init slot extent probe hit miss) k e le m)
      (.State fn (if answer.isSome then hit else miss)
        (.Kloop1 (Scan.body slot extent probe hit miss) (Scan.advance slot) k)
        e (Copy.remaining le slot (Scan.cursor answer)) m) := by
  apply Scan.run (complete (difference xs ys)) size ty rfl len
  intro i _
  obtain ⟨hx,x⟩ := read_exact left i
  obtain ⟨hy,y⟩ := read_exact right i
  have eq : (difference xs ys i).isSome = compareValues .differentFrom (xs i) (ys i) := by
    change _ = !(decide (xs i = ys i))
    by_cases h : xs i = ys i <;> simp [difference, Int.sub_eq_zero,h]
  rw [eq]
  exact Scan.compareBytes_exact .differentFrom rfl rfl x y hx hy

/-- The flag and position agree for these two calls. Any return rule
using only those observations must be wrong on at least one sign. -/
theorem cursor_insufficient (out : Bool → Nat → Int) :
    ¬ ∀ a b : Bytes 1, (∀ i, InRange .u8 (a i)) → (∀ i, InRange .u8 (b i)) →
      let r := scan (difference a b) 0
      (out r.isSome (Scan.cursor r) < 0 ↔ memcmp a b < 0) := by
  intro all
  have less := all (fun _ => 0) (fun _ => 1) (fun _ => by decide) (fun _ => by decide)
  have more := all (fun _ => 1) (fun _ => 0) (fun _ => by decide) (fun _ => by decide)
  have hit (a b : Int) (neq : a ≠ b) :
      scan (difference (n := 1) (fun _ => a) (fun _ => b)) 0 = some (0,a-b) := by
    rw [scan,dite_eq_left (by decide : 0 < 1)]
    simp [difference,Int.sub_eq_zero,neq]
  unfold memcmp at less more
  rw [hit 0 1 (by decide)] at less
  rw [hit 1 0 (by decide)] at more
  exact (by decide : ¬ (1:Int) - 0 < 0) (more.mp (less.mpr (by decide)))

end Tests.LibcCompare
