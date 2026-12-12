import LeanC.Clight.StaticLiterals
import LeanC.Native.FieldReadLayout

namespace LeanC.Native.Static
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype
open CompCert4Lean.Common.AST (init_data init_data_size init_data_list_size globvar memory_chunk prog_defmap)

/-- Input words become CompCert initializers directly. Narrow signed
elements and unsigned elements of the same size have identical encodings. -/
def integerInit (k : IntKind) (z : Int) : init_data :=
  match k with
  | .s8 | .u8 => .Init_int8 (word z)
  | .s16 | .u16 => .Init_int16 (word z)
  | .s32 | .u32 => .Init_int32 (word z)
  | .s64 | .u64 => .Init_int64 (longWord z)

abbrev chunk (k : IntKind) := Aggregate.scalarChunk (.scalarInt k)

def array (k : IntKind) (zs : List Int) : Ctypes.type :=
  .Tarray (intType k) (zOfInt zs.length) noattr

def readOnly : StaticLiteralForm → Bool
  | .stringStorage => true
  | .tableStorage _ => false

def global (s : StaticLiteral) : globvar Ctypes.type :=
  let k := literalKind s.form
  ⟨array k s.values, s.values.map (integerInit k), readOnly s.form, false⟩

def place (id : ident) (s : StaticLiteral) : expr := .Evar id (global s).gvar_info

def access (s : StaticLiteral) : permission := if readOnly s.form then .Readable else .Writable

theorem kind (s : StaticLiteral) : literalKind s.form = s.element.kind := by cases s <;> rfl

theorem values_range (s : StaticLiteral) : ∀ z ∈ s.values, InRange (literalKind s.form) z := by
  have h := s.payload_range
  unfold StaticLiteral.values
  generalize s.form = form at *
  cases form with
  | tableStorage k => exact h
  | stringStorage =>
    intro z hz
    rcases List.mem_append.mp hz with mem | last
    · exact h z mem
    · cases List.mem_singleton.mp last
      exact ⟨by decide, by decide⟩

structure ElementLayout (ce : composite_env) (k : IntKind) (z : Int) : Prop where
  size : intOfZ (sizeof ce (intType k)) = integerBytes k
  align : intOfZ (alignof ce (intType k)) = integerBytes k
  mode : access_mode (intType k) = .By_value (chunk k)
  bytes : intOfZ (size_chunk (chunk k)) = integerBytes k
  init : intOfZ (init_data_size (integerInit k z)) = integerBytes k
  stride : intOfZ (Genv.init_data_alignment (integerInit k z)) = integerBytes k
  positive : 0 < integerBytes k

theorem element_layout (ce : composite_env) (k : IntKind) (z : Int) : ElementLayout ce k z := by
  cases k <;> exact ⟨rfl, rfl, rfl, rfl, rfl, rfl, by decide⟩

theorem init_size (k : IntKind) (zs : List Int) :
    intOfZ (init_data_list_size (zs.map (integerInit k))) = staticBytes k zs := by
  induction zs with
  | nil => change 0 = integerBytes k * 0; rw [Int.mul_zero]
  | cons z zs ih =>
    rw [List.map_cons, init_data_list_size, Aggregate.Layout.plus,
      (element_layout (PTree.empty _) k z).init, ih]
    change integerBytes k + integerBytes k * (zs.length : Int) = integerBytes k * ((z::zs).length : Int)
    rw [List.length_cons, Int.natCast_add, Int.mul_add, Int.natCast_one, Int.mul_one, Int.add_comm]

theorem array_layout (ce : composite_env) (k : IntKind) (zs : List Int) :
    intOfZ (sizeof ce (array k zs)) = staticBytes k zs ∧
    intOfZ (alignof ce (array k zs)) = integerBytes k ∧
    complete_type ce (array k zs) = true := by
  have h := element_layout ce k 0
  refine ⟨?_, h.align, by cases k <;> rfl⟩
  rw [array, sizeof, Aggregate.Layout.times, Aggregate.Layout.maximum, intOfZ_zOfInt, h.size]
  change integerBytes k * max 0 (zs.length : Int) = _
  rw [Int.max_eq_right (Int.natCast_nonneg _)]
  rfl

theorem divisible {x y : Z} (dv : intOfZ x ∣ intOfZ y) : ZArith.BinInt.Z.divide x y := by
  obtain ⟨n,eq⟩ := dv
  refine ⟨zOfInt n, ?_⟩
  change y = zOfInt (intOfZ x * intOfZ (zOfInt n))
  rw [intOfZ_zOfInt, ← eq, zOfInt_intOfZ]

theorem aligned (k : IntKind) (zs : List Int) (pos : Z) (dv : integerBytes k ∣ intOfZ pos) :
    Genv.init_data_list_aligned pos (zs.map (integerInit k)) := by
  induction zs generalizing pos with
  | nil => trivial
  | cons z zs ih =>
    have h := element_layout (PTree.empty _) k z
    rw [List.map_cons, Genv.init_data_list_aligned]
    constructor
    · apply divisible; rw [h.stride]; exact dv
    · apply ih; rw [Aggregate.Layout.plus, h.init]; exact Int.dvd_add dv (Int.dvd_refl _)

theorem initializable (s : StaticLiteral) :
    Genv.init_data_list_aligned .Z0 (global s).gvar_init ∧
    ∀ sym ofs, init_data.Init_addrof sym ofs ∉ (global s).gvar_init := by
  refine ⟨aligned _ _ _ (Int.dvd_zero _), ?_⟩
  intro sym ofs mem
  obtain ⟨z,_,eq⟩ := List.mem_map.mp mem
  unfold integerInit at eq
  split at eq <;> contradiction

end LeanC.Native.Static
