import LeanC.Native.Contract.Lifetime
import LeanC.Native.Precision
import LeanC.Native.SavedArguments
import LeanC.Native.GuardedRead
import LeanC.Native.Contract.TableArguments
import LeanC.Native.Contract.TableRead
import LeanC.Native.Contract.Pointer
import LeanC.Native.Contract.ArgumentHistory
import LeanC.Native.Contract.Resize

/-! Clight proofs for stateful arguments, registered table writers,
argument histories, pointer argument dispatch and guarded scalar allocation.
Source-only clients use LeanC.Contracts. -/
