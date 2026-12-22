import Tests.TestLibcMemchr
import LeanC.Traversal

/-! Both source probes are the original typed operations. -/
open LeanC

example : Traversal.search.expr = LibcMemchr.probeExpr := rfl
example : Traversal.compare.expr = LibcLimits.difference := rfl
