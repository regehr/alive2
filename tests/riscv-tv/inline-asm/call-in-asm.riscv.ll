; ERROR: inline asm: calls, returns, and indirect jumps are not supported
define void @f() {
  call void asm sideeffect "call abort", "~{x1}"()
  ret void
}
