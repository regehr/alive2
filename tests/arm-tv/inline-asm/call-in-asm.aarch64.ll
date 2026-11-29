; ERROR: inline asm: calls, returns, and indirect jumps are not supported
define void @f() {
  call void asm sideeffect "bl abort", "~{x30}"()
  ret void
}
