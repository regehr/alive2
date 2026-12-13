; ERROR: inline asm: clobbering sp, gp, or tp is not supported
define void @f() {
  call void asm sideeffect "nop", "~{sp}"()
  ret void
}
