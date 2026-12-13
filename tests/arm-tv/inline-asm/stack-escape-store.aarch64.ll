; ERROR: inline asm: escaping scratch-stack addresses are not supported
; the asm stores a stack address into the stack
define void @f() {
  call void asm sideeffect "sub sp, sp, #16\0Amov x9, sp\0Astr x9, [sp]\0Aadd sp, sp, #16", ""()
  ret void
}
