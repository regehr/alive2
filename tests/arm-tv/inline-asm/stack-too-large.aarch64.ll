; ERROR: inline asm: scratch-stack requirement is too large
; the asm uses 8 GiB of stack
define void @f() {
  call void asm sideeffect "mov x9, #0x200000000\0Asub sp, sp, x9\0Astr xzr, [sp]\0Aneg x9, x9\0Asub sp, sp, x9", ""()
  ret void
}
