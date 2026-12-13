; TEST-ARGS: -optimize-tgt=bogus
; ERROR: inline asm: optimizing lifted asm failed: unknown pass name 'bogus'
define void @f() {
  call void asm sideeffect "nop", ""()
  ret void
}
