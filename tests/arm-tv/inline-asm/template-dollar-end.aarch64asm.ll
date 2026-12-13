; llc rejects this, so the target is given as assembly
; ERROR: inline asm: template ends with '$'
define void @f() {
  call void asm sideeffect "nop $", ""()
  ret void
}
