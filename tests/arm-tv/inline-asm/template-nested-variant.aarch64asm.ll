; llc rejects this, so the target is given as assembly
; ERROR: inline asm: nested variants in template
define void @f() {
  call void asm sideeffect "$($(nop$)$)", ""()
  ret void
}
