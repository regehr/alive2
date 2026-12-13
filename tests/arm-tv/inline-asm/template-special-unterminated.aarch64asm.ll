; llc rejects this, so the target is given as assembly
; ERROR: inline asm: unterminated ${:...} in template
define void @f() {
  call void asm sideeffect "${:uid", ""()
  ret void
}
