; llc rejects this, so the target is given as assembly
; ERROR: inline asm: unsupported ${:bogus} in template
define void @f() {
  call void asm sideeffect "${:bogus}", ""()
  ret void
}
