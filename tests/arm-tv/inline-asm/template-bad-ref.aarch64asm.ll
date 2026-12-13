; llc rejects this, so the target is given as assembly
; ERROR: inline asm: bad operand reference in template
define void @f() {
  call void asm sideeffect "// $9", ""()
  ret void
}
