; llc rejects this, so the target is given as assembly
; ERROR: inline asm: only the default dialect is supported
define void @f() {
  call void asm sideeffect inteldialect "nop", ""()
  ret void
}
