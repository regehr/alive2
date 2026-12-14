; without line info, the indirect call can't have come from the call that
; the source's inline asm became
define void @f(ptr %p) {
  call void asm sideeffect "nop", ""()
  call void %p()
  ret void
}
