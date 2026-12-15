; ERROR: Unsupported instruction: CSRR
; inline asm that sets frm (here, to round toward zero) is rejected
define float @f(float %x, float %y) {
  call void asm sideeffect "fsrmi 1", ""()
  %r = fadd float %x, %y
  ret float %r
}
