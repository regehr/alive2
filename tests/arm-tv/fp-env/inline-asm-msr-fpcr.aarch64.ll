; ERROR: NZCV is the only supported case for MSR
; inline asm that sets FPCR (here, to round toward zero) is rejected
define float @f(float %x, float %y) {
  call void asm sideeffect "mov x8, #0xc00000\0Amsr fpcr, x8", "~{x8}"()
  %r = fadd float %x, %y
  ret float %r
}
