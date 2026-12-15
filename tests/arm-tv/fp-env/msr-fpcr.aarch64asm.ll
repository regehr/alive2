; ERROR: NZCV is the only supported case for MSR
; setting FPCR.FZ makes this fadd flush subnormals, which the lifter
; doesn't model
define float @f(float %x, float %y) {
  %r = fadd float %x, %y
  ret float %r
}
