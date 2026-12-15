; ERROR: Unsupported instruction: CSRR
; the dynamic rounding mode (rm = dyn) is assumed to be round to nearest,
; ties to even, so anything that writes frm, fflags or fcsr is rejected
define float @f(float %x, float %y) {
  %r = fadd float %x, %y
  ret float %r
}
