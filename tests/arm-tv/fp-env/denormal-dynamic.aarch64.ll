; ERROR: only the IEEE denormal mode is supported
; the mode is unknown, so the lifter's assumption of IEEE isn't justified
define float @f(float %x, float %y) denormal_fpenv(dynamic) {
  %r = fadd float %x, %y
  ret float %r
}
