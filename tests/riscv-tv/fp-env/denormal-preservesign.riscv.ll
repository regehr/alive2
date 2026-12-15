; ERROR: only the IEEE denormal mode is supported
; the lifter assumes subnormals are kept, not flushed
define float @f(float %x, float %y) denormal_fpenv(preservesign) {
  %r = fadd float %x, %y
  ret float %r
}
