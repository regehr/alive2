; spelling out the default is fine
define float @f(float %x, float %y) denormal_fpenv(ieee) {
  %r = fadd float %x, %y
  ret float %r
}
