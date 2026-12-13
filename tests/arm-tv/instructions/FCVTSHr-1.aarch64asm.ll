; ERROR: only float and double supported (not bfloat, half, fp128, etc.)
define float @f(half %a) {
  %r = fpext half %a to float
  ret float %r
}
