; narrow floating-point operands are NaN-boxed
define float @f(float %a, float %b) {
  %r = call float asm "fsub.s $0, $1, $2", "=f,f,f"(float %a, float %b)
  ret float %r
}
