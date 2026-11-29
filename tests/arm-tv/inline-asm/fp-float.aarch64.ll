; floating-point register operands, printed as S registers
define float @f(float %a, float %b) {
  %r = call float asm "fsub ${0:s}, ${1:s}, ${2:s}", "=w,w,w"(float %a, float %b)
  ret float %r
}
