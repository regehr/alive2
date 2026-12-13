; a float input to an r operand goes in a GPR as its bits
define i32 @f(float %a) {
  %r = call i32 asm "mov ${0:w}, ${1:w}", "=r,r"(float %a)
  ret i32 %r
}
