; narrow operands, printed as W registers with the w modifier: inputs
; arrive any-extended, the output is truncated
define i32 @f(i32 %a, i32 %b) {
  %r = call i32 asm "add ${0:w}, ${1:w}, ${2:w}", "=r,r,r"(i32 %a, i32 %b)
  %s = shl i32 %r, 1
  ret i32 %s
}
