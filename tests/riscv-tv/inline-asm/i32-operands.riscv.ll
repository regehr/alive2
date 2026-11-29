; narrow operands: inputs arrive any-extended, the output is truncated
define i32 @f(i32 %a, i32 %b) {
  %r = call i32 asm "addw $0, $1, $2", "=r,r,r"(i32 %a, i32 %b)
  %s = shl i32 %r, 1
  ret i32 %s
}
