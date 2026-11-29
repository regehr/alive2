; z: a zero operand selects the zero register
define i64 @f(i64 %a) {
  %r = call i64 asm "orr $0, $1, ${2:x}", "=r,r,z"(i64 %a, i64 0)
  ret i64 %r
}
