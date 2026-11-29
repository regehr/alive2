; operands pinned to specific registers
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm "sub a0, t2, $2", "={x10},{x7},r"(i64 %a, i64 %b)
  ret i64 %r
}
