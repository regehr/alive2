; CHECK: 1 correct transformations
define i64 @f(i64 %a, i64 %b) {
  %s = shl i64 %b, 2
  %r = add i64 %a, %s
  ret i64 %r
}
