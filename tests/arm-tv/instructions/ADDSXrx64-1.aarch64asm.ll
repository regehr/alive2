; CHECK: 1 correct transformations
define i1 @f(i64 %a, i64 %b) {
  %s = shl i64 %b, 1
  %r = add i64 %a, %s
  %c = icmp eq i64 %r, 0
  ret i1 %c
}
