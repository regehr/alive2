; CHECK: 1 correct transformations
define i1 @f(i64 %a, i64 %b) {
  %s = shl i64 %b, 3
  %c = icmp slt i64 %a, %s
  ret i1 %c
}
