; CHECK: 1 incorrect transformations
;
; le instead of lt: wrong when a == b << 3.
define i1 @f(i64 %a, i64 %b) {
  %s = shl i64 %b, 3
  %c = icmp slt i64 %a, %s
  ret i1 %c
}
