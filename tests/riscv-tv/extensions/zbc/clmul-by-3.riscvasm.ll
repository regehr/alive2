; CHECK: 1 correct transformations
;
; a carry-less multiply by 3 is a ^ (a << 1)
define i64 @f(i64 %a) {
  %s = shl i64 %a, 1
  %r = xor i64 %a, %s
  ret i64 %r
}
