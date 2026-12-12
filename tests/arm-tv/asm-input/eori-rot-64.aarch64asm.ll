; CHECK: 1 correct
; EORXri: 64-bit element (N=1) with rotation

define i64 @f(i64 %u, i64 %a) {
  %r = xor i64 %a, 9223372036854775806
  ret i64 %r
}
