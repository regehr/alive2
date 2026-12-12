; CHECK: 1 correct
; EORWri: 32-bit element whose ones wrap around

define i32 @f(i32 %u, i32 %a) {
  %r = xor i32 %a, 2147483649
  ret i32 %r
}
