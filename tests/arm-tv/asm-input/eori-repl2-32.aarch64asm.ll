; CHECK: 1 correct
; EORWri: 2-bit element replicated across 32 bits

define i32 @f(i32 %u, i32 %a) {
  %r = xor i32 %a, 1431655765
  ret i32 %r
}
