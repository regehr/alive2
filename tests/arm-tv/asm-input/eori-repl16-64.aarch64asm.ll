; CHECK: 1 correct
; EORXri: 16-bit element replicated across 64 bits

define i64 @f(i64 %u, i64 %a) {
  %r = xor i64 %a, -71777214294589696
  ret i64 %r
}
