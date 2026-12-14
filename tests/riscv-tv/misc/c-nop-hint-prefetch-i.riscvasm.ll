; c.nop with a nonzero immediate is a hint, and so is prefetch.i: neither
; has any effect
define i64 @test(i64 %x) {
  %r = add i64 %x, 1
  ret i64 %r
}
