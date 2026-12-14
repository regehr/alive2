; bclr, bext, and binv clear, extract, and invert bit rs2 & 63
define i64 @test(i64 %a, i64 %b) {
  %m = and i64 %b, 63
  %bit = shl i64 1, %m
  %nbit = xor i64 %bit, -1
  %c = and i64 %a, %nbit
  %sh = lshr i64 %a, %m
  %e = and i64 %sh, 1
  %i = xor i64 %a, %bit
  %ce = add i64 %c, %e
  %r = add i64 %ce, %i
  ret i64 %r
}
