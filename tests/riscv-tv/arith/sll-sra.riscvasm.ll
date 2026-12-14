; sll and sra shift by the low 6 bits of rs2
define i64 @test(i64 %a, i64 %b, i64 %c) {
  %m = and i64 %b, 63
  %x = shl i64 %a, %m
  %y = ashr i64 %c, %m
  %r = xor i64 %x, %y
  ret i64 %r
}
