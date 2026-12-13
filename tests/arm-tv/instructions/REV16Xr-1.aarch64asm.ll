; rev16 swaps the bytes within each 16-bit halfword
define i64 @f(i64 %a) {
  %hi = shl i64 %a, 8
  %hm = and i64 %hi, -71777214294589696
  %lo = lshr i64 %a, 8
  %lm = and i64 %lo, 71777214294589695
  %r = or i64 %hm, %lm
  ret i64 %r
}
