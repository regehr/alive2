; sh3add computes (rs1 << 3) + rs2; the .uw forms first zero-extend the low
; 32 bits of rs1
define i64 @test(i64 %a, i64 %b) {
  %s3 = shl i64 %a, 3
  %r3 = add i64 %s3, %b
  %lo = and i64 %a, 4294967295
  %u1 = shl i64 %lo, 1
  %u2 = shl i64 %lo, 2
  %u3 = shl i64 %lo, 3
  %v1 = add i64 %u1, %b
  %v2 = add i64 %u2, %b
  %v3 = add i64 %u3, %b
  %x1 = xor i64 %r3, %v1
  %x2 = xor i64 %x1, %v2
  %r = xor i64 %x2, %v3
  ret i64 %r
}
