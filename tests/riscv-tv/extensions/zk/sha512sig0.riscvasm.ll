; CHECK: 1 correct transformations
;
; sha512sig0: ror64(x, 1) ^ ror64(x, 8) ^ (x >> 7)
define i64 @f(i64 %a) {
  %t1 = lshr i64 %a, 1
  %t2 = shl i64 %a, 63
  %t3 = or i64 %t1, %t2
  %t4 = lshr i64 %a, 8
  %t5 = shl i64 %a, 56
  %t6 = or i64 %t4, %t5
  %t7 = xor i64 %t3, %t6
  %t8 = lshr i64 %a, 7
  %t9 = xor i64 %t7, %t8
  ret i64 %t9
}
