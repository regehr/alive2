; CHECK: 1 correct transformations
;
; sha512sig1: ror64(x, 19) ^ ror64(x, 61) ^ (x >> 6)
define i64 @f(i64 %a) {
  %t1 = lshr i64 %a, 19
  %t2 = shl i64 %a, 45
  %t3 = or i64 %t1, %t2
  %t4 = lshr i64 %a, 61
  %t5 = shl i64 %a, 3
  %t6 = or i64 %t4, %t5
  %t7 = xor i64 %t3, %t6
  %t8 = lshr i64 %a, 6
  %t9 = xor i64 %t7, %t8
  ret i64 %t9
}
