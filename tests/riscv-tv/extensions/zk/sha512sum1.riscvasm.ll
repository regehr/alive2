; CHECK: 1 correct transformations
;
; sha512sum1: ror64(x, 14) ^ ror64(x, 18) ^ ror64(x, 41)
define i64 @f(i64 %a) {
  %t1 = lshr i64 %a, 14
  %t2 = shl i64 %a, 50
  %t3 = or i64 %t1, %t2
  %t4 = lshr i64 %a, 18
  %t5 = shl i64 %a, 46
  %t6 = or i64 %t4, %t5
  %t7 = xor i64 %t3, %t6
  %t8 = lshr i64 %a, 41
  %t9 = shl i64 %a, 23
  %t10 = or i64 %t8, %t9
  %t11 = xor i64 %t7, %t10
  ret i64 %t11
}
