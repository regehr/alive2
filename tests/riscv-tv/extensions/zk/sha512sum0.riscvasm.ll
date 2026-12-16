; CHECK: 1 correct transformations
;
; sha512sum0: ror64(x, 28) ^ ror64(x, 34) ^ ror64(x, 39)
define i64 @f(i64 %a) {
  %t1 = lshr i64 %a, 28
  %t2 = shl i64 %a, 36
  %t3 = or i64 %t1, %t2
  %t4 = lshr i64 %a, 34
  %t5 = shl i64 %a, 30
  %t6 = or i64 %t4, %t5
  %t7 = xor i64 %t3, %t6
  %t8 = lshr i64 %a, 39
  %t9 = shl i64 %a, 25
  %t10 = or i64 %t8, %t9
  %t11 = xor i64 %t7, %t10
  ret i64 %t11
}
