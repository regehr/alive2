; CHECK: 1 correct transformations
;
; sha256sum1: ror32(x, 6) ^ ror32(x, 11) ^ ror32(x, 25), on the low word, sign-extended
define i64 @f(i64 %a) {
  %t1 = trunc i64 %a to i32
  %t2 = lshr i32 %t1, 6
  %t3 = shl i32 %t1, 26
  %t4 = or i32 %t2, %t3
  %t5 = lshr i32 %t1, 11
  %t6 = shl i32 %t1, 21
  %t7 = or i32 %t5, %t6
  %t8 = xor i32 %t4, %t7
  %t9 = lshr i32 %t1, 25
  %t10 = shl i32 %t1, 7
  %t11 = or i32 %t9, %t10
  %t12 = xor i32 %t8, %t11
  %t13 = sext i32 %t12 to i64
  ret i64 %t13
}
