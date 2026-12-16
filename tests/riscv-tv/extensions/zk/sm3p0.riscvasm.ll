; CHECK: 1 correct transformations
;
; sm3p0: x ^ rol32(x, 9) ^ rol32(x, 17), on the low word, sign-extended
define i64 @f(i64 %a) {
  %t1 = trunc i64 %a to i32
  %t2 = lshr i32 %t1, 23
  %t3 = shl i32 %t1, 9
  %t4 = or i32 %t2, %t3
  %t5 = xor i32 %t1, %t4
  %t6 = lshr i32 %t1, 15
  %t7 = shl i32 %t1, 17
  %t8 = or i32 %t6, %t7
  %t9 = xor i32 %t5, %t8
  %t10 = sext i32 %t9 to i64
  ret i64 %t10
}
