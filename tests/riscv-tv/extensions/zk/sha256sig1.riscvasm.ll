; CHECK: 1 correct transformations
;
; sha256sig1: ror32(x, 17) ^ ror32(x, 19) ^ (x >> 10), on the low word, sign-extended
define i64 @f(i64 %a) {
  %t1 = trunc i64 %a to i32
  %t2 = lshr i32 %t1, 17
  %t3 = shl i32 %t1, 15
  %t4 = or i32 %t2, %t3
  %t5 = lshr i32 %t1, 19
  %t6 = shl i32 %t1, 13
  %t7 = or i32 %t5, %t6
  %t8 = xor i32 %t4, %t7
  %t9 = lshr i32 %t1, 10
  %t10 = xor i32 %t8, %t9
  %t11 = sext i32 %t10 to i64
  ret i64 %t11
}
