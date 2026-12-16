; CHECK: 1 correct transformations
;
; aes64ks2: w0 = rs1[63:32] ^ rs2[31:0], w1 = w0 ^ rs2[63:32], rd = w1:w0
define i64 @f(i64 %a, i64 %b) {
  %t1 = lshr i64 %a, 32
  %t2 = and i64 %b, 4294967295
  %t3 = xor i64 %t1, %t2
  %t4 = lshr i64 %b, 32
  %t5 = xor i64 %t3, %t4
  %t6 = shl i64 %t5, 32
  %t7 = or i64 %t6, %t3
  ret i64 %t7
}
