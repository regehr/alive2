; CHECK: 1 correct transformations
;
; packw sign-extends its 32-bit result to 64 bits
define i64 @f(i64 %a, i64 %b) {
  %a16 = trunc i64 %a to i16
  %b16 = trunc i64 %b to i16
  %aw = zext i16 %a16 to i32
  %bw = zext i16 %b16 to i32
  %hi = shl i32 %bw, 16
  %v = or i32 %hi, %aw
  %r = sext i32 %v to i64
  ret i64 %r
}
