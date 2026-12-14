; CHECK: 1 correct transformations
;
; packh ignores every bit of its inputs above bit 7, and zero-extends
define i64 @f(i64 %a, i64 %b) {
  %b8 = trunc i64 %b to i8
  %a8 = trunc i64 %a to i8
  %bw = zext i8 %b8 to i16
  %aw = zext i8 %a8 to i16
  %hi = shl i16 %bw, 8
  %v = or i16 %hi, %aw
  %r = zext i16 %v to i64
  ret i64 %r
}
