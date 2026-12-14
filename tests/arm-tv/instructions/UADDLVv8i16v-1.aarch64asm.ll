; uaddlv sums the zero-extended elements into a value of twice the width;
; the high bytes of the elements are cleared first to keep the solver fast
define i32 @f(<8 x i16> %a0) {
  %a = and <8 x i16> %a0, splat (i16 255)
  %x = zext <8 x i16> %a to <8 x i32>
  %e0 = extractelement <8 x i32> %x, i64 0
  %e1 = extractelement <8 x i32> %x, i64 1
  %e2 = extractelement <8 x i32> %x, i64 2
  %e3 = extractelement <8 x i32> %x, i64 3
  %e4 = extractelement <8 x i32> %x, i64 4
  %e5 = extractelement <8 x i32> %x, i64 5
  %e6 = extractelement <8 x i32> %x, i64 6
  %e7 = extractelement <8 x i32> %x, i64 7
  %s0 = add i32 %e0, %e1
  %s1 = add i32 %s0, %e2
  %s2 = add i32 %s1, %e3
  %s3 = add i32 %s2, %e4
  %s4 = add i32 %s3, %e5
  %s5 = add i32 %s4, %e6
  %s6 = add i32 %s5, %e7
  ret i32 %s6
}
