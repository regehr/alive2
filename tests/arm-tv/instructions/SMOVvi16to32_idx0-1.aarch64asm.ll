; smov sign-extends the element into a 32-bit register
define i32 @f(<8 x i16> %a) {
  %e = extractelement <8 x i16> %a, i64 0
  %r = sext i16 %e to i32
  ret i32 %r
}
