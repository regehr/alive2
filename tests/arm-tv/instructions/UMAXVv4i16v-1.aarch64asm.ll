; umaxv returns the largest element, as an unsigned value
define i16 @f(<4 x i16> %a) {
  %r = call i16 @llvm.vector.reduce.umax.v4i16(<4 x i16> %a)
  ret i16 %r
}
