define i16 @f(<4 x i16> %a) {
  %r = call i16 @llvm.vector.reduce.smin.v4i16(<4 x i16> %a)
  ret i16 %r
}
