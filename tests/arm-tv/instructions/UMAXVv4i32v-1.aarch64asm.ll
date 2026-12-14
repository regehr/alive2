; umaxv returns the largest element, as an unsigned value
define i32 @f(<4 x i32> %a) {
  %r = call i32 @llvm.vector.reduce.umax.v4i32(<4 x i32> %a)
  ret i32 %r
}
