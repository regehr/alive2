; uabdl computes the absolute difference, widened
define <4 x i32> @f(<4 x i16> %a, <4 x i16> %b) {
  %x = zext <4 x i16> %a to <4 x i32>
  %y = zext <4 x i16> %b to <4 x i32>
  %d = sub <4 x i32> %x, %y
  %m = call <4 x i32> @llvm.abs.v4i32(<4 x i32> %d, i1 false)
  %r = add <4 x i32> %m, zeroinitializer
  ret <4 x i32> %r
}
