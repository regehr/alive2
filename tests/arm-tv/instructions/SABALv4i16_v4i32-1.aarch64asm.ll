; sabal adds the widened absolute difference to the accumulator
define <4 x i32> @f(<4 x i32> %acc, <4 x i16> %a, <4 x i16> %b) {
  %x = sext <4 x i16> %a to <4 x i32>
  %y = sext <4 x i16> %b to <4 x i32>
  %d = sub <4 x i32> %x, %y
  %m = call <4 x i32> @llvm.abs.v4i32(<4 x i32> %d, i1 false)
  %r = add <4 x i32> %acc, %m
  ret <4 x i32> %r
}
