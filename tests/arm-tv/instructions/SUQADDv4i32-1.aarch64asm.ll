define <4 x i32> @f(<4 x i32> %d, <4 x i32> %n) {
  %x = sext <4 x i32> %d to <4 x i34>
  %y = zext <4 x i32> %n to <4 x i34>
  %s = add <4 x i34> %x, %y
  %c = call <4 x i34> @llvm.smin.v4i34(<4 x i34> %s, <4 x i34> splat (i34 2147483647))
  %r = trunc <4 x i34> %c to <4 x i32>
  ret <4 x i32> %r
}
