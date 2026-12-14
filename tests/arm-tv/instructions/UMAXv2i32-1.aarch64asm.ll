; elementwise umax
define <2 x i32> @f(<2 x i32> %a, <2 x i32> %b) {
  %r = call <2 x i32> @llvm.umax.v2i32(<2 x i32> %a, <2 x i32> %b)
  ret <2 x i32> %r
}
