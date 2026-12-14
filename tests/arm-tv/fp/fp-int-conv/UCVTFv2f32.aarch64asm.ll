; CHECK: 1 correct transformations
define <2 x float> @f(<2 x i32> %x) {
  %r = uitofp <2 x i32> %x to <2 x float>
  ret <2 x float> %r
}
