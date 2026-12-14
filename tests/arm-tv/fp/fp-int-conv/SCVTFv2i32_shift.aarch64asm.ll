; CHECK: 1 correct transformations
define <2 x float> @f(<2 x i32> %x) {
  %c = sitofp <2 x i32> %x to <2 x float>
  %r = fmul <2 x float> %c, splat (float 0x3EF0000000000000)
  ret <2 x float> %r
}
