; CHECK: 1 correct transformations
; TEST-ARGS: -smt-to=60000
define <4 x float> @f(<4 x i32> %x) {
  %c = sitofp <4 x i32> %x to <4 x float>
  %r = fmul <4 x float> %c, splat (float 0x3EF0000000000000)
  ret <4 x float> %r
}
