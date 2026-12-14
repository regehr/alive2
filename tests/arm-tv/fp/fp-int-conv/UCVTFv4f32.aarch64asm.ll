; CHECK: 1 correct transformations
; TEST-ARGS: -smt-to=60000
define <4 x float> @f(<4 x i32> %x) {
  %r = uitofp <4 x i32> %x to <4 x float>
  ret <4 x float> %r
}
