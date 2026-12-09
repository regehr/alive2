; CHECK: 1 correct transformations

define <vscale x 4 x float> @f(ptr %p, <vscale x 4 x float> %a) {
  %r = call <vscale x 4 x float> %p(<vscale x 4 x float> %a, i64 7)
  ret <vscale x 4 x float> %r
}
