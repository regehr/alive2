; CHECK: 1 correct transformations

declare <vscale x 8 x i8> @g(<vscale x 8 x i8>, <vscale x 8 x i8>)
define <vscale x 8 x i8> @f(<vscale x 8 x i8> %a, <vscale x 8 x i8> %b) {
  %r = tail call <vscale x 8 x i8> @g(<vscale x 8 x i8> %b, <vscale x 8 x i8> %a)
  ret <vscale x 8 x i8> %r
}
