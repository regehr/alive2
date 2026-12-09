; CHECK: 1 correct transformations

; the first mask argument goes in v0 and the next in v8, so the data
; argument skips to v10-v11; a mask result comes back in v0
declare <vscale x 4 x i1> @g(<vscale x 4 x i1>, <vscale x 4 x i1>, <vscale x 2 x i64>)
define <vscale x 4 x i1> @f(<vscale x 4 x i1> %m, <vscale x 4 x i1> %n, <vscale x 2 x i64> %d) {
  %r = call <vscale x 4 x i1> @g(<vscale x 4 x i1> %n, <vscale x 4 x i1> %m, <vscale x 2 x i64> %d)
  %x = xor <vscale x 4 x i1> %r, %m
  ret <vscale x 4 x i1> %x
}
