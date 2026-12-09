; CHECK: 1 incorrect transformations

; @g's first mask argument belongs in v0, but the caller leaves %m there
; and %n in v8, which passes them to @g in the wrong order
declare <vscale x 4 x i1> @g(<vscale x 4 x i1>, <vscale x 4 x i1>, <vscale x 2 x i64>)
define <vscale x 4 x i1> @f(<vscale x 4 x i1> %m, <vscale x 4 x i1> %n, <vscale x 2 x i64> %d) {
  %r = call <vscale x 4 x i1> @g(<vscale x 4 x i1> %n, <vscale x 4 x i1> %m, <vscale x 2 x i64> %d)
  %x = xor <vscale x 4 x i1> %r, %m
  ret <vscale x 4 x i1> %x
}
