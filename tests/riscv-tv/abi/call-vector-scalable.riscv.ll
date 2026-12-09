; CHECK: 1 correct transformations

; scalable vector arguments go in v8 and v9, here swapped on the way to
; @g, and the result comes back in v8
declare <vscale x 2 x i32> @g(<vscale x 2 x i32>, <vscale x 2 x i32>)
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> @g(<vscale x 2 x i32> %b, <vscale x 2 x i32> %a)
  %s = add <vscale x 2 x i32> %r, %a
  ret <vscale x 2 x i32> %s
}
