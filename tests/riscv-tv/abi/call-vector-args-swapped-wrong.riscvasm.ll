; CHECK: 1 incorrect transformations

; the caller passes %a and %b to @g in their incoming registers, v8 and
; v9, without swapping them
declare <vscale x 2 x i32> @g(<vscale x 2 x i32>, <vscale x 2 x i32>)
define <vscale x 2 x i32> @f(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = call <vscale x 2 x i32> @g(<vscale x 2 x i32> %b, <vscale x 2 x i32> %a)
  %s = add <vscale x 2 x i32> %r, %a
  ret <vscale x 2 x i32> %s
}
