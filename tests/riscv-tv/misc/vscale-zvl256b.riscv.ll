; the vscales to check start at the smallest one that the subtarget supports
; CHECK: vscale = 4: correct
; CHECK: vscale = 8: correct
; CHECK: vscale = 16: correct
; CHECK: 1 correct transformations
; CHECK-NOT: vscale = 2:
define <vscale x 2 x i32> @test(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) "target-features"="+zvl256b" {
  %r = add <vscale x 2 x i32> %a, %b
  ret <vscale x 2 x i32> %r
}
