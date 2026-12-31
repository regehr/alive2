; by default, the 3 smallest vscales that RVA23U64 supports are checked
; CHECK: vscale = 2: correct
; CHECK: vscale = 4: correct
; CHECK: vscale = 8: correct
; CHECK: 1 correct transformations
; CHECK-NOT: vscale = 1:
; CHECK-NOT: vscale = 16:
define <vscale x 2 x i32> @test(<vscale x 2 x i32> %a, <vscale x 2 x i32> %b) {
  %r = add <vscale x 2 x i32> %a, %b
  ret <vscale x 2 x i32> %r
}
