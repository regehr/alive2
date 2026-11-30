; CHECK: 1 incorrect transformations
; a signed saturating add implemented with the unsigned vsaddu
define <vscale x 4 x i32> @test(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b) {
  %r = call <vscale x 4 x i32> @llvm.sadd.sat.nxv4i32(<vscale x 4 x i32> %a, <vscale x 4 x i32> %b)
  ret <vscale x 4 x i32> %r
}
