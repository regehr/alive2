; uadd.sat with an immediate of -3, which vsaddu.vi sign-extends
define <vscale x 4 x i32> @test(<vscale x 4 x i32> %a) {
  %r = call <vscale x 4 x i32> @llvm.uadd.sat.nxv4i32(<vscale x 4 x i32> %a, <vscale x 4 x i32> splat (i32 -3))
  ret <vscale x 4 x i32> %r
}
