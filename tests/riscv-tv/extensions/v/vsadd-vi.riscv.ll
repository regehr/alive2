define <vscale x 4 x i32> @test(<vscale x 4 x i32> %a) {
  %r = call <vscale x 4 x i32> @llvm.sadd.sat.nxv4i32(<vscale x 4 x i32> %a, <vscale x 4 x i32> splat (i32 -7))
  ret <vscale x 4 x i32> %r
}
