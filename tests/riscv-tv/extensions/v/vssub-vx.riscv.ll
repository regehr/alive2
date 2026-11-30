define <vscale x 4 x i32> @test(<vscale x 4 x i32> %a, i32 %b) {
  %h = insertelement <vscale x 4 x i32> poison, i32 %b, i64 0
  %s = shufflevector <vscale x 4 x i32> %h, <vscale x 4 x i32> poison, <vscale x 4 x i32> zeroinitializer
  %r = call <vscale x 4 x i32> @llvm.ssub.sat.nxv4i32(<vscale x 4 x i32> %a, <vscale x 4 x i32> %s)
  ret <vscale x 4 x i32> %r
}
