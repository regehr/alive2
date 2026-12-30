declare <vscale x 1 x i1> @llvm.is.fpclass.nxv1f32(<vscale x 1 x float>, i32)
define <vscale x 1 x i1> @test(<vscale x 1 x float> %x) {
  %r = call <vscale x 1 x i1> @llvm.is.fpclass.nxv1f32(<vscale x 1 x float> %x, i32 516)
  ret <vscale x 1 x i1> %r
}
