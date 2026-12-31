; TEST-ARGS: --single-vscale=2
; vmfeq.vf compares each element of vs2 with the scalar: equal
define <vscale x 1 x i1> @test(<vscale x 1 x float> %x, float %f) {
  %fi = insertelement <vscale x 1 x float> poison, float %f, i64 0
  %fs = shufflevector <vscale x 1 x float> %fi, <vscale x 1 x float> poison, <vscale x 1 x i32> zeroinitializer
  %r = fcmp oeq <vscale x 1 x float> %x, %fs
  ret <vscale x 1 x i1> %r
}
