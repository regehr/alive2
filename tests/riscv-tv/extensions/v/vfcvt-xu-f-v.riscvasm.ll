; vfcvt.xu.f.v rounds with frm, which is assumed to be round to nearest,
; ties to even; out-of-range inputs saturate, where the source is poison
define <2 x i32> @test(<2 x float> %x) {
  %t = call <2 x float> @llvm.roundeven.v2f32(<2 x float> %x)
  %r = fptoui <2 x float> %t to <2 x i32>
  ret <2 x i32> %r
}
