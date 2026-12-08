; with pivot == W, vp.merge is select

define <4 x float> @src(<4 x i1> %c, <4 x float> %t, <4 x float> %f) {
  %r = call <4 x float> @llvm.vp.merge.v4f32(<4 x i1> %c, <4 x float> %t, <4 x float> %f, i32 4)
  ret <4 x float> %r
}

define <4 x float> @tgt(<4 x i1> %c, <4 x float> %t, <4 x float> %f) {
  %r = select <4 x i1> %c, <4 x float> %t, <4 x float> %f
  ret <4 x float> %r
}
