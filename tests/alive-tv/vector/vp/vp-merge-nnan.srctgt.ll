; fast-math flags apply to the result

define <2 x float> @src(<2 x i1> %c, <2 x float> %t) {
  %r = call nnan <2 x float> @llvm.vp.merge.v2f32(<2 x i1> %c, <2 x float> %t, <2 x float> splat (float 0x7FF8000000000000), i32 2)
  ret <2 x float> %r
}

define <2 x float> @tgt(<2 x i1> %c, <2 x float> %t) {
  ret <2 x float> %t
}
