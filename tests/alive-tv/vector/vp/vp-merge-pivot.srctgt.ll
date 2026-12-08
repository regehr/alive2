; lanes at or above the pivot come from %f, even when %c is poison there

define <4 x i32> @src(<4 x i32> %t, <4 x i32> %f) {
  %r = call <4 x i32> @llvm.vp.merge.v4i32(<4 x i1> <i1 true, i1 true, i1 poison, i1 poison>, <4 x i32> %t, <4 x i32> %f, i32 2)
  ret <4 x i32> %r
}

define <4 x i32> @tgt(<4 x i32> %t, <4 x i32> %f) {
  %r = shufflevector <4 x i32> %t, <4 x i32> %f, <4 x i32> <i32 0, i32 1, i32 6, i32 7>
  ret <4 x i32> %r
}
