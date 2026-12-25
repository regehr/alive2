; the result is poison if evl is too large

define <2 x i8> @src() {
  %r = call <2 x i8> @llvm.vp.sdiv.v2i8(<2 x i8> splat (i8 -8), <2 x i8> splat (i8 2), <2 x i1> splat (i1 true), i32 3)
  ret <2 x i8> %r
}

define <2 x i8> @tgt() {
  ret <2 x i8> poison
}
