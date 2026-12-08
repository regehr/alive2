; %evl > W: the result is poison

define <4 x i32> @src(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m) {
  %r = call <4 x i32> @llvm.vp.srem.v4i32(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m, i32 5)
  ret <4 x i32> %r
}

define <4 x i32> @tgt(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m) {
  ret <4 x i32> poison
}
