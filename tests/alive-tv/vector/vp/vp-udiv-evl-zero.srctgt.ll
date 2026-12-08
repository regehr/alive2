; division by zero in lanes at or above %evl is not UB

define <4 x i32> @src(<4 x i32> %a, <4 x i32> %b) {
  ret <4 x i32> poison
}

define <4 x i32> @tgt(<4 x i32> %a, <4 x i32> %b) {
  %r = call <4 x i32> @llvm.vp.udiv.v4i32(<4 x i32> %a, <4 x i32> zeroinitializer, <4 x i1> splat (i1 true), i32 0)
  ret <4 x i32> %r
}
