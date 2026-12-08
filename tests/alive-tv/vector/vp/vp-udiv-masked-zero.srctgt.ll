; division by zero in disabled lanes is not UB

define <4 x i32> @src(<4 x i32> %a) {
  ret <4 x i32> poison
}

define <4 x i32> @tgt(<4 x i32> %a) {
  %r = call <4 x i32> @llvm.vp.udiv.v4i32(<4 x i32> %a, <4 x i32> zeroinitializer, <4 x i1> zeroinitializer, i32 4)
  ret <4 x i32> %r
}
