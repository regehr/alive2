; division by zero is not UB in a masked-off lane (0) or at/above %evl (1)

define <2 x i8> @src(<2 x i8> %a) {
  ret <2 x i8> poison
}

define <2 x i8> @tgt(<2 x i8> %a) {
  %r = call <2 x i8> @llvm.vp.udiv.v2i8(<2 x i8> %a, <2 x i8> zeroinitializer, <2 x i1> <i1 false, i1 true>, i32 1)
  ret <2 x i8> %r
}
