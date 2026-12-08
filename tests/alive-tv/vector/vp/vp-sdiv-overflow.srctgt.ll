; INT_MIN / -1 in an enabled lane is UB

define <2 x i8> @src(<2 x i8> %a) {
  %r = call <2 x i8> @llvm.vp.sdiv.v2i8(<2 x i8> <i8 -128, i8 -128>, <2 x i8> <i8 1, i8 -1>, <2 x i1> <i1 true, i1 true>, i32 2)
  ret <2 x i8> %r
}

define <2 x i8> @tgt(<2 x i8> %a) {
  %r = call <2 x i8> @llvm.vp.sdiv.v2i8(<2 x i8> <i8 -128, i8 -128>, <2 x i8> <i8 1, i8 -1>, <2 x i1> <i1 true, i1 true>, i32 1)
  ret <2 x i8> %r
}
