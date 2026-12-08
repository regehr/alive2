; the operation is performed on lanes whose mask is poison, so this is UB

define <4 x i32> @src(<4 x i32> %a) {
  %r = call <4 x i32> @llvm.vp.sdiv.v4i32(<4 x i32> %a, <4 x i32> zeroinitializer, <4 x i1> <i1 false, i1 poison, i1 false, i1 false>, i32 4)
  ret <4 x i32> %r
}

define <4 x i32> @tgt(<4 x i32> %a) {
  unreachable
}
