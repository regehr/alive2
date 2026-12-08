; dropping the predicate introduces UB on disabled lanes

define <4 x i32> @src(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m) {
  %r = call <4 x i32> @llvm.vp.udiv.v4i32(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m, i32 4)
  ret <4 x i32> %r
}

define <4 x i32> @tgt(<4 x i32> %a, <4 x i32> %b, <4 x i1> %m) {
  %r = udiv <4 x i32> %a, %b
  ret <4 x i32> %r
}

; ERROR: Source is more defined than target
