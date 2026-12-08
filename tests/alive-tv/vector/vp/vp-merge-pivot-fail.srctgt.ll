define <4 x i32> @src(<4 x i1> %c, <4 x i32> %t, <4 x i32> %f) {
  %r = call <4 x i32> @llvm.vp.merge.v4i32(<4 x i1> %c, <4 x i32> %t, <4 x i32> %f, i32 3)
  ret <4 x i32> %r
}

define <4 x i32> @tgt(<4 x i1> %c, <4 x i32> %t, <4 x i32> %f) {
  %r = select <4 x i1> %c, <4 x i32> %t, <4 x i32> %f
  ret <4 x i32> %r
}

; ERROR: Target is more poisonous than source
