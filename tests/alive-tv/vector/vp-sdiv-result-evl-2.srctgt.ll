; lanes below evl are not poison

define <2 x i8> @src() {
  %r = call <2 x i8> @llvm.vp.sdiv.v2i8(<2 x i8> splat (i8 -8), <2 x i8> splat (i8 2), <2 x i1> splat (i1 true), i32 2)
  ret <2 x i8> %r
}

define <2 x i8> @tgt() {
  ret <2 x i8> <i8 -4, i8 poison>
}

; ERROR: Target is more poisonous than source
