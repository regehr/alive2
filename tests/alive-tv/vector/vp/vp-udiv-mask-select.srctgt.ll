; LangRef expansion: below %evl, vp.udiv == select %mask, (udiv), poison
; (with a safe divisor in masked-off lanes)

define <2 x i8> @src(<2 x i8> %a, <2 x i8> %b, <2 x i1> %m) {
  %r = call <2 x i8> @llvm.vp.udiv.v2i8(<2 x i8> %a, <2 x i8> %b, <2 x i1> %m, i32 2)
  ret <2 x i8> %r
}

define <2 x i8> @tgt(<2 x i8> %a, <2 x i8> %b, <2 x i1> %m) {
  %fm = freeze <2 x i1> %m
  %sb = select <2 x i1> %fm, <2 x i8> %b, <2 x i8> splat (i8 1)
  %d = udiv <2 x i8> %a, %sb
  %r = select <2 x i1> %m, <2 x i8> %d, <2 x i8> poison
  ret <2 x i8> %r
}
