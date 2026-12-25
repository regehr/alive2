; the mask must be frozen, otherwise the divisor may become poison
; https://github.com/llvm/llvm-project/pull/240755

define <2 x i8> @src(<2 x i8> %a, <2 x i1> %m) {
  %r = call <2 x i8> @llvm.vp.udiv.v2i8(<2 x i8> %a, <2 x i8> splat (i8 3), <2 x i1> %m, i32 2)
  ret <2 x i8> %r
}

define <2 x i8> @tgt(<2 x i8> %a, <2 x i1> %m) {
  %safe = select <2 x i1> %m, <2 x i8> splat (i8 3), <2 x i8> splat (i8 1)
  %r = udiv <2 x i8> %a, %safe
  ret <2 x i8> %r
}

; ERROR: Source is more defined than target
