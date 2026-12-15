define <16 x i8> @f(<16 x i8> %lo, <8 x i16> %a) {
  %c = call <8 x i16> @llvm.smax.v8i16(<8 x i16> %a, <8 x i16> zeroinitializer)
  %d = call <8 x i16> @llvm.smin.v8i16(<8 x i16> %c, <8 x i16> splat (i16 255))
  %t = trunc <8 x i16> %d to <8 x i8>
  %w = shufflevector <8 x i8> %t, <8 x i8> poison, <16 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 poison, i32 poison, i32 poison, i32 poison, i32 poison, i32 poison, i32 poison, i32 poison>
  %r = shufflevector <16 x i8> %lo, <16 x i8> %w, <16 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 16, i32 17, i32 18, i32 19, i32 20, i32 21, i32 22, i32 23>
  ret <16 x i8> %r
}
