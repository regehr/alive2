; sabal2 adds the widened absolute difference to the accumulator, of the upper halves of the sources
define <8 x i16> @f(<8 x i16> %acc, <16 x i8> %a, <16 x i8> %b) {
  %ah = shufflevector <16 x i8> %a, <16 x i8> poison, <8 x i32> <i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  %bh = shufflevector <16 x i8> %b, <16 x i8> poison, <8 x i32> <i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  %x = sext <8 x i8> %ah to <8 x i16>
  %y = sext <8 x i8> %bh to <8 x i16>
  %d = sub <8 x i16> %x, %y
  %m = call <8 x i16> @llvm.abs.v8i16(<8 x i16> %d, i1 false)
  %r = add <8 x i16> %acc, %m
  ret <8 x i16> %r
}
