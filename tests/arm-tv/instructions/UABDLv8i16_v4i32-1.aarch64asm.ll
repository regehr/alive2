; uabdl2 computes the absolute difference, widened, of the upper halves of the sources
define <4 x i32> @f(<8 x i16> %a, <8 x i16> %b) {
  %ah = shufflevector <8 x i16> %a, <8 x i16> poison, <4 x i32> <i32 4, i32 5, i32 6, i32 7>
  %bh = shufflevector <8 x i16> %b, <8 x i16> poison, <4 x i32> <i32 4, i32 5, i32 6, i32 7>
  %x = zext <4 x i16> %ah to <4 x i32>
  %y = zext <4 x i16> %bh to <4 x i32>
  %d = sub <4 x i32> %x, %y
  %m = call <4 x i32> @llvm.abs.v4i32(<4 x i32> %d, i1 false)
  %r = add <4 x i32> %m, zeroinitializer
  ret <4 x i32> %r
}
