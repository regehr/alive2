; sabal adds the widened absolute difference to the accumulator
define <8 x i16> @f(<8 x i16> %acc, <8 x i8> %a, <8 x i8> %b) {
  %x = sext <8 x i8> %a to <8 x i16>
  %y = sext <8 x i8> %b to <8 x i16>
  %d = sub <8 x i16> %x, %y
  %m = call <8 x i16> @llvm.abs.v8i16(<8 x i16> %d, i1 false)
  %r = add <8 x i16> %acc, %m
  ret <8 x i16> %r
}
