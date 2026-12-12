; the accumulator is a 128-bit register even though the sources are
; 64-bit; this used to trip an assertion when the lifter read it at the
; sources' width
define <8 x i16> @f(<8 x i16> %acc, <8 x i8> %a, <8 x i8> %b) {
  %ea = zext <8 x i8> %a to <8 x i16>
  %eb = zext <8 x i8> %b to <8 x i16>
  %d = sub <8 x i16> %ea, %eb
  %abs = call <8 x i16> @llvm.abs.v8i16(<8 x i16> %d, i1 false)
  %r = add <8 x i16> %acc, %abs
  ret <8 x i16> %r
}

declare <8 x i16> @llvm.abs.v8i16(<8 x i16>, i1 immarg)
