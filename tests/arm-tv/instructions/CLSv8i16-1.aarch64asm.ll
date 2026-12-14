; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <8 x i16> @f(<8 x i16> %a) {
  %neg = icmp slt <8 x i16> %a, zeroinitializer
  %not = xor <8 x i16> %a, splat (i16 -1)
  %pos = select <8 x i1> %neg, <8 x i16> %not, <8 x i16> %a
  %lz = call <8 x i16> @llvm.ctlz.v8i16(<8 x i16> %pos, i1 false)
  %r = sub <8 x i16> %lz, splat (i16 1)
  ret <8 x i16> %r
}
