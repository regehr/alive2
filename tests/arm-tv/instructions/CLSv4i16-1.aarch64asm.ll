; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <4 x i16> @f(<4 x i16> %a) {
  %neg = icmp slt <4 x i16> %a, zeroinitializer
  %not = xor <4 x i16> %a, splat (i16 -1)
  %pos = select <4 x i1> %neg, <4 x i16> %not, <4 x i16> %a
  %lz = call <4 x i16> @llvm.ctlz.v4i16(<4 x i16> %pos, i1 false)
  %r = sub <4 x i16> %lz, splat (i16 1)
  ret <4 x i16> %r
}
