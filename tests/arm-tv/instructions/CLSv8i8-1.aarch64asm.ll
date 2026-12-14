; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <8 x i8> @f(<8 x i8> %a) {
  %neg = icmp slt <8 x i8> %a, zeroinitializer
  %not = xor <8 x i8> %a, splat (i8 -1)
  %pos = select <8 x i1> %neg, <8 x i8> %not, <8 x i8> %a
  %lz = call <8 x i8> @llvm.ctlz.v8i8(<8 x i8> %pos, i1 false)
  %r = sub <8 x i8> %lz, splat (i8 1)
  ret <8 x i8> %r
}
