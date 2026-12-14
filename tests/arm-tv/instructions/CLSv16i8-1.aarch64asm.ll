; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <16 x i8> @f(<16 x i8> %a) {
  %neg = icmp slt <16 x i8> %a, zeroinitializer
  %not = xor <16 x i8> %a, splat (i8 -1)
  %pos = select <16 x i1> %neg, <16 x i8> %not, <16 x i8> %a
  %lz = call <16 x i8> @llvm.ctlz.v16i8(<16 x i8> %pos, i1 false)
  %r = sub <16 x i8> %lz, splat (i8 1)
  ret <16 x i8> %r
}
