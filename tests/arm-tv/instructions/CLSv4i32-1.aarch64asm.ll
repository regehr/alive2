; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <4 x i32> @f(<4 x i32> %a) {
  %neg = icmp slt <4 x i32> %a, zeroinitializer
  %not = xor <4 x i32> %a, splat (i32 -1)
  %pos = select <4 x i1> %neg, <4 x i32> %not, <4 x i32> %a
  %lz = call <4 x i32> @llvm.ctlz.v4i32(<4 x i32> %pos, i1 false)
  %r = sub <4 x i32> %lz, splat (i32 1)
  ret <4 x i32> %r
}
