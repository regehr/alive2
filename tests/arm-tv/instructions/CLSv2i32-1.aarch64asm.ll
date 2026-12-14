; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define <2 x i32> @f(<2 x i32> %a) {
  %neg = icmp slt <2 x i32> %a, zeroinitializer
  %not = xor <2 x i32> %a, splat (i32 -1)
  %pos = select <2 x i1> %neg, <2 x i32> %not, <2 x i32> %a
  %lz = call <2 x i32> @llvm.ctlz.v2i32(<2 x i32> %pos, i1 false)
  %r = sub <2 x i32> %lz, splat (i32 1)
  ret <2 x i32> %r
}
