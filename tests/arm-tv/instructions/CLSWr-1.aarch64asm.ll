; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define i32 @f(i32 %a) {
  %neg = icmp slt i32 %a, 0
  %not = xor i32 %a, -1
  %pos = select i1 %neg, i32 %not, i32 %a
  %lz = call i32 @llvm.ctlz.i32(i32 %pos, i1 false)
  %r = sub i32 %lz, 1
  ret i32 %r
}
