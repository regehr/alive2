; count leading sign bits: leading zeros of the value with its sign
; folded away, minus one for the sign bit itself
define i64 @f(i64 %a) {
  %neg = icmp slt i64 %a, 0
  %not = xor i64 %a, -1
  %pos = select i1 %neg, i64 %not, i64 %a
  %lz = call i64 @llvm.ctlz.i64(i64 %pos, i1 false)
  %r = sub i64 %lz, 1
  ret i64 %r
}
