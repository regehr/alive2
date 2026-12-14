; sshl shifts by the signed low byte of the second operand: left when it is
; positive and arithmetic right when it is negative, giving zero or all sign
; bits once the shift reaches the element width
define <1 x i64> @f(<1 x i64> %va, <1 x i64> %vb) {
  %a = extractelement <1 x i64> %va, i64 0
  %b = extractelement <1 x i64> %vb, i64 0
  %b8 = trunc i64 %b to i8
  %s = sext i8 %b8 to i64
  %neg = icmp slt i64 %s, 0
  %big = icmp sge i64 %s, 64
  %shl = shl i64 %a, %s
  %left = select i1 %big, i64 0, i64 %shl
  %ns = sub i64 0, %s
  %nbig = icmp sge i64 %ns, 64
  %ns2 = select i1 %nbig, i64 63, i64 %ns
  %right = ashr i64 %a, %ns2
  %x = select i1 %neg, i64 %right, i64 %left
  %r = insertelement <1 x i64> poison, i64 %x, i64 0
  ret <1 x i64> %r
}
