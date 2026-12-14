; sli shifts the source left and inserts it, keeping the low bits of the
; destination that the shift vacates
define <1 x i64> @f(<1 x i64> %d, <1 x i64> %a) {
  %s = shl <1 x i64> %a, splat (i64 12)
  %k = and <1 x i64> %d, splat (i64 4095)
  %r = or <1 x i64> %s, %k
  ret <1 x i64> %r
}
