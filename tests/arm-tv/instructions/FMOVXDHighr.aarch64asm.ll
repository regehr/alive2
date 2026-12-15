; fmov into Vd.d[1] keeps the bottom 64 bits of Vd

define <2 x i64> @f(<2 x i64> %v, i64 %x) {
  %r = insertelement <2 x i64> %v, i64 %x, i32 1
  ret <2 x i64> %r
}
