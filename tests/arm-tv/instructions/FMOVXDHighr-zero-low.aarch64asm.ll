; CHECK: 1 incorrect transformations
; the source zeroes the bottom lane, but fmov into Vd.d[1] keeps it

define <2 x i64> @f(<2 x i64> %v, i64 %x) {
  %r = insertelement <2 x i64> zeroinitializer, i64 %x, i32 1
  ret <2 x i64> %r
}
