; SQXTN s0, d1: saturate element 0 of v1, zero the rest of v0
define <4 x i32> @f(<2 x i64> %unused, <2 x i64> %x) {
  %e = extractelement <2 x i64> %x, i64 0
  %a = call i64 @llvm.smin.i64(i64 %e, i64 2147483647)
  %m = call i64 @llvm.smax.i64(i64 %a, i64 -2147483648)
  %t = trunc i64 %m to i32
  %r = insertelement <4 x i32> zeroinitializer, i32 %t, i64 0
  ret <4 x i32> %r
}
