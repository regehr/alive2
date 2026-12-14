; UQXTN s0, d1: saturate element 0 of v1, zero the rest of v0
define <4 x i32> @f(<2 x i64> %unused, <2 x i64> %x) {
  %e = extractelement <2 x i64> %x, i64 0
  %m = call i64 @llvm.umin.i64(i64 %e, i64 4294967295)
  %t = trunc i64 %m to i32
  %r = insertelement <4 x i32> zeroinitializer, i32 %t, i64 0
  ret <4 x i32> %r
}
