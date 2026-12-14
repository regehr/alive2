; SQXTN h0, s1: saturate element 0 of v1, zero the rest of v0
define <8 x i16> @f(<4 x i32> %unused, <4 x i32> %x) {
  %e = extractelement <4 x i32> %x, i64 0
  %a = call i32 @llvm.smin.i32(i32 %e, i32 32767)
  %m = call i32 @llvm.smax.i32(i32 %a, i32 -32768)
  %t = trunc i32 %m to i16
  %r = insertelement <8 x i16> zeroinitializer, i16 %t, i64 0
  ret <8 x i16> %r
}
