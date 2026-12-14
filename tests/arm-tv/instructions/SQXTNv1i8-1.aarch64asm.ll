; SQXTN b0, h1: saturate element 0 of v1, zero the rest of v0
define <16 x i8> @f(<8 x i16> %unused, <8 x i16> %x) {
  %e = extractelement <8 x i16> %x, i64 0
  %a = call i16 @llvm.smin.i16(i16 %e, i16 127)
  %m = call i16 @llvm.smax.i16(i16 %a, i16 -128)
  %t = trunc i16 %m to i8
  %r = insertelement <16 x i8> zeroinitializer, i8 %t, i64 0
  ret <16 x i8> %r
}
