; Zfa froundnx.h: like fround.h (here with the dynamic mode, assumed RNE),
; differing only in the inexact flag, which isn't modeled
define i64 @froundnx_h(half noundef %a) {
  %r = call half @llvm.rint.f16(half %a)
  %nan = fcmp uno half %a, %a
  %bits = bitcast half %r to i16
  %out = select i1 %nan, i16 32256, i16 %bits
  %result = sext i16 %out to i64
  ret i64 %result
}
