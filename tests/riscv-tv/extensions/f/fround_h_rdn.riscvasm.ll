; Zfa fround.h with a static rounding mode: rdn is floor. A NaN input gives
; the canonical NaN (0x7e00); bits are compared so the payload is visible
define i64 @fround_h_rdn(half noundef %a) {
  %r = call half @llvm.floor.f16(half %a)
  %nan = fcmp uno half %a, %a
  %bits = bitcast half %r to i16
  %out = select i1 %nan, i16 32256, i16 %bits
  %result = sext i16 %out to i64
  ret i64 %result
}
