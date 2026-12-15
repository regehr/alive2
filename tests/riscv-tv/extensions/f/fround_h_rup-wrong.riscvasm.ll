; CHECK: 1 incorrect transformations
; rup rounds up, not down
define i64 @fround_h_rup(half noundef %a) {
  %r = call half @llvm.floor.f16(half %a)
  %nan = fcmp uno half %a, %a
  %bits = bitcast half %r to i16
  %out = select i1 %nan, i16 32256, i16 %bits
  %result = sext i16 %out to i64
  ret i64 %result
}
