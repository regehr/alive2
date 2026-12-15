; Zfa fleq.h: as fle.h, false for any NaN input; it differs only in
; the invalid flag for a quiet NaN, which isn't modeled
define i64 @fleq_h(half noundef %a, half noundef %b) {
  %c = fcmp ole half %a, %b
  %r = zext i1 %c to i64
  ret i64 %r
}
