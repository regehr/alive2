; Zfa fltq.h: as flt.h, false for any NaN input; it differs only in
; the invalid flag for a quiet NaN, which isn't modeled
define i64 @fltq_h(half noundef %a, half noundef %b) {
  %c = fcmp olt half %a, %b
  %r = zext i1 %c to i64
  ret i64 %r
}
