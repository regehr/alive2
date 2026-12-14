; CHECK: 1 incorrect transformations
;
; clmulh returns bits 127:64, not bits 126:63 (that is clmulr)
define i64 @f(i64 %a) {
  %r = lshr i64 %a, 62
  ret i64 %r
}
