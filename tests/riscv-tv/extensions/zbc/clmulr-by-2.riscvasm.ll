; CHECK: 1 correct transformations
;
; bits 126:63 of a carry-less multiply by 2 are the top two bits of a
define i64 @f(i64 %a) {
  %r = lshr i64 %a, 62
  ret i64 %r
}
