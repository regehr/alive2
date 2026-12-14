; CHECK: 1 correct transformations
;
; the high half of a carry-less multiply by 2 is the top bit of a
define i64 @f(i64 %a) {
  %r = lshr i64 %a, 63
  ret i64 %r
}
