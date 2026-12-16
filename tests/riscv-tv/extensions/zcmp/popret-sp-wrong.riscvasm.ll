; CHECK: 1 incorrect transformations
;
; the pop releases 16 fewer bytes than the push allocated, so sp is not
; restored at the return
define i64 @f(i64 %a) {
  ret i64 %a
}
