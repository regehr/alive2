; CHECK: 1 correct
;
; data in another section doesn't interrupt the code around it

define i64 @f(i64 %a) {
  %r = add i64 %a, 1
  ret i64 %r
}
