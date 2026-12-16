; CHECK: 1 correct transformations
;
; cm.mvsa01 copies a0 and a1 into two s registers; cm.mva01s copies them
; back, swapped
define i64 @f(i64 %a, i64 %b) {
  %r = sub i64 %b, %a
  ret i64 %r
}
