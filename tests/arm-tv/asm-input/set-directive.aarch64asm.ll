; .set doesn't emit anything
; CHECK: 1 correct transformations
define i64 @f(i64 %a) { ret i64 %a }
