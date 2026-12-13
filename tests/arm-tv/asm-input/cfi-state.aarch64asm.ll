; CFI directives that don't change how the frame is checked
; CHECK: 1 correct transformations
define i64 @f(i64 %a) { ret i64 %a }
