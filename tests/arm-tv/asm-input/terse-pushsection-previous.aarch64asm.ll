; TEST-ARGS: -terse
; .pushsection makes the section it leaves the one that .previous returns
; to, so the .previous here goes back to .text and the add must be printed.
; -terse used to send it back to .debug_abbrev instead, and hide the add
; CHECK: add	w0, w0, #1
; CHECK: ret
; CHECK-NOT: .byte
; CHECK: Transformation seems to be correct!

define i32 @f(i32 %x) {
  %r = add i32 %x, 1
  ret i32 %r
}
