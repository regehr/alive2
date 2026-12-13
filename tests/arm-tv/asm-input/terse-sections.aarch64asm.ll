; TEST-ARGS: -terse -asm-only
; -terse hides debug sections, and shows code again after .text, .popsection
; and .previous leave one
; CHECK: add	w0, w0, #1
; CHECK: nop
; CHECK: mov	w1, w2
; CHECK: ret
; CHECK-NOT: .byte

define i32 @f(i32 %x) {
  %r = add i32 %x, 1
  ret i32 %r
}
