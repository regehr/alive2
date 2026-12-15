; CHECK: 1 correct transformations
; only SP itself must be 16-byte aligned, not the address it is used to
; form

define i32 @f(i32 %x) {
  ret i32 %x
}
