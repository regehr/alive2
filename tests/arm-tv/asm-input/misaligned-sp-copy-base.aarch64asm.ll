; CHECK: 1 correct transformations
; SP is misaligned, but the accesses use a copy of it in x8, and the
; alignment check applies only when the base register is SP

define i64 @f(i64 %x) {
  ret i64 %x
}
