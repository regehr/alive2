; CHECK: 1 incorrect
; the asm stores through SP while SP is only 8-byte aligned, which
; faults (CheckSPAlignment), though the function makes no call

define void @f(i64 %x) {
  ret void
}
