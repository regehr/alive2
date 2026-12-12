; CHECK: ERROR: a numeric PC-relative operand is not supported, use a label instead: b #0x8
; CHECK-NOT: Transformation seems to be correct!

; The lifter only knows branch targets by label; a number is an offset
; from an address it does not have.
define i64 @f() {
  ret i64 1
}
