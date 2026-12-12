; CHECK: ERROR: a numeric PC-relative operand is not supported, use a label instead: j 0x4
; CHECK-NOT: Transformation seems to be correct!

; "j 4" jumps to the next instruction, so the assembly returns 0. The
; lifter used to read the 4 as an index into its block list and lift a
; jump to .L4, so this wrong source validated.
define i64 @f() {
  ret i64 4
}
