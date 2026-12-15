; CHECK: 1 incorrect transformations
; claims the first operand's qNaN comes through
define i64 @f() {
  ret i64 9205357644783550465
}
