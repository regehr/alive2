; with a0-a7 taken, both halves of the i128 go on the stack
define i128 @f(i64 %a0, i64 %a1, i64 %a2, i64 %a3, i64 %a4, i64 %a5, i64 %a6, i64 %a7, i128 %x) {
  ret i128 %x
}
