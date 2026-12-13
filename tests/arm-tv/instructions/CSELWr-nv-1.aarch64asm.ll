; NV behaves exactly like AL: it selects the first operand
define i32 @f(i32 %unused, i32 %a, i32 %b) {
  ret i32 %a
}
