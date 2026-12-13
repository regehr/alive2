; ERROR: inline asm: operands in sp or the zero register are not supported
define void @f(i64 %a) {
  call void asm sideeffect "", "{sp}"(i64 %a)
  ret void
}
