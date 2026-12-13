; ERROR: inline asm: memory operand 0 is not indirect
define void @f(i64 %a) {
  call void asm sideeffect "", "m"(i64 %a)
  ret void
}
