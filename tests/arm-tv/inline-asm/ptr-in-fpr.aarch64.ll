; ERROR: inline asm: operand 0 has a type that can't go in its kind of register
define void @f(ptr %a) {
  call void asm sideeffect "", "w"(ptr %a)
  ret void
}
