; ERROR: inline asm: indirect register operands are not supported
define void @f(ptr %p) {
  call void asm sideeffect "", "=*r"(ptr elementtype(i64) %p)
  ret void
}
