; ERROR: inline asm: operand 0 has a type that can't go in its kind of register
define i64 @f(ptr %p) {
  %v = insertelement <2 x ptr> poison, ptr %p, i64 0
  call void asm sideeffect "", "w"(<2 x ptr> %v)
  ret i64 0
}
