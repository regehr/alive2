; ERROR: inline asm: unsupported operand modifier 'N'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "li a0, ${0:N}", "i"(i64 5)
  ret void
}
