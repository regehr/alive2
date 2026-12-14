; ERROR: inline asm: unsupported operand modifier 'N'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "la a0, ${0:N}", "s"(ptr @g)
  ret void
}
