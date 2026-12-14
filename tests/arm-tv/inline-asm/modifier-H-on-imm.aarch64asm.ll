; ERROR: inline asm: unsupported operand modifier 'H'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "mov x0, ${0:H}", "i"(i64 5)
  ret void
}
