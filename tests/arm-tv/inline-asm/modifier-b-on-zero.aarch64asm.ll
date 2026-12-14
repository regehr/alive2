; ERROR: inline asm: unsupported operand modifier 'b'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "mov x0, ${0:b}", "z"(i64 0)
  ret void
}
