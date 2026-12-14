; ERROR: inline asm: unsupported operand modifier 'w'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "ldr x0, ${0:w}", "*m"(ptr elementtype(i64) %p)
  ret void
}
