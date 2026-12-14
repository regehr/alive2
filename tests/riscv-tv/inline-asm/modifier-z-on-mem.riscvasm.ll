; ERROR: inline asm: unsupported operand modifier 'z'
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "ld a0, ${0:z}", "*m"(ptr elementtype(i64) %p)
  ret void
}
