; ERROR: inline asm: immediate operand 0 is out of range for its constraint
@g = global i64 0
define void @f(ptr %p) {
  call void asm sideeffect "add x0, x0, $0", "I"(i64 5000)
  ret void
}
