; llc rejects this, so the target is given as assembly
; ERROR: inline asm: operand 0 has a type that can't go in its kind of register
define void @f(i64 %a) {
  call void asm sideeffect "", "^vr"(i64 %a)
  ret void
}
