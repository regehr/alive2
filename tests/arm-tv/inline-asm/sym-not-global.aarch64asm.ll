; llc rejects this, so the target is given as assembly
; ERROR: inline asm: symbol operand 0 is not a function or global variable
define void @f(ptr %p) {
  call void asm sideeffect "// $0", "S"(ptr %p)
  ret void
}
