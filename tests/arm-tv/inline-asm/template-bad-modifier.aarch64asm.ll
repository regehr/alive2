; llc rejects this, so the target is given as assembly
; ERROR: inline asm: bad operand modifier in template
define void @f(i64 %a) {
  call void asm sideeffect "// ${0:", "r"(i64 %a)
  ret void
}
