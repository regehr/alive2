; llc rejects this, so the target is given as assembly
; ERROR: inline asm: bad ${...} in template
define void @f(i64 %a) {
  call void asm sideeffect "// ${0x}", "r"(i64 %a)
  ret void
}
