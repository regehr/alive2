; llc rejects this, so the target is given as assembly
; ERROR: inline asm: a condition code operand must be an output
define void @f(i32 %a) {
  call void asm sideeffect "", "{@cceq}"(i32 %a)
  ret void
}
