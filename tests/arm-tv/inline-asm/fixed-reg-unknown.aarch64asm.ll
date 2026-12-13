; llc rejects this, so the target is given as assembly
; ERROR: inline asm: unsupported register constraint '{foo}'
define void @f(i64 %a) {
  call void asm sideeffect "", "{foo}"(i64 %a)
  ret void
}
