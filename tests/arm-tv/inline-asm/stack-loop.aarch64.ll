; ERROR: inline asm: cannot determine scratch-stack access bounds
; The loop's stack pointer passes through a phi; its depth is not constant.
define void @f(i64 %n) {
  call void asm sideeffect "mov x9, sp\0Amov x10, $0\0A1: sub sp, sp, #16\0Astr xzr, [sp]\0Asubs x10, x10, #1\0Ab.ne 1b\0Amov sp, x9", "r,~{x9},~{x10},~{cc},~{memory}"(i64 %n)
  ret void
}
