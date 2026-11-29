; ERROR: inline asm: cannot determine scratch-stack access bounds
; Reject an unknown bound before it could become source UB.
define i64 @f(i64 %size, i64 %a) {
  call void asm sideeffect "mov x9, sp\0Asub sp, sp, $0\0Astr $1, [sp]\0Amov sp, x9", "r,r,~{x9},~{memory}"(i64 %size, i64 %a)
  ret i64 %a
}
