; ERROR: inline asm: cannot determine scratch-stack access bounds
; Reject an unknown bound before it could become source UB.
define i64 @f(i64 %size, i64 %a) {
  call void asm sideeffect "sub sp, sp, $0\0Asd $1, 0(sp)\0Aadd sp, sp, $0", "r,r,~{memory}"(i64 %size, i64 %a)
  ret i64 %a
}
