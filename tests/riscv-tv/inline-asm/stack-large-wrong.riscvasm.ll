; CHECK: 1 incorrect transformations
; A fixed 2 KiB source scratch frame used to make this spuriously UB.
define i64 @f(i64 %a) {
  call void asm sideeffect "li t0, 4096\0Asub sp, sp, t0\0Asd $0, 0(sp)\0Aadd sp, sp, t0", "r,~{x5},~{memory}"(i64 %a)
  ret i64 %a
}
