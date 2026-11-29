; CHECK: 1 incorrect transformations
; A fixed 2 KiB source scratch frame used to make this spuriously UB.
define i64 @f(i64 %a) {
  call void asm sideeffect "sub sp, sp, #4096\0Astr $0, [sp]\0Aadd sp, sp, #4096", "r,~{memory}"(i64 %a)
  ret i64 %a
}
