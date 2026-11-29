; CHECK: 1 incorrect transformations
; Scratch bounds must follow SP copies into general-purpose registers.
define i64 @f(i64 %a) {
  call void asm sideeffect "sub sp, sp, #4096\0Amov x9, sp\0Astr $0, [x9]\0Aadd sp, sp, #4096", "r,~{x9},~{memory}"(i64 %a)
  ret i64 %a
}
