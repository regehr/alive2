; A 4 KiB scratch frame must be allocated on both sides.
define i64 @f(i64 %a) {
  call void asm sideeffect "li t0, 4096\0Asub sp, sp, t0\0Asd $0, 0(sp)\0Aadd sp, sp, t0", "r,~{x5},~{memory}"(i64 %a)
  ret i64 %a
}
