; llc reserves sp and ignores a clobber of it, so the asm has to leave sp
; alone, which this one does
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  call void asm sideeffect "", "~{x0},~{x1},~{sp}"()
  %y = add i64 %x, 1
  ret i64 %y
}
