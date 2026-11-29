; a nop between computations
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  call void asm sideeffect "nop\0Anop", ""()
  %y = add i64 %x, %a
  ret i64 %y
}
