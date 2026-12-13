; ERROR: inline asm: operand 0 has a type that can't go in its kind of register
define i64 @f(i32 %a) {
  %v = insertelement <vscale x 4 x i32> poison, i32 %a, i64 0
  call void asm sideeffect "", "w"(<vscale x 4 x i32> %v)
  ret i64 0
}
