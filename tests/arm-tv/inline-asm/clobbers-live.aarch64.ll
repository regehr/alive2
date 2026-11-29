; values live across an asm that clobbers most of the integer registers
define i64 @f(i64 %a, i64 %b, i64 %c, i64 %d) {
  %x = mul i64 %a, %b
  %y = mul i64 %c, %d
  call void asm sideeffect "", "~{x0},~{x1},~{x2},~{x3},~{x4},~{x5},~{x6},~{x7},~{x8},~{x9},~{x10},~{x11},~{x12},~{x13},~{x14},~{x15},~{x16},~{x17}"()
  %z = add i64 %x, %y
  ret i64 %z
}
