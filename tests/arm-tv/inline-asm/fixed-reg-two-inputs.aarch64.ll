; ERROR: inline asm: two inputs share a register
define void @f(i64 %a, i64 %b) {
  call void asm sideeffect "", "{x0},{x0}"(i64 %a, i64 %b)
  ret void
}
