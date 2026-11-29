; an indirect memory output operand
define void @f(ptr %p, i64 %v) {
  call void asm "str $1, $0", "=*m,r"(ptr elementtype(i64) %p, i64 %v)
  ret void
}
