; Ucj: one of the SME matrix index registers, w12-w15
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm "add $0, $1, $2", "=r,r,@3Ucj"(i64 %a, i64 %b)
  ret i64 %r
}
