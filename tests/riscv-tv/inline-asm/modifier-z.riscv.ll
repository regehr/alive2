; the z modifier prints zero for an immediate 0
define i64 @f(i64 %a) {
  %r = call i64 asm "or $0, $1, ${2:z}", "=r,r,J"(i64 %a, i64 0)
  ret i64 %r
}
