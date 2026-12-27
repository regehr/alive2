; the source's inline asm and the target choose the same vl
define i64 @f(i64 %n) {
  %a = call i64 asm "vsetvli $0, $1, e32, m1, ta, ma", "=r,r,~{vl},~{vtype}"(i64 %n)
  ret i64 %a
}
