; fp and lr are aliases of x29 and x30
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, $1", "=r,r,~{fp},~{lr}"(i64 %a)
  ret i64 %r
}
