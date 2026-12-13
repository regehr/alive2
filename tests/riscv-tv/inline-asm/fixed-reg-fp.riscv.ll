; fp is an alias of s0
define i64 @f(i64 %a) {
  %r = call i64 asm "addi $0, $1, 1", "=r,{fp}"(i64 %a)
  ret i64 %r
}
