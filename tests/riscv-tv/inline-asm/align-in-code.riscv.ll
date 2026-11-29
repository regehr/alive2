; alignment padding in code is nops, which we can ignore
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".p2align 3\0Aadd $0, $1, $2", "=r,r,r"(i64 %a, i64 %b)
  ret i64 %r
}
