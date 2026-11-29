; data in another section isn't executed, so it's fine
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".pushsection .rodata\0A.word 42\0A.popsection\0Aadd $0, $1, $2", "=r,r,r"(i64 %a, i64 %b)
  ret i64 %r
}
