; an input tied to the output
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $0, #7", "=r,0"(i64 %a)
  ret i64 %r
}
