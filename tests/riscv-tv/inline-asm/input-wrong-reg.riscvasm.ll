; CHECK: 1 incorrect transformations
;
; The asm reads its second input from a0, but a+1 is left in a2.
define i64 @f(i64 %a, i64 %b) {
  %x = add i64 %a, 1
  %r = call i64 asm "sub $0, $1, $2", "=r,r,r"(i64 %b, i64 %x)
  ret i64 %r
}
