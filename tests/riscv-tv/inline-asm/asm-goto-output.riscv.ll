; asm goto with an output, which is available at both destinations
define i64 @f(i64 %a, i64 %b) {
  %r = callbr i64 asm "sub $0, $1, $2\0Abltz $0, ${3:l}", "=r,r,r,!i"(i64 %a, i64 %b) to label %fall [label %neg]
fall:
  ret i64 %r
neg:
  %n = sub i64 0, %r
  ret i64 %n
}
