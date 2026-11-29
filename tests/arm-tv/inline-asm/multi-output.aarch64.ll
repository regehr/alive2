; two outputs, returned as a struct
define i64 @f(i64 %a, i64 %b) {
  %r = call { i64, i64 } asm "add $0, $2, $3\0Asub $1, $2, $3", "=&r,=&r,r,r"(i64 %a, i64 %b)
  %x = extractvalue { i64, i64 } %r, 0
  %y = extractvalue { i64, i64 } %r, 1
  %z = xor i64 %x, %y
  ret i64 %z
}
