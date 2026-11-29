; TEST-ARGS: -src-unroll=4 -tgt-unroll=4
; a loop with local labels: count the set bits by clearing the lowest one.
; the second output is a scratch copy of the input, tied to it
define i64 @f(i64 %a) {
  %r = call { i64, i64 } asm "li $0, 0\0A1:\0Abeqz $1, 2f\0Aaddi $0, $0, 1\0Aaddi t0, $1, -1\0Aand $1, $1, t0\0Aj 1b\0A2:", "=&r,=&r,1,~{x5}"(i64 %a)
  %n = extractvalue { i64, i64 } %r, 0
  ret i64 %n
}
