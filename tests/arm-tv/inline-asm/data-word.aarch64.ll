; ERROR: inline asm: data (.byte, .word, .ascii, or similar) in a code section is not supported
;
; 0x8b010000 encodes add x0, x0, x1, which would be executed but not lifted
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".word 0x8b010000", "={x0},{x0},{x1}"(i64 %a, i64 %b)
  ret i64 %r
}
