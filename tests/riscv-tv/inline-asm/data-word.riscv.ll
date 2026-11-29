; ERROR: inline asm: data (.byte, .word, .ascii, or similar) in a code section is not supported
;
; 0x00b50533 encodes add a0, a0, a1, which would be executed but not lifted
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".word 0x00b50533", "={x10},{x10},{x11}"(i64 %a, i64 %b)
  ret i64 %r
}
