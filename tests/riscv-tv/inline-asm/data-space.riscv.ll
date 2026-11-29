; ERROR: inline asm: data (.space, .zero, or .fill) in a code section is not supported
;
; zero bytes in code are an illegal instruction, not a no-op
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".space 4", "={x10},{x10},{x11}"(i64 %a, i64 %b)
  ret i64 %r
}
