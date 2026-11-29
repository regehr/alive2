; ERROR: inline asm: data (.word, .dword, or similar) in a code section is not supported
;
; a symbolic value in code
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".dword f", "={x10},{x10},{x11}"(i64 %a, i64 %b)
  ret i64 %r
}
