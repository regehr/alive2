; ERROR: inline asm: data (.fill) in a code section is not supported
;
; .fill with a size is just as much executable data
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm ".fill 1, 4, 0x00b50533", "={x10},{x10},{x11}"(i64 %a, i64 %b)
  ret i64 %r
}
