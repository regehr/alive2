; ERROR: inline asm: a numeric PC-relative operand is not supported, use a label instead: cbz x0, #0x8
define i64 @f(i64 %a) {
  %r = call i64 asm "cbz $0, #8\0Amov $0, #1", "={x0},{x0}"(i64 %a)
  ret i64 %r
}
