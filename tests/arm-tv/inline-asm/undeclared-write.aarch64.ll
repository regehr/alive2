; The asm writes x9 without declaring it. That makes the source UB, so any
; target refines it.
define i64 @f(i64 %a) {
  %r = call i64 asm "mov x9, #5\0Aadd $0, $1, x9", "=r,r"(i64 %a)
  ret i64 %r
}
