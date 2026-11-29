; The asm writes t1 without declaring it. That makes the source UB, so any
; target refines it.
define i64 @f(i64 %a) {
  %r = call i64 asm "li t1, 5\0Aadd $0, $1, t1", "=r,r"(i64 %a)
  ret i64 %r
}
