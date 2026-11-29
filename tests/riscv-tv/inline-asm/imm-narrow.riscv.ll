; K is unsigned even for a narrow integer with its sign bit set;
; I still sign-extends.
define i64 @f(i64 %a) {
  %x = call i64 asm "slli $0, $1, $2", "=r,r,K"(i64 %a, i4 -1)
  %r = call i64 asm "addi $0, $1, $2", "=r,r,I"(i64 %x, i8 -1)
  ret i64 %r
}
