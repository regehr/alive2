; CHECK: 1 incorrect transformations
; K lowers i4 -1 to 15, not -1.
define i64 @f() {
  %r = call i64 asm "li $0, $1", "=r,K"(i4 -1)
  ret i64 %r
}
