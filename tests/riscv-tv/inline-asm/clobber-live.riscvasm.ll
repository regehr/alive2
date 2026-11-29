; The asm writes t0, which it declares clobbered; the product is kept in a1,
; which the asm leaves alone. This is what llc generates.
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "li t0, 0\0Aadd $0, $1, t0", "=r,r,~{x5}"(i64 %a)
  %z = add i64 %x, %r
  ret i64 %z
}
