; CHECK: 1 incorrect transformations
;
; The asm writes t0, which it declares clobbered, but the product is kept in
; t0 across the asm.
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "li t0, 0\0Aadd $0, $1, t0", "=r,r,~{x5}"(i64 %a)
  %z = add i64 %x, %r
  ret i64 %z
}
