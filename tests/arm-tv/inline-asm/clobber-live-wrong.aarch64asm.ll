; CHECK: 1 incorrect transformations
;
; The asm writes x9, which it declares clobbered, but the product is kept in
; x9 across the asm.
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "mov x9, #0\0Aadd $0, $1, x9", "=r,r,~{x9}"(i64 %a)
  %z = add i64 %x, %r
  ret i64 %z
}
