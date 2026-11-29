; cr: c.and only encodes x8-x15, so the operands must come from there
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "c.and $0, $2", "=^cr,0,^cr"(i64 %x, i64 %b)
  ret i64 %r
}
