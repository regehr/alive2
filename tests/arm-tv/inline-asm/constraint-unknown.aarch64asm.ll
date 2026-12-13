; llc rejects this, so the target is given as assembly
; ERROR: inline asm: unsupported constraint for operand 1
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, $1", "=r,v"(i64 %a)
  ret i64 %r
}
