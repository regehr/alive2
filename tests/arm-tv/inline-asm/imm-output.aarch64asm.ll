; llc rejects this, so the target is given as assembly
; ERROR: inline asm: an immediate can't be an output
define i64 @f() {
  %r = call i64 asm "mov $0, #1", "=I"()
  ret i64 %r
}
