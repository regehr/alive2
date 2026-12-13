; llc rejects this too, so the target is given as assembly
; ERROR: inline asm: unsupported operand modifier 'c'
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, ${1:c}", "=r,r"(i64 %a)
  ret i64 %r
}
