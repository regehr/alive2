; llc rejects this, so the target is given as assembly
; ERROR: inline asm: unsupported operand modifier 'w'
define i64 @f(i64 %a) {
  %r = call i64 asm "mv $0, ${1:w}", "=r,r"(i64 %a)
  ret i64 %r
}
