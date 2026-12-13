; llc rejects this, so the target is given as assembly
; ERROR: inline asm: immediate operand 2 is out of range for its constraint
define i64 @f(i64 %a) {
  %r = call i64 asm "addi $0, $1, $2", "=r,r,I"(i64 %a, i64 4096)
  ret i64 %r
}
