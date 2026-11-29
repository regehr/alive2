; ERROR: inline asm: immediate operand 2 is out of range for its constraint
;
; 4097 isn't an add immediate, shifted or not
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, $2", "=r,r,I"(i64 %a, i64 4097)
  ret i64 %r
}
