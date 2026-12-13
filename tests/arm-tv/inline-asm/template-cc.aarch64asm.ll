; llc rejects this, so the target is given as assembly
; ERROR: inline asm: a condition code operand can't appear in the template
define i32 @f(i64 %a) {
  %r = call i32 asm "cmp $1, #0 // $0", "={@cceq},r"(i64 %a)
  ret i32 %r
}
