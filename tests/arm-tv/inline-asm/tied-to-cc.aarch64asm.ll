; llc rejects this, so the target is given as assembly
; llc crashes on this one
; ERROR: inline asm: only register operands can be tied
define i32 @f(i32 %a) {
  %r = call i32 asm "cmp $1, #0", "={@cceq},0"(i32 %a)
  ret i32 %r
}
