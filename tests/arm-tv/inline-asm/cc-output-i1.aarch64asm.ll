; llc crashes on this, so the target is given as assembly
; ERROR: inline asm: a condition code output needs an integer type of 8 to 64 bits
define i1 @f(i64 %a) {
  %r = call i1 asm "cmp $1, #0", "={@cceq},r"(i64 %a)
  ret i1 %r
}
