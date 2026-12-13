; ERROR: inline asm: calls, returns, and indirect jumps are not supported
; ret is only known to be a return through the RISC-V MCInstrAnalysis;
; with the generic one the lifter crashed here.
define i64 @f(i64 %a) {
  %r = call i64 asm "ret", "={x10},{x10}"(i64 %a)
  ret i64 %r
}
