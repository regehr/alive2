; ERROR: inline asm: calls, returns, and indirect jumps are not supported
; jr is only known to be an indirect jump through the RISC-V
; MCInstrAnalysis; with the generic one it was mistaken for a tail call.
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm "jr $1", "={x10},r"(i64 %b)
  ret i64 %r
}
