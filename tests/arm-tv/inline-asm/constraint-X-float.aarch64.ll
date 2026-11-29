; ERROR: inline asm: immediate operand 0 is not a constant
;
; X with a value that is neither a constant nor a symbol; this used to
; crash while checking whether it was a symbol
define void @f(float %f) {
  call void asm sideeffect "fmov s0, ${0:s}", "X"(float %f)
  ret void
}
