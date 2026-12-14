; llc widens to float with shll, adds with fadd s0, s0, s1, and rounds back
; with integer ops. this used to be a false alarm: an sNaN operand gave the
; lifted fadd a nondeterministic NaN, where FADD returns the operand quieted
; (FPProcessNaNs)

define bfloat @f(bfloat %a, bfloat %b) {
  %r = fadd bfloat %a, %b
  ret bfloat %r
}
