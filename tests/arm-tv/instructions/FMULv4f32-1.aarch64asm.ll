; one operand is a constant to keep the solver fast
define <4 x float> @f(<4 x float> %a) {
  %r = fmul <4 x float> %a, splat (float 1.0)
  ret <4 x float> %r
}
