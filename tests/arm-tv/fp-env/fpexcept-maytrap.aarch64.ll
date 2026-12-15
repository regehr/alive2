; ERROR: !"fpexcept.maytrap" not supported
; traps are observable here, but aren't modeled
define float @f(float %x, float %y) strictfp {
  %r = call float @llvm.experimental.constrained.fadd.f32(float %x, float %y, metadata !"round.tonearest", metadata !"fpexcept.maytrap") strictfp
  ret float %r
}
