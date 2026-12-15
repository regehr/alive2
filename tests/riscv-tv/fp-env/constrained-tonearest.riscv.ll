; round.tonearest is what the lifter assumes, so this is fine
define float @f(float %x, float %y) strictfp {
  %r = call float @llvm.experimental.constrained.fadd.f32(float %x, float %y, metadata !"round.tonearest", metadata !"fpexcept.ignore") strictfp
  ret float %r
}
