; CHECK: 1 incorrect transformations
; llvm.round breaks ties away from zero (frinta), not to even (frintn)
define <4 x half> @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = call <4 x half> @llvm.round.v4f16(<4 x half> %x)
  ret <4 x half> %r
}
