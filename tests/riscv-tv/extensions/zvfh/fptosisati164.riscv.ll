define <4 x i16> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = call <4 x i16> @llvm.fptosi.sat.v4i16.v4f16(<4 x half> %a)
  ret <4 x i16> %r
}
