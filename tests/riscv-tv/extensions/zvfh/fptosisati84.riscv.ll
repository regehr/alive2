define <4 x i8> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = call <4 x i8> @llvm.fptosi.sat.v4i8.v4f16(<4 x half> %a)
  ret <4 x i8> %r
}
