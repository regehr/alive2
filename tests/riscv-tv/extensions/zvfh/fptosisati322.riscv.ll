define <2 x i32> @f(<2 x half> %a) "target-features"="+zvfh" {
  %r = call <2 x i32> @llvm.fptosi.sat.v2i32.v2f16(<2 x half> %a)
  ret <2 x i32> %r
}
