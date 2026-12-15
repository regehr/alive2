define half @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = call half @llvm.vector.reduce.fmin.v4f16(<4 x half> %a)
  ret half %r
}
