define half @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = call half @llvm.vector.reduce.fminimum.v4f16(<4 x half> %x)
  ret half %r
}
