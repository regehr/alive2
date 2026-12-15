define half @f(<8 x half> %x) "target-features"="+fullfp16" {
  %r = call half @llvm.vector.reduce.fmaximum.v8f16(<8 x half> %x)
  ret half %r
}
