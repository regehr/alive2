declare half @llvm.floor.f16(half)
define half @f(half %x) "target-features"="+fullfp16" {
  %r = call half @llvm.floor.f16(half %x)
  ret half %r
}
