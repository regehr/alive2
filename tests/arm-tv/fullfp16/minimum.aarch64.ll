declare half @llvm.minimum.f16(half, half)
define half @f(half %x, half %y) "target-features"="+fullfp16" {
  %r = call half @llvm.minimum.f16(half %x, half %y)
  ret half %r
}
