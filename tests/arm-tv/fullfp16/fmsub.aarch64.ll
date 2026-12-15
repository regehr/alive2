declare half @llvm.fma.f16(half, half, half)
define half @f(half %x, half %y, half %z) "target-features"="+fullfp16" {
  %n = fneg half %x
  %r = call half @llvm.fma.f16(half %n, half %y, half %z)
  ret half %r
}
