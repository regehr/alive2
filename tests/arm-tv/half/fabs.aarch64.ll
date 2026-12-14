declare half @llvm.fabs.f16(half)
define half @f(half %a) {
  %r = call half @llvm.fabs.f16(half %a)
  ret half %r
}
