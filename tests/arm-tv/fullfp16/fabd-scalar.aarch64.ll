define half @f(half %a, half %b) "target-features"="+fullfp16" {
  %d = fsub half %a, %b
  %r = call half @llvm.fabs.f16(half %d)
  ret half %r
}
