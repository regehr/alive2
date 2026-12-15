define half @f(half %a, half %b) "target-features"="+zfh,+zfa" {
  %r = call half @llvm.minimum.f16(half %a, half %b)
  ret half %r
}
