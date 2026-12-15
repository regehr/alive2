; CHECK: 1 incorrect transformations
; llvm.round breaks ties away from zero (frinta), not to even (frintn)
declare half @llvm.round.f16(half)
define half @f(half %x) "target-features"="+fullfp16" {
  %r = call half @llvm.round.f16(half %x)
  ret half %r
}
