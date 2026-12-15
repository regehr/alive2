; CHECK: 1 incorrect transformations
; uses x as the addend instead of z
declare half @llvm.fma.f16(half, half, half)
define half @f(half %x, half %y, half %z) "target-features"="+fullfp16" {
  %r = call half @llvm.fma.f16(half %x, half %y, half %z)
  ret half %r
}
