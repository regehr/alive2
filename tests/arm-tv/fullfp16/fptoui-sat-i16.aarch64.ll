define i16 @f(half %x) "target-features"="+fullfp16" {
  %r = call i16 @llvm.fptoui.sat.i16.f16(half %x)
  ret i16 %r
}
