declare i32 @llvm.fptoui.sat.i32.f16(half)
define i32 @f(half %x) "target-features"="+fullfp16" {
  %r = call i32 @llvm.fptoui.sat.i32.f16(half %x)
  ret i32 %r
}
