; CHECK: 1 correct transformations
define i64 @f(half %x) {
  %r = call half @llvm.roundeven.f16(half %x)
  %i = call i64 @llvm.fptoui.sat.i64.f16(half %r)
  ret i64 %i
}
declare half @llvm.roundeven.f16(half)
declare i64 @llvm.fptoui.sat.i64.f16(half)
