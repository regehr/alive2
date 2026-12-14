; CHECK: 1 correct transformations
define i32 @f(half %x) {
  %r = call half @llvm.round.f16(half %x)
  %i = call i32 @llvm.fptosi.sat.i32.f16(half %r)
  ret i32 %i
}
declare half @llvm.round.f16(half)
declare i32 @llvm.fptosi.sat.i32.f16(half)
