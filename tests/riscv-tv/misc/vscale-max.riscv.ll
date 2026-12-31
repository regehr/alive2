; TEST-ARGS: --max-vscale=16
; vscale_range excludes 2
; CHECK: vscale = 4: correct
; CHECK: vscale = 8: correct
; CHECK: vscale = 16: correct
; CHECK: 1 correct transformations
; CHECK-NOT: vscale = 2:
define i64 @test() vscale_range(4,1024) {
  %v = call i64 @llvm.vscale.i64()
  ret i64 %v
}
