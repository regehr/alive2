; the assembly is only right when VLEN = 128
; CHECK: vscale = 2: correct
; CHECK: vscale = 4: incorrect
; CHECK: 1 incorrect transformations
; CHECK-NOT: seems to be correct
; ERROR: Value mismatch
define i64 @test() {
  %v = call i64 @llvm.vscale.i64()
  ret i64 %v
}
