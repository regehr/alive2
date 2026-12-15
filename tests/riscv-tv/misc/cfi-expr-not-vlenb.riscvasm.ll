; TEST-ARGS: --dbg --terse=false
; CHECK: can't determine stack frame depth
; CHECK: Transformation seems to be correct!
; a CFA expression that scales a register other than vlenb
define void @test() {
  ret void
}
