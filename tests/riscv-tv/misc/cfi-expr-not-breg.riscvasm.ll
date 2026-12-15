; TEST-ARGS: --dbg --terse=false
; CHECK: can't determine stack frame depth
; CHECK: Transformation seems to be correct!
; a CFA expression that does not start with DW_OP_breg
define void @test() {
  ret void
}
