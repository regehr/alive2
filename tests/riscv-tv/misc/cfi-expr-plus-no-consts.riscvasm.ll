; TEST-ARGS: --dbg --terse=false
; CHECK: can't determine stack frame depth
; CHECK: Transformation seems to be correct!
; a CFA expression with DW_OP_plus but no scalable part
define void @test() {
  ret void
}
