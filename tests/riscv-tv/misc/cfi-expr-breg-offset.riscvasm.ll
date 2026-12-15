; TEST-ARGS: --dbg --terse=false
; CHECK: can't determine stack frame depth
; CHECK: Transformation seems to be correct!
; a CFA expression whose DW_OP_breg has an offset
define void @test() {
  ret void
}
