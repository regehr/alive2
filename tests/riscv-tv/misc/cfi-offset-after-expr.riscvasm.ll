; TEST-ARGS: --dbg
; CHECK: can't determine stack frame depth
; CHECK: Transformation seems to be correct!
define void @f() {
  ret void
}
