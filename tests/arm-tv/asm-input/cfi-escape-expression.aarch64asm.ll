; TEST-ARGS: --dbg
; CHECK: stack frame depth from CFI: 32 bytes
; CHECK: Transformation seems to be correct!
define void @f() {
  ret void
}
