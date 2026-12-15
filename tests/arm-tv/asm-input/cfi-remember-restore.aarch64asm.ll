; TEST-ARGS: --dbg --terse=false
; CHECK: stack frame depth from CFI: 48 bytes
; CHECK: Transformation seems to be correct!
define void @f() {
  ret void
}
