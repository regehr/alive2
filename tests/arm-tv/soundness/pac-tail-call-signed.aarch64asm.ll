; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; With FEAT_PAuth, this passes g a signed return address, which g will return
; to. The lifter treats paciasp and autiasp as no-ops.
declare void @g()
define void @test() {
  call void @g()
  ret void
}
