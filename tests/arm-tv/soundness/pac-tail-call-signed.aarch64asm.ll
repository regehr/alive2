; ERROR: pointer authentication is not supported
;
; With FEAT_PAuth, this passes g a signed return address, which g will return
; to
declare void @g()
define void @test() {
  call void @g()
  ret void
}
