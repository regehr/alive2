; ERROR: pointer authentication is not supported
;
; With FEAT_PAuth, this returns to a signed address
define i64 @test(i64 %x) {
  ret i64 %x
}
