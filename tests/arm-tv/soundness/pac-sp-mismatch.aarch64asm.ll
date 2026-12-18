; ERROR: pointer authentication is not supported
;
; With FEAT_PAuth, the authentication fails, since sp isn't what it was when
; the address was signed
define i64 @test(i64 %x) {
  ret i64 %x
}
