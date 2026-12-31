; TEST-ARGS: --single-vscale=2
; vscale is 2, so VLEN = 128 and vlenb = 16
define i64 @test() {
  ret i64 16
}
