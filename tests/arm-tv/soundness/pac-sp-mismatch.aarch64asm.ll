; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; With FEAT_PAuth, the authentication fails, since sp isn't what it was when
; the address was signed. The lifter treats paciasp and autiasp as no-ops.
define i64 @test(i64 %x) {
  ret i64 %x
}
