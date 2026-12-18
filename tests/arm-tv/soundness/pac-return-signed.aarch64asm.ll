; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; With FEAT_PAuth, this returns to a signed address. The lifter treats
; paciasp and autiasp as no-ops.
define i64 @test(i64 %x) {
  ret i64 %x
}
