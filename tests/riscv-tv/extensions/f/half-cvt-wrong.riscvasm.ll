; CHECK: 1 incorrect transformations
; fcvt.h.lu converts from an unsigned integer
define half @test(i64 %a) {
  %r = sitofp i64 %a to half
  ret half %r
}
