; CHECK-NOT: Transformation seems to be correct!
;
; The assembly defines other, not test
define i64 @test(i64 %x) {
  ret i64 %x
}
