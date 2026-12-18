; CHECK-NOT: Transformation seems to be correct!
; XFAIL: Transformation seems to be correct!
;
; The assembly defines other, not test. The lifter takes the first label in a
; code section to be the function, whatever its name is.
define i64 @test(i64 %x) {
  ret i64 %x
}
