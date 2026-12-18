; CHECK: 1 incorrect transformations
;
; This returns the address of g's page rather than x.
@g = external global i64
define i64 @test(i64 %x) {
  ret i64 %x
}
