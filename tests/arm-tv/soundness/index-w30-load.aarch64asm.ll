; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; The load uses only the low 32 bits of i, but the lifter doesn't extend a w30
; index register, and uses all of x30.
define i64 @test(ptr %p, i64 %i) {
  %a = getelementptr i8, ptr %p, i64 %i
  %v = load i64, ptr %a
  ret i64 %v
}
