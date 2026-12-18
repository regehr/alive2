; CHECK: 1 incorrect transformations
;
; The load uses only the low 32 bits of i
define i64 @test(ptr %p, i64 %i) {
  %a = getelementptr i8, ptr %p, i64 %i
  %v = load i64, ptr %a
  ret i64 %v
}
