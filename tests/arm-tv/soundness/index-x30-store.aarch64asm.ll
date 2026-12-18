; CHECK: 1 incorrect transformations
;
; The store goes to p+i, not to p plus the sign-extended low 8 bits of i
define void @test(ptr %p, i64 %i, i64 %v) {
  %t = trunc i64 %i to i8
  %k = sext i8 %t to i64
  %a = getelementptr i8, ptr %p, i64 %k
  store i64 %v, ptr %a
  ret void
}
