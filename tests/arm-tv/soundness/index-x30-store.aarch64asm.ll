; CHECK: 1 incorrect transformations
; XFAIL: Transformation seems to be correct!
;
; The store goes to p+i, but the lifter sign-extends an x30 index register
; from 8 bits.
define void @test(ptr %p, i64 %i, i64 %v) {
  %t = trunc i64 %i to i8
  %k = sext i8 %t to i64
  %a = getelementptr i8, ptr %p, i64 %k
  store i64 %v, ptr %a
  ret void
}
