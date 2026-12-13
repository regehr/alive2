; CHECK: 1 correct transformations
;
; One %hi(x), moved to another register, serves both %lo(x) and
; %lo(x+8).
@x = global [2 x i64] zeroinitializer, align 16

define i64 @f() {
  %p = getelementptr i8, ptr @x, i64 8
  %a = load i64, ptr @x
  %b = load i64, ptr %p
  %r = add i64 %a, %b
  ret i64 %r
}
