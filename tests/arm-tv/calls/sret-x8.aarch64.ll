; the sret pointer goes in x8, so all eight i64 arguments fit in x0-x7

declare void @g(ptr sret([4 x i64]), i64, i64, i64, i64, i64, i64, i64, i64)
define i64 @f(i64 %a, i64 %b) {
  %r = alloca [4 x i64]
  call void @g(ptr sret([4 x i64]) %r, i64 %a, i64 %b, i64 1, i64 2, i64 3, i64 4, i64 5, i64 %a)
  %p = getelementptr i64, ptr %r, i64 3
  %v = load i64, ptr %p
  ret i64 %v
}
