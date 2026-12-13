; ERROR: we don't support an inreg sret call argument yet
declare void @g(ptr inreg sret(i64))
define i64 @f() {
  %p = alloca i64
  call void @g(ptr inreg sret(i64) %p)
  %v = load i64, ptr %p
  ret i64 %v
}
