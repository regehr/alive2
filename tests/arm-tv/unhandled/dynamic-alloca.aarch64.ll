; ERROR: only static allocas supported for now
declare void @g(ptr)
define void @f(i64 %n) {
  %a = alloca i8, i64 %n
  call void @g(ptr %a)
  ret void
}
