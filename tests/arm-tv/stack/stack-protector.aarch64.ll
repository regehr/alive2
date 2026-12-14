; the canary comes from __stack_chk_guard, and a mismatch calls __stack_chk_fail
declare void @g(ptr)
define void @f() sspstrong {
  %a = alloca [16 x i8]
  call void @g(ptr %a)
  ret void
}
