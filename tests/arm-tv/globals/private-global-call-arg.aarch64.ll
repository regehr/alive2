; The assembly calls @A .LA. That has to be recognized as @A, whose address the
; callee sees

@A = private constant i32 7
declare void @g(ptr)
define void @f() {
  call void @g(ptr @A)
  ret void
}
