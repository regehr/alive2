; the lifter's stack allocator used to be called myalloc, and a source
; function with that name clashed with it
declare void @myalloc(i32)
define void @f() {
  call void @myalloc(i32 1)
  ret void
}
