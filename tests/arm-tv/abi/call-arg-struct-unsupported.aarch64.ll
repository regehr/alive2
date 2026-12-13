; ERROR: we don't support structures in arguments yet
declare void @g({i32, i32})
define void @f() {
  call void @g({i32, i32} {i32 1, i32 2})
  ret void
}
