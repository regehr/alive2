; ERROR: we don't support arrays in arguments yet
declare void @g([2 x i32])
define void @f() {
  call void @g([2 x i32] [i32 1, i32 2])
  ret void
}
