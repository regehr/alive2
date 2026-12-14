; ERROR: Only vectors of i8, i16, i32, i64, half, bfloat, float, and double are supported
declare void @g(<2 x i1>)
define void @f() {
  call void @g(<2 x i1> zeroinitializer)
  ret void
}
