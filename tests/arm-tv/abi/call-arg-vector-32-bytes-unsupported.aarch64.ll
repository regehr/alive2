; ERROR: Only short vectors 8 and 16 bytes long are supported
declare void @g(<8 x i32>)
define void @f() {
  call void @g(<8 x i32> zeroinitializer)
  ret void
}
