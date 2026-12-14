; the source calls a global variable, through a constant pointer
@g0 = external global i8
define void @f() {
  call void @g0()
  ret void
}
