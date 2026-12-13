; ERROR: calls that pass or return scalable vectors are not supported yet
; with -asm-input there is no codegen to reject the scalable vector first
declare void @g(<vscale x 4 x i32>)
define void @f() {
  call void @g(<vscale x 4 x i32> zeroinitializer)
  ret void
}
