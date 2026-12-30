; @.LCPI0_0's assembly symbol is .L.LCPI0_0, and .LCPI0_0 is the constant pool
; entry that llc makes for the return value

@.LCPI0_0 = private constant [4 x i32] [i32 9, i32 9, i32 9, i32 9], align 16
declare void @g(ptr)
define <4 x i32> @f() {
  call void @g(ptr @.LCPI0_0)
  ret <4 x i32> <i32 11, i32 22, i32 33, i32 44>
}
