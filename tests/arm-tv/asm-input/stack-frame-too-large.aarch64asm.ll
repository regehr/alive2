; ERROR: Stack frame too large, consider increasing fallbackStackBytes
; with no CFI, the stack size is a guess, which the allocas exceed
declare void @g(ptr)
define void @f() {
  %a = alloca [4096 x i8]
  call void @g(ptr %a)
  ret void
}
