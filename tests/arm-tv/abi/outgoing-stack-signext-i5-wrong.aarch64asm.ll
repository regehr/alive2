; CHECK: 1 incorrect transformations

; Unlike i8 and i16, an i5 has to be extended to 32 bits even in a stack slot,
; because LLVM's callees load the whole word. The asm extends it to only 8 bits.
declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, i5 signext)
define void @f() {
  call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i5 signext -1)
  ret void
}
