define i32 @f(i32 %a, i32 %b) {
  %r = call i32 @llvm.fshr.i32(i32 %b, i32 %b, i32 3)
  %x = and i32 %a, %r
  ret i32 %x
}
