; clzw and cpopw count in the low 32 bits
define i64 @test(i64 %a) {
  %a32 = trunc i64 %a to i32
  %x = call i32 @llvm.ctlz.i32(i32 %a32, i1 false)
  %y = call i32 @llvm.ctpop.i32(i32 %a32)
  %s = add i32 %x, %y
  %r = zext i32 %s to i64
  ret i64 %r
}
