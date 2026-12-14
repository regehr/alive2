; zext.h zero-extends the low 16 bits; maxu is an unsigned maximum
define i64 @test(i64 %a, i64 %b) {
  %t = trunc i64 %a to i16
  %z = zext i16 %t to i64
  %r = call i64 @llvm.umax.i64(i64 %z, i64 %b)
  ret i64 %r
}
