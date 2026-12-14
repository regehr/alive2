; CHECK: 1 incorrect transformations
; min is a signed minimum
define i64 @test(i64 %a, i64 %b, i64 %c) {
  %m = call i64 @llvm.umin.i64(i64 %a, i64 %b)
  %n = xor i64 %c, -1
  %r = and i64 %m, %n
  ret i64 %r
}
