; min is a signed minimum and andn is rs1 & ~rs2
define i64 @test(i64 %a, i64 %b, i64 %c) {
  %m = call i64 @llvm.smin.i64(i64 %a, i64 %b)
  %n = xor i64 %c, -1
  %r = and i64 %m, %n
  ret i64 %r
}
