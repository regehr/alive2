; vcpop.m on a 64-element mask (e8, m4) counts into a 64-bit integer
define i64 @test(<64 x i1> %m) {
  %b = bitcast <64 x i1> %m to i64
  %c = call i64 @llvm.ctpop.i64(i64 %b)
  ret i64 %c
}
