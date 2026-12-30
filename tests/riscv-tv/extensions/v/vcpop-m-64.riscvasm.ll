; vcpop.m on a 64-element mask (e8, m4) counts into a 64-bit integer
define i64 @test(<vscale x 32 x i1> %m) {
  %z = zext <vscale x 32 x i1> %m to <vscale x 32 x i64>
  %c = call i64 @llvm.vector.reduce.add.nxv32i64(<vscale x 32 x i64> %z)
  ret i64 %c
}
