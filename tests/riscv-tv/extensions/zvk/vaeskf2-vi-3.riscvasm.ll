; CHECK: 1 correct transformations
;
; vaeskf2.vi v8, v9, 3 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 506826297, i32 -285202932, i32 1155618634, i32 -338841414>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -936263422, i32 -1036859750, i32 -1718375902, i32 704964682>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -70838801, i32 348599267, i32 1344693417, i32 -1142172653>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1608170237, i32 1960383858, i32 -920448679, i32 -1919894262>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1802101616, i32 -1589934011, i32 1484875669, i32 729588172>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1362458442, i32 -636248636, i32 321948829, i32 -1633668713>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1862475620, i32 -538485715, i32 -1466644411, i32 797485292>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -2141941513, i32 -1575565066, i32 -663288630, i32 341034965>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 -1779508889, i32 1242137930, i32 -493007601, i32 -854202909>, <4 x i32> %r1
  ret <4 x i32> %r2
}
