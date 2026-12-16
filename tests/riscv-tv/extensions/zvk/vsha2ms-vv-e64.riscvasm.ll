; CHECK: 1 correct transformations
;
; vsha2ms.vv v8, v10, v12 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i64> @test(<4 x i64> %vd, <4 x i64> %vs2, <4 x i64> %vs1) {
  %eq0d = icmp eq <4 x i64> %vd, <i64 780635591710748008, i64 2545289678289865399, i64 5276339259450443683, i64 -5363126831610428234>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i64> %vs2, <i64 933589350853499163, i64 -2820435136972315371, i64 -7049121844325982331, i64 4360525118065852388>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i64> %vs1, <i64 2805188666900337827, i64 6539469172591521048, i64 5256642096114976803, i64 8242348514663697535>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i64> <i64 -2721525651157258572, i64 3178087987521876346, i64 5925753053853274822, i64 5204329880624780656>, <4 x i64> poison
  %eq1d = icmp eq <4 x i64> %vd, <i64 -7823685411851020008, i64 -7768061674906946982, i64 -2371059104193455084, i64 -1203257822512857601>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i64> %vs2, <i64 -6297641308539864802, i64 -3051848285257211743, i64 1177292875801172310, i64 -2950056200575051680>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i64> %vs1, <i64 4063214201351974124, i64 -2804788444320386702, i64 -1959549296457403870, i64 -8680686726534331654>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i64> <i64 -2423798680851823558, i64 4429130032640168622, i64 4096081705183521675, i64 6665483818533248633>, <4 x i64> %r0
  %eq2d = icmp eq <4 x i64> %vd, <i64 7335910513215006552, i64 -3895219909043881701, i64 4018920116380848304, i64 6343995499194140619>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i64> %vs2, <i64 -811920192536684724, i64 7380624258192204841, i64 -2960411674533528924, i64 -5152710188945578046>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i64> %vs1, <i64 3670959074964837954, i64 -7319034580712595157, i64 -816490984317719443, i64 6780555842191059249>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i64> <i64 5036501546488109946, i64 7578393982174546281, i64 7314493437150596154, i64 1446816917270866541>, <4 x i64> %r1
  ret <4 x i64> %r2
}
