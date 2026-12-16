; CHECK: 1 correct transformations
;
; vsha2ms.vv v8, v9, v10 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 751360302, i32 -1693563656, i32 -415214081, i32 -336266422>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -809784366, i32 1443062038, i32 -1355685632, i32 1113405057>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i32> %vs1, <i32 111804419, i32 922095633, i32 -544332377, i32 -328214715>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i32> <i32 -863558440, i32 1376446987, i32 1457370876, i32 1904996110>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1830989657, i32 1991169636, i32 1809364204, i32 -1246188573>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -436399684, i32 -648142094, i32 -207881954, i32 -1154931334>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i32> %vs1, <i32 -290676796, i32 1333508063, i32 -2026465451, i32 -318311021>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i32> <i32 1401170926, i32 119756578, i32 -1295751581, i32 -2030749518>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1272776822, i32 609394494, i32 973813317, i32 -1730135815>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -468553542, i32 -187685118, i32 1862302898, i32 1285912659>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i32> %vs1, <i32 1428949788, i32 -2122827007, i32 834167520, i32 1018394024>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i32> <i32 -987689140, i32 -1469739224, i32 457376357, i32 1506570340>, <4 x i32> %r1
  ret <4 x i32> %r2
}
