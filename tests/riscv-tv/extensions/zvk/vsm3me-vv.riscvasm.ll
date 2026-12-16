; CHECK: 1 correct transformations
;
; vsm3me.vv v8, v10, v12 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <8 x i32> @test(<8 x i32> %vd, <8 x i32> %vs2, <8 x i32> %vs1) {
  %eq02 = icmp eq <8 x i32> %vs2, <i32 1551368377, i32 641622152, i32 -1900621024, i32 184316006, i32 771920964, i32 -1677745055, i32 1593342580, i32 -1185072232>
  %all02 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq02)
  %eq01 = icmp eq <8 x i32> %vs1, <i32 942577885, i32 560226063, i32 -2010023534, i32 -1804111226, i32 972500671, i32 1750347155, i32 -1799585445, i32 -129928775>
  %all01 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq01)
  %and0_0 = and i1 %all02, %all01
  %r0 = select i1 %and0_0, <8 x i32> <i32 574376164, i32 -1105510904, i32 1464727646, i32 -1996355105, i32 -383670519, i32 712765448, i32 -1947291908, i32 -1171255784>, <8 x i32> poison
  %eq12 = icmp eq <8 x i32> %vs2, <i32 -450156957, i32 -871971979, i32 -1306342444, i32 -2147042163, i32 443217557, i32 227672330, i32 1696184988, i32 -1530771188>
  %all12 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq12)
  %eq11 = icmp eq <8 x i32> %vs1, <i32 -572162202, i32 799498195, i32 -1756141985, i32 -1273176324, i32 -503161344, i32 -1114237303, i32 1580917724, i32 428155829>
  %all11 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq11)
  %and1_0 = and i1 %all12, %all11
  %r1 = select i1 %and1_0, <8 x i32> <i32 1472032817, i32 -745610252, i32 -210169661, i32 -780188159, i32 378232753, i32 -1196342618, i32 201520469, i32 32309110>, <8 x i32> %r0
  %eq22 = icmp eq <8 x i32> %vs2, <i32 -1542369347, i32 1828459461, i32 1517375616, i32 633310080, i32 -1969301161, i32 1584445481, i32 1157589942, i32 -866492846>
  %all22 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq22)
  %eq21 = icmp eq <8 x i32> %vs1, <i32 -1374867580, i32 -1217327097, i32 -1780885976, i32 -313383652, i32 2139641959, i32 1385609382, i32 1865240897, i32 -489089982>
  %all21 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq21)
  %and2_0 = and i1 %all22, %all21
  %r2 = select i1 %and2_0, <8 x i32> <i32 783473220, i32 -748190873, i32 -662029786, i32 -1793735767, i32 -1589781785, i32 -598744274, i32 1231920643, i32 1706902762>, <8 x i32> %r1
  ret <8 x i32> %r2
}
