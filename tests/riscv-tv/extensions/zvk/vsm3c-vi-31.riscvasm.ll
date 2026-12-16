; CHECK: 1 correct transformations
;
; vsm3c.vi v8, v10, 31 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <8 x i32> @test(<8 x i32> %vd, <8 x i32> %vs2, <8 x i32> %vs1) {
  %eq0d = icmp eq <8 x i32> %vd, <i32 -453140032, i32 686495222, i32 -853879457, i32 -1249309176, i32 1317533596, i32 286217521, i32 -137255663, i32 -1015757951>
  %all0d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq0d)
  %eq02 = icmp eq <8 x i32> %vs2, <i32 2037941861, i32 -205370460, i32 -1713046922, i32 1145573246, i32 -1391866721, i32 728356523, i32 -563217873, i32 173442618>
  %all02 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <8 x i32> <i32 233416485, i32 -1677135236, i32 -2117469373, i32 -330181077, i32 2073860687, i32 -1946219255, i32 -1125682118, i32 -1467315848>, <8 x i32> poison
  %eq1d = icmp eq <8 x i32> %vd, <i32 -393884267, i32 -1456577800, i32 229759084, i32 -169743175, i32 -1016783464, i32 -1371973499, i32 90484164, i32 -2110803246>
  %all1d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq1d)
  %eq12 = icmp eq <8 x i32> %vs2, <i32 2138852756, i32 535699027, i32 -577391433, i32 1688988589, i32 -16550188, i32 2074364311, i32 -871675942, i32 -437077209>
  %all12 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <8 x i32> <i32 138995982, i32 -103766451, i32 735120283, i32 -262971964, i32 1639517041, i32 1030136544, i32 -339731410, i32 -1054182195>, <8 x i32> %r0
  %eq2d = icmp eq <8 x i32> %vd, <i32 1242000348, i32 801177694, i32 707438805, i32 772461339, i32 -1347285277, i32 2145860958, i32 1191540626, i32 124930731>
  %all2d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq2d)
  %eq22 = icmp eq <8 x i32> %vs2, <i32 51914127, i32 -1994644092, i32 673988925, i32 104262750, i32 1164722146, i32 -1475199948, i32 613976874, i32 339025926>
  %all22 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <8 x i32> <i32 2105104624, i32 -37229561, i32 -1198190890, i32 -1134657023, i32 784702682, i32 252153479, i32 1964539797, i32 -269354437>, <8 x i32> %r1
  ret <8 x i32> %r2
}
