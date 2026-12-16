; CHECK: 1 correct transformations
;
; vaesef.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -167993465, i32 266635033, i32 21344368, i32 1614286634>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1956774965, i32 -1583781198, i32 -1130748218, i32 1382143508>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 1530129628, i32 1201573222, i32 -903196521, i32 772279793>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1766651955, i32 -1856915580, i32 1781542419, i32 -1504901167>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -506140077, i32 -972112372, i32 -257750859, i32 -1599924256>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -976206960, i32 1072533331, i32 1904922056, i32 -1569564962>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -669060865, i32 1403548016, i32 1559329732, i32 -380539542>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 589652743, i32 2022125630, i32 -25981331, i32 2144265405>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1032110097, i32 425070959, i32 318878321, i32 890005695>, <4 x i32> %r1
  ret <4 x i32> %r2
}
