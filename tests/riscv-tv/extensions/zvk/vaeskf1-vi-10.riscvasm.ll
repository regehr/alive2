; CHECK: 1 correct transformations
;
; vaeskf1.vi v8, v9, 10 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 60913072, i32 -1165124999, i32 -1946639977, i32 186232261>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 -1517641453, i32 520567658, i32 -1795187971, i32 -1612302536>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -643994834, i32 1751141564, i32 -1861778717, i32 -920258270>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 1245729921, i32 572528701, i32 -1289250082, i32 2046977020>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -1254843560, i32 -2026728922, i32 -1724511717, i32 923785420>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -22090481, i32 2040299305, i32 -525699790, i32 -677007874>, <4 x i32> %r1
  ret <4 x i32> %r2
}
