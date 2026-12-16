; CHECK: 1 correct transformations
;
; vsha2ch.vv v8, v9, v10 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 640410644, i32 603292213, i32 744831083, i32 939237530>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1860984990, i32 -1082030727, i32 -1240938844, i32 450744858>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i32> %vs1, <i32 -1042235487, i32 -2024420123, i32 1677811357, i32 -809214025>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i32> <i32 -787264134, i32 -1972376526, i32 1018667436, i32 1843186536>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -866277998, i32 -324681038, i32 1068991479, i32 182870610>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1936936122, i32 1953700959, i32 -1692431579, i32 735498493>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i32> %vs1, <i32 1957740855, i32 -1165791807, i32 1368304486, i32 1604958921>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i32> <i32 -1176889987, i32 1072137207, i32 475558433, i32 137784836>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 2015978334, i32 -1089284639, i32 -623738299, i32 -275411548>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -35397217, i32 -754047730, i32 -200162955, i32 -238765073>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i32> %vs1, <i32 1490274922, i32 -1506763326, i32 425144468, i32 -1449351692>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i32> <i32 -2031425953, i32 334006285, i32 -745599720, i32 1978253398>, <4 x i32> %r1
  ret <4 x i32> %r2
}
