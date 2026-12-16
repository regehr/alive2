; CHECK: 1 correct transformations
;
; vsha2cl.vv v8, v9, v10 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 509590529, i32 -2021524258, i32 1931135450, i32 -1209110863>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 548124856, i32 -988055833, i32 -1750644309, i32 -290478912>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i32> %vs1, <i32 1880108792, i32 1800817438, i32 1500695876, i32 1408607404>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i32> <i32 -764531998, i32 1800990126, i32 -1170051680, i32 -1137330129>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1620614485, i32 -2027984644, i32 -1229249695, i32 87487609>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 2060254812, i32 1487248661, i32 -1031858726, i32 1617772266>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i32> %vs1, <i32 -1780932000, i32 36612092, i32 72267573, i32 1032374487>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i32> <i32 835905661, i32 -81333526, i32 -1756700824, i32 -1370829268>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 2089675531, i32 -108977400, i32 1818626029, i32 -856326489>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 147027059, i32 910612470, i32 -201154910, i32 -1127067120>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i32> %vs1, <i32 2076351117, i32 -150474683, i32 1359649759, i32 -942632017>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i32> <i32 871246493, i32 -935168800, i32 -1152142793, i32 -381587096>, <4 x i32> %r1
  ret <4 x i32> %r2
}
