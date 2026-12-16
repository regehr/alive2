; CHECK: 1 correct transformations
;
; vgmul.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 28078737, i32 1572463300, i32 -1658202205, i32 -1353337528>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 1298454154, i32 -1690712418, i32 1281210392, i32 977180793>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 1197999526, i32 1411789750, i32 -237581897, i32 1402946482>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1208376292, i32 -1276289305, i32 -653884683, i32 -739150007>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 868927675, i32 -1254138425, i32 -1521350630, i32 -1893244600>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1139413689, i32 224947354, i32 1223751338, i32 -118400731>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1452707645, i32 -1694256673, i32 -436635937, i32 541851847>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -873609651, i32 -1137503598, i32 50272819, i32 -227739696>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1301253465, i32 1549822057, i32 -107171450, i32 2135064333>, <4 x i32> %r1
  ret <4 x i32> %r2
}
