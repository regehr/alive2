; CHECK: 1 correct transformations
;
; vaeskf2.vi v8, v9, 2 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 1237065799, i32 -1826912525, i32 -1392003563, i32 266341242>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 2119510955, i32 817517978, i32 1322313295, i32 -1467186674>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -495041451, i32 1902494374, i32 -597527373, i32 -746422327>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -760554307, i32 -1271307557, i32 618739957, i32 1083489625>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 340039376, i32 -708407154, i32 42732859, i32 -940663061>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 996996279, i32 -1890216340, i32 -1414222183, i32 -350219328>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1839278618, i32 1395902449, i32 -1171231871, i32 -1640205735>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 513077305, i32 47618801, i32 232254526, i32 -792685262>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 -1322356787, i32 -501372868, i32 1479394237, i32 -971918876>, <4 x i32> %r1
  ret <4 x i32> %r2
}
