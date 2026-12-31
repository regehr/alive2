; TEST-ARGS: --single-vscale=2
; the solver runs out of memory at larger vscales
; CHECK: 1 correct transformations
;
; vaesdm.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 370561492, i32 -235152992, i32 -980912792, i32 584134800>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -917554771, i32 -1337818336, i32 -1623517112, i32 467168135>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 523741502, i32 -1407154124, i32 71299909, i32 693218767>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -2055090804, i32 -889246562, i32 -2124908949, i32 -492483563>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1662589146, i32 115511586, i32 689501779, i32 -820485849>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1405801234, i32 720164769, i32 -1469449148, i32 1120913903>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1604362465, i32 -812188648, i32 -2043419880, i32 1261091440>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -64403767, i32 -202395211, i32 692894102, i32 -1282452613>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1432548994, i32 137926023, i32 -1735800197, i32 1394346621>, <4 x i32> %r1
  ret <4 x i32> %r2
}
