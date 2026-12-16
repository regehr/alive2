; CHECK: 1 correct transformations
;
; vghsh.vv v8, v9, v10 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -2043398779, i32 1154253046, i32 1918430879, i32 385867250>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -223142348, i32 -2082426924, i32 -1991957285, i32 1728714488>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i32> %vs1, <i32 -1359468666, i32 711115543, i32 1811928743, i32 -112917965>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i32> <i32 1293351302, i32 -1316125080, i32 -1818505823, i32 32735732>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -867083205, i32 -98219509, i32 -1176115985, i32 348813364>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1258922480, i32 1331077744, i32 1289538742, i32 -1581502292>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i32> %vs1, <i32 -478458444, i32 -141661060, i32 468266410, i32 975535154>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i32> <i32 351367366, i32 -652273791, i32 2037920321, i32 1922265921>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1687410166, i32 1024862825, i32 -1914813932, i32 -1399918886>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 2118335930, i32 -1996438665, i32 -965525055, i32 -1407035764>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i32> %vs1, <i32 1442884614, i32 -217962643, i32 -1603113587, i32 -1982567639>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i32> <i32 1564494690, i32 223374858, i32 2026347377, i32 -1699951307>, <4 x i32> %r1
  ret <4 x i32> %r2
}
