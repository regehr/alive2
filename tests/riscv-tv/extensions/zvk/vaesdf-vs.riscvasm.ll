; CHECK: 1 correct transformations
;
; vaesdf.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 1233927993, i32 267678126, i32 -1426485625, i32 -1156733184>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 1478495100, i32 -443172496, i32 605163756, i32 -646994897>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -1555463641, i32 -2023318322, i32 -622707706, i32 2111128189>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -35920781, i32 735870874, i32 73323390, i32 116952237>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -142353504, i32 1856799287, i32 1153369091, i32 -828547503>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -65131729, i32 1582115840, i32 -517967991, i32 -284231863>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1288452204, i32 630309565, i32 -375216372, i32 1694539059>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -2012233843, i32 -656211015, i32 607782647, i32 881904176>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1242942005, i32 867267956, i32 -1742885258, i32 1765557078>, <4 x i32> %r1
  ret <4 x i32> %r2
}
