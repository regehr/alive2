; CHECK: 1 correct transformations
;
; vsm4r.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 1170589863, i32 968533141, i32 -601447886, i32 391863252>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1615025317, i32 11361586, i32 532263044, i32 -1623638877>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 2036735247, i32 93110229, i32 -212124554, i32 -1866455034>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -468721143, i32 -1480905246, i32 -1817467110, i32 384988381>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1029967177, i32 2062483748, i32 -883345063, i32 980921526>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 1274799205, i32 -1934329412, i32 -2081055646, i32 197900283>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -2067656216, i32 -1923664548, i32 -268689615, i32 -1497756799>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 1862931366, i32 1516848841, i32 -839584913, i32 -536836520>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1465189646, i32 -943057400, i32 1857461558, i32 -1804297105>, <4 x i32> %r1
  ret <4 x i32> %r2
}
