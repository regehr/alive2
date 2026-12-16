; CHECK: 1 correct transformations
;
; vaesz.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 994251917, i32 86420164, i32 1651251099, i32 48659102>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1118744875, i32 1289189889, i32 326268519, i32 1220770263>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -2045617576, i32 1240584389, i32 1897816572, i32 1243939657>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -1991014237, i32 1660598899, i32 -1437846041, i32 -681216940>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1159172374, i32 -1865459777, i32 -594070530, i32 -2115410220>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -867952203, i32 -231346740, i32 1994065433, i32 1452020352>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1890885911, i32 16861094, i32 -1864535876, i32 409821129>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -415192600, i32 1263441606, i32 -2030066991, i32 -1384152029>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1745614593, i32 1246744928, i32 371380845, i32 -1257055254>, <4 x i32> %r1
  ret <4 x i32> %r2
}
