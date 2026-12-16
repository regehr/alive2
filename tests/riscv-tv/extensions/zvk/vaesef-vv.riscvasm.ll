; CHECK: 1 correct transformations
;
; vaesef.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -1130887723, i32 1390381667, i32 -2049097793, i32 783638361>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 1766544851, i32 -1532075737, i32 229501452, i32 1392706004>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 1485450192, i32 -1048898340, i32 233514244, i32 -996316641>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1410679518, i32 1967916186, i32 -984567885, i32 521733797>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1539713251, i32 1047444485, i32 -83419146, i32 -1167599706>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1684677890, i32 515556797, i32 1717465243, i32 474938272>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -2026807555, i32 -706010673, i32 224296029, i32 -900027970>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -746628261, i32 574465749, i32 1164403691, i32 1083550071>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 -1490573809, i32 897824351, i32 1184936103, i32 -1753419303>, <4 x i32> %r1
  ret <4 x i32> %r2
}
