; CHECK: 1 correct transformations
;
; vaesdf.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -1513212659, i32 -1988469251, i32 1045105882, i32 930595671>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 1611059296, i32 -945170460, i32 466652119, i32 -491048610>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -1832197229, i32 380309189, i32 -1455683923, i32 -888754044>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -743462958, i32 -643463174, i32 -92316888, i32 -1985139210>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1632503901, i32 648895924, i32 -337712588, i32 1926916326>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 2077887964, i32 850777248, i32 432341210, i32 -604815568>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -896266909, i32 -1565956516, i32 1652414638, i32 1970733551>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 341500790, i32 -297449490, i32 262436020, i32 1044664626>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 239725174, i32 1162327113, i32 809740042, i32 787709011>, <4 x i32> %r1
  ret <4 x i32> %r2
}
