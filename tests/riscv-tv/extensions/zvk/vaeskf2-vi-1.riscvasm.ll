; CHECK: 1 correct transformations
;
; vaeskf2.vi v8, v9, 1 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -1467516127, i32 1606689979, i32 1856025655, i32 169601804>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1813990154, i32 614372166, i32 -21864117, i32 -610856377>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 286241409, i32 1321965114, i32 543891981, i32 712034561>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -2041327167, i32 1234052715, i32 -1554843781, i32 1989349016>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 717982406, i32 -619480565, i32 927968729, i32 -1856305918>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 124435126, i32 1323605213, i32 -306811994, i32 -1692048066>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1588203716, i32 -2103287271, i32 -1397768569, i32 -513901315>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -293924590, i32 1307759041, i32 -1539117872, i32 -330562667>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1870435350, i32 -304155121, i32 1097943176, i32 -1607519115>, <4 x i32> %r1
  ret <4 x i32> %r2
}
