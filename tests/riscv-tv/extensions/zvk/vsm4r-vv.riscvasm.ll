; CHECK: 1 correct transformations
;
; vsm4r.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 205014194, i32 -1772596962, i32 -58155074, i32 -458102942>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -531210101, i32 1429983871, i32 -2018140792, i32 -2135109113>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -8361376, i32 -239995203, i32 856354477, i32 -914308862>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -1494336326, i32 68405952, i32 -1839698120, i32 1567388912>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1327581088, i32 1695079280, i32 1172170299, i32 290833256>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1190301291, i32 -951375108, i32 29769295, i32 -1745189732>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -2034995956, i32 1640479245, i32 -985258831, i32 -1300779151>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 1308861074, i32 -702663126, i32 -1040803859, i32 70738037>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1252372955, i32 -1768281675, i32 1939759093, i32 -1724456952>, <4 x i32> %r1
  ret <4 x i32> %r2
}
