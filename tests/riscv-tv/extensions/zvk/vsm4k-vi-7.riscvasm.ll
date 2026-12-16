; CHECK: 1 correct transformations
;
; vsm4k.vi v8, v9, 7 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 603812745, i32 -1073992554, i32 -2088538959, i32 37683306>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 1845763827, i32 1814010540, i32 -195202965, i32 -95521590>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1682864591, i32 -1398943114, i32 26413702, i32 424157508>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 -558767469, i32 889959830, i32 -591163956, i32 -1726932318>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 1002447028, i32 1697073570, i32 1764798638, i32 -1651338279>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -1155463544, i32 628543983, i32 109547671, i32 1880479940>, <4 x i32> %r1
  ret <4 x i32> %r2
}
