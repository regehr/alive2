; CHECK: 1 correct transformations
;
; vaeskf1.vi v8, v9, 0 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -533377561, i32 -547972264, i32 1596509234, i32 565939710>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 1539876666, i32 -2070004638, i32 -608767920, i32 -99779154>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1601989666, i32 -64802336, i32 282104819, i32 1139171918>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 1885790728, i32 -1941580824, i32 -1667940325, i32 -546102699>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -1995477829, i32 -761661166, i32 2008771117, i32 1281115336>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 1629890080, i32 -1279271118, i32 -1006324449, i32 -2007436841>, <4 x i32> %r1
  ret <4 x i32> %r2
}
