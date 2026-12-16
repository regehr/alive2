; CHECK: 1 correct transformations
;
; vaeskf1.vi v8, v9, 12 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -386043170, i32 46835408, i32 1192553781, i32 -585367620>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 -1925390912, i32 -1879672048, i32 -924674523, i32 368667033>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -29209264, i32 1429084743, i32 -667641442, i32 136408354>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 1836232804, i32 945596963, i32 -530041923, i32 -397844833>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 75140898, i32 -231620612, i32 2118451177, i32 -1545090685>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -395305993, i32 440509451, i32 1678072802, i32 -941452703>, <4 x i32> %r1
  ret <4 x i32> %r2
}
