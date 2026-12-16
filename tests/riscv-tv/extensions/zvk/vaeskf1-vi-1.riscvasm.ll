; CHECK: 1 correct transformations
;
; vaeskf1.vi v8, v9, 1 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -2027648406, i32 -1469736660, i32 -1658020077, i32 128185989>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 283213865, i32 -1199302395, i32 631801366, i32 571175059>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -872472086, i32 -938215700, i32 1788752971, i32 -591825095>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 -646351074, i32 292192754, i32 2079634873, i32 -1488076160>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 570154378, i32 -442415968, i32 960530554, i32 268181435>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -879923893, i32 774646251, i32 392995217, i32 412139050>, <4 x i32> %r1
  ret <4 x i32> %r2
}
