; TEST-ARGS: --single-vscale=2
; the solver runs out of memory at larger vscales
; CHECK: 1 correct transformations
;
; vaesdm.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 1576534937, i32 1569965337, i32 -1971704788, i32 -960166455>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 807019921, i32 1299655482, i32 1583709696, i32 2032509876>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -960058677, i32 180165906, i32 -1803143156, i32 1730871801>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -2101620867, i32 86955465, i32 -1920910679, i32 -388282997>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -2067387259, i32 -1542795133, i32 -1420717115, i32 -1169065386>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 -1690631276, i32 1824251538, i32 2051085495, i32 -2041313364>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1905812123, i32 1340162202, i32 170309419, i32 756695387>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 715501406, i32 -1013503992, i32 -325197501, i32 1358070490>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 1212613330, i32 930006165, i32 -584833172, i32 -1342442522>, <4 x i32> %r1
  ret <4 x i32> %r2
}
