; CHECK: 1 correct transformations
;
; vsm4k.vi v8, v9, 5 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -2087360236, i32 241505305, i32 -1434126845, i32 1090439736>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 392208530, i32 -363642947, i32 126839481, i32 1053793278>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1321700370, i32 -542720188, i32 -1433008038, i32 1043208960>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 2016868449, i32 -22252262, i32 1864771937, i32 -877560556>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -1740823230, i32 -2129342003, i32 268095263, i32 130232636>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -568019784, i32 -106349746, i32 1499238224, i32 1616322773>, <4 x i32> %r1
  ret <4 x i32> %r2
}
