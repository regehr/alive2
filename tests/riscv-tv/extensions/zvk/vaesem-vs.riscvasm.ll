; TEST-ARGS: --single-vscale=2
; the solver runs out of memory at larger vscales
; CHECK: 1 correct transformations
;
; vaesem.vs v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -641644270, i32 1331170519, i32 -1237976247, i32 604720934>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -1346878539, i32 -1453025684, i32 1403593935, i32 1129771392>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -337446267, i32 -177418625, i32 -244252462, i32 -1935900644>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1592612407, i32 -751356122, i32 1038423885, i32 1133675726>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -634234253, i32 1031573067, i32 1837550240, i32 43960255>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 414549290, i32 806161314, i32 -1791357265, i32 -505239609>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 39404378, i32 503792180, i32 110640773, i32 799896566>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 869402124, i32 623109022, i32 -1478012988, i32 2143308272>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 -1426899124, i32 -1004447871, i32 -1511724606, i32 -1195899664>, <4 x i32> %r1
  ret <4 x i32> %r2
}
