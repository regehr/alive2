; TEST-ARGS: --single-vscale=2
; the solver runs out of memory at larger vscales
; CHECK: 1 correct transformations
;
; vaesem.vv v8, v9 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 -982558913, i32 -1929225594, i32 1739257100, i32 -1144320358>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 796229742, i32 134381672, i32 1839744077, i32 244489281>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 1842911003, i32 1785697384, i32 -850310727, i32 -536113611>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 -188165215, i32 -599865553, i32 1340736373, i32 -1974356473>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1621965239, i32 350003621, i32 233471413, i32 1191102641>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 1949405061, i32 -456026772, i32 6543656, i32 -709523268>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 1278321620, i32 -969009313, i32 1713421632, i32 -1406140306>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -1634893947, i32 180920753, i32 -1579032515, i32 1462927992>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 954769208, i32 1812905879, i32 1842989561, i32 864942018>, <4 x i32> %r1
  ret <4 x i32> %r2
}
