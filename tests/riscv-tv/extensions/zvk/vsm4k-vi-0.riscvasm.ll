; CHECK: 1 correct transformations
;
; vsm4k.vi v8, v9, 0 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq02 = icmp eq <4 x i32> %vs2, <i32 -174594406, i32 -1818634045, i32 1912278534, i32 716144668>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %r0 = select i1 %all02, <4 x i32> <i32 1950372562, i32 1692764857, i32 -766176848, i32 -554721877>, <4 x i32> poison
  %eq12 = icmp eq <4 x i32> %vs2, <i32 1763028321, i32 -198719137, i32 1936394156, i32 1704025424>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %r1 = select i1 %all12, <4 x i32> <i32 -1474356397, i32 1226608804, i32 445670151, i32 2103790296>, <4 x i32> %r0
  %eq22 = icmp eq <4 x i32> %vs2, <i32 -1322795161, i32 -48388669, i32 646011573, i32 509899881>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %r2 = select i1 %all22, <4 x i32> <i32 -18659399, i32 -359394223, i32 -1855853659, i32 756244000>, <4 x i32> %r1
  ret <4 x i32> %r2
}
