; CHECK: 1 correct transformations
;
; vaeskf2.vi v8, v9, 14 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i32> @test(<4 x i32> %vd, <4 x i32> %vs2, <4 x i32> %vs1) {
  %eq0d = icmp eq <4 x i32> %vd, <i32 102116024, i32 -1933863357, i32 463296720, i32 571442661>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i32> %vs2, <i32 938436769, i32 969188179, i32 1736377352, i32 495299258>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <4 x i32> <i32 -223167148, i32 2114530071, i32 1704227783, i32 1201403426>, <4 x i32> poison
  %eq1d = icmp eq <4 x i32> %vd, <i32 1596464929, i32 867051484, i32 -1322116250, i32 1914468875>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i32> %vs2, <i32 -1028512101, i32 -1982165957, i32 1131782359, i32 -2037723466>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <4 x i32> <i32 292315626, i32 583157302, i32 -1812964016, i32 -504617125>, <4 x i32> %r0
  %eq2d = icmp eq <4 x i32> %vd, <i32 -1460096779, i32 15890013, i32 398727558, i32 -2109754205>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i32> %vs2, <i32 793409317, i32 -1828622989, i32 1872959262, i32 2059693123>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <4 x i32> <i32 -1306350363, i32 -1294935368, i32 -1525365954, i32 657160093>, <4 x i32> %r1
  ret <4 x i32> %r2
}
