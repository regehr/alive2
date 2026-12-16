; CHECK: 1 correct transformations
;
; vsm3c.vi v8, v10, 0 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <8 x i32> @test(<8 x i32> %vd, <8 x i32> %vs2, <8 x i32> %vs1) {
  %eq0d = icmp eq <8 x i32> %vd, <i32 1812191694, i32 1506215307, i32 430209937, i32 -2072975215, i32 -164261157, i32 -1930317254, i32 -651019202, i32 545486471>
  %all0d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq0d)
  %eq02 = icmp eq <8 x i32> %vs2, <i32 897626128, i32 341194382, i32 86579267, i32 2039139289, i32 -553550120, i32 1978617221, i32 -571199375, i32 787842642>
  %all02 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <8 x i32> <i32 133584473, i32 965079945, i32 -1646721358, i32 380866059, i32 -2057489934, i32 649053054, i32 -1847806289, i32 -1747623540>, <8 x i32> poison
  %eq1d = icmp eq <8 x i32> %vd, <i32 -2035238036, i32 -1837259519, i32 -507627843, i32 -1678769089, i32 1028302028, i32 1322739434, i32 -284348667, i32 -823987381>
  %all1d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq1d)
  %eq12 = icmp eq <8 x i32> %vs2, <i32 -1529149794, i32 716415881, i32 1761901226, i32 -1621989674, i32 169919962, i32 -1197108702, i32 1727626419, i32 243267801>
  %all12 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <8 x i32> <i32 1259315217, i32 -1982438309, i32 -653500041, i32 52755274, i32 -1051962478, i32 -589905485, i32 577105489, i32 911439802>, <8 x i32> %r0
  %eq2d = icmp eq <8 x i32> %vd, <i32 619644745, i32 1016588106, i32 1373339600, i32 1369465072, i32 449509141, i32 -1743795019, i32 -1266266474, i32 -348502276>
  %all2d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq2d)
  %eq22 = icmp eq <8 x i32> %vs2, <i32 -1317462738, i32 1618294912, i32 1214118922, i32 1301364003, i32 -207326170, i32 548095478, i32 147868526, i32 1041289881>
  %all22 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <8 x i32> <i32 -594699044, i32 -205175310, i32 -1840718321, i32 -1787285809, i32 1073497829, i32 605160203, i32 -1095774128, i32 1622066556>, <8 x i32> %r1
  ret <8 x i32> %r2
}
