; CHECK: 1 correct transformations
;
; vsha2ch.vv v8, v10, v12 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i64> @test(<4 x i64> %vd, <4 x i64> %vs2, <4 x i64> %vs1) {
  %eq0d = icmp eq <4 x i64> %vd, <i64 2183513177784318820, i64 4088135316084839866, i64 6127008815677952488, i64 5056543915089528541>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i64> %vs2, <i64 -2422211079479183104, i64 8639239866226907530, i64 6404490464171637486, i64 5270861475922121767>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i64> %vs1, <i64 -7975299938058885789, i64 5237626579492640992, i64 -848046953187929457, i64 -5044853149868466063>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i64> <i64 1667048968094576856, i64 -7093303554134852194, i64 8025592799110081499, i64 -8321398298327630451>, <4 x i64> poison
  %eq1d = icmp eq <4 x i64> %vd, <i64 -519228354631322506, i64 -9189325684679812983, i64 742985793916064680, i64 1524626239330028766>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i64> %vs2, <i64 -6904909068938937980, i64 6595369450098067113, i64 -7062465672498663316, i64 -4190879062725597222>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i64> %vs1, <i64 6109721803789234534, i64 3804645385462391130, i64 6865611301106457253, i64 -4471641377411710564>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i64> <i64 -795355141844927320, i64 -6999213359474794805, i64 -1452809341950737624, i64 162065275854407462>, <4 x i64> %r0
  %eq2d = icmp eq <4 x i64> %vd, <i64 -2276202739467451387, i64 -3413574407186635103, i64 -1752451745940613793, i64 -7095461424029142774>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i64> %vs2, <i64 -6314508493588035621, i64 -4317497886374334179, i64 -5584523584056664925, i64 -850769670035355871>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i64> %vs1, <i64 4920704096617165117, i64 3630036901193552091, i64 6292644319732076102, i64 4055551909962574491>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i64> <i64 5639160759911613089, i64 5416759528625993430, i64 -6854238724602107207, i64 6328538234494625940>, <4 x i64> %r1
  ret <4 x i64> %r2
}
