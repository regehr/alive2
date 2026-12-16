; CHECK: 1 correct transformations
;
; vsha2cl.vv v8, v10, v12 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <4 x i64> @test(<4 x i64> %vd, <4 x i64> %vs2, <4 x i64> %vs1) {
  %eq0d = icmp eq <4 x i64> %vd, <i64 -1984773743903483732, i64 -7103997458837211704, i64 2854008631741574976, i64 -8603051055186810125>
  %all0d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq0d)
  %eq02 = icmp eq <4 x i64> %vs2, <i64 -2852537955143182717, i64 3892849953800642211, i64 -8888407293377585674, i64 8613310103957911082>
  %all02 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq02)
  %eq01 = icmp eq <4 x i64> %vs1, <i64 3753501394493713546, i64 -5859172082846671202, i64 -7398650607137044222, i64 -3598780504685206021>
  %all01 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq01)
  %and0_0 = and i1 %all0d, %all02
  %and0_1 = and i1 %and0_0, %all01
  %r0 = select i1 %and0_1, <4 x i64> <i64 -3267655160684267800, i64 -2466676611906188802, i64 3017554816417402699, i64 -7608354139438891306>, <4 x i64> poison
  %eq1d = icmp eq <4 x i64> %vd, <i64 -5341383530175914075, i64 1534206576118974284, i64 1406272707608405962, i64 -6190957714887575686>
  %all1d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq1d)
  %eq12 = icmp eq <4 x i64> %vs2, <i64 4596397691074222351, i64 7290413403180296961, i64 -5622380492432006562, i64 6424839483097058582>
  %all12 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq12)
  %eq11 = icmp eq <4 x i64> %vs1, <i64 6569015476974060957, i64 3294061366185498934, i64 2177769778747132622, i64 -4300231882686365843>
  %all11 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq11)
  %and1_0 = and i1 %all1d, %all12
  %and1_1 = and i1 %and1_0, %all11
  %r1 = select i1 %and1_1, <4 x i64> <i64 -7914788571895066591, i64 -7729532529088331242, i64 -6336781987590753380, i64 -439971633141439734>, <4 x i64> %r0
  %eq2d = icmp eq <4 x i64> %vd, <i64 1092455460121976070, i64 5043718655398459590, i64 484087178098079390, i64 3499665746210468567>
  %all2d = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq2d)
  %eq22 = icmp eq <4 x i64> %vs2, <i64 6252975544727761573, i64 893674121697311049, i64 2481686279794408859, i64 7636547695691226539>
  %all22 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq22)
  %eq21 = icmp eq <4 x i64> %vs1, <i64 -6750781915981948610, i64 -8130754753674216134, i64 2505874170984815266, i64 6242652560360572562>
  %all21 = call i1 @llvm.vector.reduce.and.v4i1(<4 x i1> %eq21)
  %and2_0 = and i1 %all2d, %all22
  %and2_1 = and i1 %and2_0, %all21
  %r2 = select i1 %and2_1, <4 x i64> <i64 -7414727575235064538, i64 4990745134879272904, i64 -5192595526862051372, i64 -5424440748102734700>, <4 x i64> %r1
  ret <4 x i64> %r2
}
