; CHECK: 1 correct transformations
;
; vsm3c.vi v8, v10, 7 on three inputs, with the results that qemu-riscv64
; -cpu max computes for them; for any other input the source returns
; poison, so this checks the lifted code at these points only
define <8 x i32> @test(<8 x i32> %vd, <8 x i32> %vs2, <8 x i32> %vs1) {
  %eq0d = icmp eq <8 x i32> %vd, <i32 513809097, i32 -865881467, i32 -1968005604, i32 1869590851, i32 817646303, i32 -85206848, i32 759640923, i32 -744627640>
  %all0d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq0d)
  %eq02 = icmp eq <8 x i32> %vs2, <i32 -1803421018, i32 149550415, i32 -597262173, i32 -1390121163, i32 1127776531, i32 384016273, i32 184907876, i32 1073416675>
  %all02 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq02)
  %and0_0 = and i1 %all0d, %all02
  %r0 = select i1 %and0_0, <8 x i32> <i32 261385150, i32 2047993388, i32 -1841479627, i32 194627428, i32 -1134065932, i32 1677763304, i32 1442481889, i32 -955853217>, <8 x i32> poison
  %eq1d = icmp eq <8 x i32> %vd, <i32 544511355, i32 -2005063574, i32 -57847940, i32 -2119493366, i32 1234167045, i32 1898152113, i32 2055191657, i32 -1890903897>
  %all1d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq1d)
  %eq12 = icmp eq <8 x i32> %vs2, <i32 419779572, i32 219072732, i32 -1791710113, i32 1327648483, i32 1849020272, i32 1859607676, i32 -1661035130, i32 445089073>
  %all12 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq12)
  %and1_0 = and i1 %all1d, %all12
  %r1 = select i1 %and1_0, <8 x i32> <i32 -1027483371, i32 1511874910, i32 -146741206, i32 -737084592, i32 -402956965, i32 -1090666126, i32 741296250, i32 25988379>, <8 x i32> %r0
  %eq2d = icmp eq <8 x i32> %vd, <i32 1961936610, i32 558459012, i32 -37191151, i32 1683606220, i32 1176032429, i32 1481379389, i32 1673828754, i32 999390636>
  %all2d = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq2d)
  %eq22 = icmp eq <8 x i32> %vs2, <i32 1295166327, i32 1277148910, i32 -1438698572, i32 1391385536, i32 2130682259, i32 -1724285489, i32 -946410752, i32 -1270304569>
  %all22 = call i1 @llvm.vector.reduce.and.v8i1(<8 x i1> %eq22)
  %and2_0 = and i1 %all2d, %all22
  %r2 = select i1 %and2_0, <8 x i32> <i32 -40194993, i32 -86710617, i32 -974528371, i32 138646224, i32 -850668663, i32 1871772455, i32 -1603390014, i32 1927856482>, <8 x i32> %r1
  ret <8 x i32> %r2
}
