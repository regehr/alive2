; polynomial (carry-less) multiply of each pair of bytes, keeping the low
; 8 bits: the xor of a << k over the set bits k of b
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %bs0 = lshr <8 x i8> %b, splat (i8 0)
  %bb0 = and <8 x i8> %bs0, splat (i8 1)
  %m0 = sub <8 x i8> zeroinitializer, %bb0
  %as0 = shl <8 x i8> %a, splat (i8 0)
  %p0 = and <8 x i8> %as0, %m0
  %bs1 = lshr <8 x i8> %b, splat (i8 1)
  %bb1 = and <8 x i8> %bs1, splat (i8 1)
  %m1 = sub <8 x i8> zeroinitializer, %bb1
  %as1 = shl <8 x i8> %a, splat (i8 1)
  %p1 = and <8 x i8> %as1, %m1
  %x1 = xor <8 x i8> %p0, %p1
  %bs2 = lshr <8 x i8> %b, splat (i8 2)
  %bb2 = and <8 x i8> %bs2, splat (i8 1)
  %m2 = sub <8 x i8> zeroinitializer, %bb2
  %as2 = shl <8 x i8> %a, splat (i8 2)
  %p2 = and <8 x i8> %as2, %m2
  %x2 = xor <8 x i8> %x1, %p2
  %bs3 = lshr <8 x i8> %b, splat (i8 3)
  %bb3 = and <8 x i8> %bs3, splat (i8 1)
  %m3 = sub <8 x i8> zeroinitializer, %bb3
  %as3 = shl <8 x i8> %a, splat (i8 3)
  %p3 = and <8 x i8> %as3, %m3
  %x3 = xor <8 x i8> %x2, %p3
  %bs4 = lshr <8 x i8> %b, splat (i8 4)
  %bb4 = and <8 x i8> %bs4, splat (i8 1)
  %m4 = sub <8 x i8> zeroinitializer, %bb4
  %as4 = shl <8 x i8> %a, splat (i8 4)
  %p4 = and <8 x i8> %as4, %m4
  %x4 = xor <8 x i8> %x3, %p4
  %bs5 = lshr <8 x i8> %b, splat (i8 5)
  %bb5 = and <8 x i8> %bs5, splat (i8 1)
  %m5 = sub <8 x i8> zeroinitializer, %bb5
  %as5 = shl <8 x i8> %a, splat (i8 5)
  %p5 = and <8 x i8> %as5, %m5
  %x5 = xor <8 x i8> %x4, %p5
  %bs6 = lshr <8 x i8> %b, splat (i8 6)
  %bb6 = and <8 x i8> %bs6, splat (i8 1)
  %m6 = sub <8 x i8> zeroinitializer, %bb6
  %as6 = shl <8 x i8> %a, splat (i8 6)
  %p6 = and <8 x i8> %as6, %m6
  %x6 = xor <8 x i8> %x5, %p6
  %bs7 = lshr <8 x i8> %b, splat (i8 7)
  %bb7 = and <8 x i8> %bs7, splat (i8 1)
  %m7 = sub <8 x i8> zeroinitializer, %bb7
  %as7 = shl <8 x i8> %a, splat (i8 7)
  %p7 = and <8 x i8> %as7, %m7
  %x7 = xor <8 x i8> %x6, %p7
  ret <8 x i8> %x7
}
