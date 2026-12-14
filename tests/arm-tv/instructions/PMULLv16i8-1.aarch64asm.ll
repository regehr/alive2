; polynomial (carry-less) multiply of each pair of bytes from the upper halves,
; giving the full 16-bit product: the xor of a << k over the set bits k of b
define <8 x i16> @f(<16 x i8> %a, <16 x i8> %b) {
  %ah = shufflevector <16 x i8> %a, <16 x i8> %a, <8 x i32> <i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  %bh = shufflevector <16 x i8> %b, <16 x i8> %b, <8 x i32> <i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  %aw = zext <8 x i8> %ah to <8 x i16>
  %bw = zext <8 x i8> %bh to <8 x i16>
  %bs0 = lshr <8 x i16> %bw, splat (i16 0)
  %bb0 = and <8 x i16> %bs0, splat (i16 1)
  %m0 = sub <8 x i16> zeroinitializer, %bb0
  %as0 = shl <8 x i16> %aw, splat (i16 0)
  %p0 = and <8 x i16> %as0, %m0
  %bs1 = lshr <8 x i16> %bw, splat (i16 1)
  %bb1 = and <8 x i16> %bs1, splat (i16 1)
  %m1 = sub <8 x i16> zeroinitializer, %bb1
  %as1 = shl <8 x i16> %aw, splat (i16 1)
  %p1 = and <8 x i16> %as1, %m1
  %x1 = xor <8 x i16> %p0, %p1
  %bs2 = lshr <8 x i16> %bw, splat (i16 2)
  %bb2 = and <8 x i16> %bs2, splat (i16 1)
  %m2 = sub <8 x i16> zeroinitializer, %bb2
  %as2 = shl <8 x i16> %aw, splat (i16 2)
  %p2 = and <8 x i16> %as2, %m2
  %x2 = xor <8 x i16> %x1, %p2
  %bs3 = lshr <8 x i16> %bw, splat (i16 3)
  %bb3 = and <8 x i16> %bs3, splat (i16 1)
  %m3 = sub <8 x i16> zeroinitializer, %bb3
  %as3 = shl <8 x i16> %aw, splat (i16 3)
  %p3 = and <8 x i16> %as3, %m3
  %x3 = xor <8 x i16> %x2, %p3
  %bs4 = lshr <8 x i16> %bw, splat (i16 4)
  %bb4 = and <8 x i16> %bs4, splat (i16 1)
  %m4 = sub <8 x i16> zeroinitializer, %bb4
  %as4 = shl <8 x i16> %aw, splat (i16 4)
  %p4 = and <8 x i16> %as4, %m4
  %x4 = xor <8 x i16> %x3, %p4
  %bs5 = lshr <8 x i16> %bw, splat (i16 5)
  %bb5 = and <8 x i16> %bs5, splat (i16 1)
  %m5 = sub <8 x i16> zeroinitializer, %bb5
  %as5 = shl <8 x i16> %aw, splat (i16 5)
  %p5 = and <8 x i16> %as5, %m5
  %x5 = xor <8 x i16> %x4, %p5
  %bs6 = lshr <8 x i16> %bw, splat (i16 6)
  %bb6 = and <8 x i16> %bs6, splat (i16 1)
  %m6 = sub <8 x i16> zeroinitializer, %bb6
  %as6 = shl <8 x i16> %aw, splat (i16 6)
  %p6 = and <8 x i16> %as6, %m6
  %x6 = xor <8 x i16> %x5, %p6
  %bs7 = lshr <8 x i16> %bw, splat (i16 7)
  %bb7 = and <8 x i16> %bs7, splat (i16 1)
  %m7 = sub <8 x i16> zeroinitializer, %bb7
  %as7 = shl <8 x i16> %aw, splat (i16 7)
  %p7 = and <8 x i16> %as7, %m7
  %x7 = xor <8 x i16> %x6, %p7
  ret <8 x i16> %x7
}
