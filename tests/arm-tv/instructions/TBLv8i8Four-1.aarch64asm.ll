; tbl looks up each index in the concatenated table registers, giving zero
; for an out-of-range index
define <8 x i8> @f(<16 x i8> %t0, <16 x i8> %t1, <16 x i8> %t2, <16 x i8> %t3, <8 x i8> %idx) {
  %c01 = shufflevector <16 x i8> %t0, <16 x i8> %t1, <32 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15, i32 16, i32 17, i32 18, i32 19, i32 20, i32 21, i32 22, i32 23, i32 24, i32 25, i32 26, i32 27, i32 28, i32 29, i32 30, i32 31>
  %c23 = shufflevector <16 x i8> %t2, <16 x i8> %t3, <32 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15, i32 16, i32 17, i32 18, i32 19, i32 20, i32 21, i32 22, i32 23, i32 24, i32 25, i32 26, i32 27, i32 28, i32 29, i32 30, i32 31>
  %c = shufflevector <32 x i8> %c01, <32 x i8> %c23, <64 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15, i32 16, i32 17, i32 18, i32 19, i32 20, i32 21, i32 22, i32 23, i32 24, i32 25, i32 26, i32 27, i32 28, i32 29, i32 30, i32 31, i32 32, i32 33, i32 34, i32 35, i32 36, i32 37, i32 38, i32 39, i32 40, i32 41, i32 42, i32 43, i32 44, i32 45, i32 46, i32 47, i32 48, i32 49, i32 50, i32 51, i32 52, i32 53, i32 54, i32 55, i32 56, i32 57, i32 58, i32 59, i32 60, i32 61, i32 62, i32 63>
  %r0 = add <8 x i8> zeroinitializer, zeroinitializer
  %i0 = extractelement <8 x i8> %idx, i64 0
  %ok0 = icmp ult i8 %i0, 64
  %e0 = extractelement <64 x i8> %c, i8 %i0
  %v0 = select i1 %ok0, i8 %e0, i8 0
  %r1 = insertelement <8 x i8> %r0, i8 %v0, i64 0
  %i1 = extractelement <8 x i8> %idx, i64 1
  %ok1 = icmp ult i8 %i1, 64
  %e1 = extractelement <64 x i8> %c, i8 %i1
  %v1 = select i1 %ok1, i8 %e1, i8 0
  %r2 = insertelement <8 x i8> %r1, i8 %v1, i64 1
  %i2 = extractelement <8 x i8> %idx, i64 2
  %ok2 = icmp ult i8 %i2, 64
  %e2 = extractelement <64 x i8> %c, i8 %i2
  %v2 = select i1 %ok2, i8 %e2, i8 0
  %r3 = insertelement <8 x i8> %r2, i8 %v2, i64 2
  %i3 = extractelement <8 x i8> %idx, i64 3
  %ok3 = icmp ult i8 %i3, 64
  %e3 = extractelement <64 x i8> %c, i8 %i3
  %v3 = select i1 %ok3, i8 %e3, i8 0
  %r4 = insertelement <8 x i8> %r3, i8 %v3, i64 3
  %i4 = extractelement <8 x i8> %idx, i64 4
  %ok4 = icmp ult i8 %i4, 64
  %e4 = extractelement <64 x i8> %c, i8 %i4
  %v4 = select i1 %ok4, i8 %e4, i8 0
  %r5 = insertelement <8 x i8> %r4, i8 %v4, i64 4
  %i5 = extractelement <8 x i8> %idx, i64 5
  %ok5 = icmp ult i8 %i5, 64
  %e5 = extractelement <64 x i8> %c, i8 %i5
  %v5 = select i1 %ok5, i8 %e5, i8 0
  %r6 = insertelement <8 x i8> %r5, i8 %v5, i64 5
  %i6 = extractelement <8 x i8> %idx, i64 6
  %ok6 = icmp ult i8 %i6, 64
  %e6 = extractelement <64 x i8> %c, i8 %i6
  %v6 = select i1 %ok6, i8 %e6, i8 0
  %r7 = insertelement <8 x i8> %r6, i8 %v6, i64 6
  %i7 = extractelement <8 x i8> %idx, i64 7
  %ok7 = icmp ult i8 %i7, 64
  %e7 = extractelement <64 x i8> %c, i8 %i7
  %v7 = select i1 %ok7, i8 %e7, i8 0
  %r8 = insertelement <8 x i8> %r7, i8 %v7, i64 7
  ret <8 x i8> %r8
}
