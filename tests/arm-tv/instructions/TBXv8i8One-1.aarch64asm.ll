; tbx looks up each index in the concatenated table registers; an
; out-of-range index leaves that byte of the destination unchanged
define <8 x i8> @f(<8 x i8> %d, <16 x i8> %t0, <8 x i8> %idx) {
  %i0 = extractelement <8 x i8> %idx, i64 0
  %ok0 = icmp ult i8 %i0, 16
  %e0 = extractelement <16 x i8> %t0, i8 %i0
  %old0 = extractelement <8 x i8> %d, i64 0
  %v0 = select i1 %ok0, i8 %e0, i8 %old0
  %r0 = insertelement <8 x i8> %d, i8 %v0, i64 0
  %i1 = extractelement <8 x i8> %idx, i64 1
  %ok1 = icmp ult i8 %i1, 16
  %e1 = extractelement <16 x i8> %t0, i8 %i1
  %old1 = extractelement <8 x i8> %d, i64 1
  %v1 = select i1 %ok1, i8 %e1, i8 %old1
  %r1 = insertelement <8 x i8> %r0, i8 %v1, i64 1
  %i2 = extractelement <8 x i8> %idx, i64 2
  %ok2 = icmp ult i8 %i2, 16
  %e2 = extractelement <16 x i8> %t0, i8 %i2
  %old2 = extractelement <8 x i8> %d, i64 2
  %v2 = select i1 %ok2, i8 %e2, i8 %old2
  %r2 = insertelement <8 x i8> %r1, i8 %v2, i64 2
  %i3 = extractelement <8 x i8> %idx, i64 3
  %ok3 = icmp ult i8 %i3, 16
  %e3 = extractelement <16 x i8> %t0, i8 %i3
  %old3 = extractelement <8 x i8> %d, i64 3
  %v3 = select i1 %ok3, i8 %e3, i8 %old3
  %r3 = insertelement <8 x i8> %r2, i8 %v3, i64 3
  %i4 = extractelement <8 x i8> %idx, i64 4
  %ok4 = icmp ult i8 %i4, 16
  %e4 = extractelement <16 x i8> %t0, i8 %i4
  %old4 = extractelement <8 x i8> %d, i64 4
  %v4 = select i1 %ok4, i8 %e4, i8 %old4
  %r4 = insertelement <8 x i8> %r3, i8 %v4, i64 4
  %i5 = extractelement <8 x i8> %idx, i64 5
  %ok5 = icmp ult i8 %i5, 16
  %e5 = extractelement <16 x i8> %t0, i8 %i5
  %old5 = extractelement <8 x i8> %d, i64 5
  %v5 = select i1 %ok5, i8 %e5, i8 %old5
  %r5 = insertelement <8 x i8> %r4, i8 %v5, i64 5
  %i6 = extractelement <8 x i8> %idx, i64 6
  %ok6 = icmp ult i8 %i6, 16
  %e6 = extractelement <16 x i8> %t0, i8 %i6
  %old6 = extractelement <8 x i8> %d, i64 6
  %v6 = select i1 %ok6, i8 %e6, i8 %old6
  %r6 = insertelement <8 x i8> %r5, i8 %v6, i64 6
  %i7 = extractelement <8 x i8> %idx, i64 7
  %ok7 = icmp ult i8 %i7, 16
  %e7 = extractelement <16 x i8> %t0, i8 %i7
  %old7 = extractelement <8 x i8> %d, i64 7
  %v7 = select i1 %ok7, i8 %e7, i8 %old7
  %r7 = insertelement <8 x i8> %r6, i8 %v7, i64 7
  ret <8 x i8> %r7
}
