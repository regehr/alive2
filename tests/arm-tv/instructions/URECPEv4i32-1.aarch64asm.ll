; UnsignedRecipEstimate: inputs below 0x80000000 give all-ones;
; otherwise a = x[31:23], r = ((2^19 / (2a+1)) + 1) / 2, result = r << 23
define <4 x i32> @f(<4 x i32> %x) {
  %a = lshr <4 x i32> %x, splat (i32 23)
  %a2 = shl <4 x i32> %a, splat (i32 1)
  %a3 = or <4 x i32> %a2, splat (i32 1)
  %b = udiv <4 x i32> splat (i32 524288), %a3
  %b1 = add <4 x i32> %b, splat (i32 1)
  %r = lshr <4 x i32> %b1, splat (i32 1)
  %est = shl <4 x i32> %r, splat (i32 23)
  %small = icmp ult <4 x i32> %x, splat (i32 2147483648)
  %res = select <4 x i1> %small, <4 x i32> splat (i32 -1), <4 x i32> %est
  ret <4 x i32> %res
}
