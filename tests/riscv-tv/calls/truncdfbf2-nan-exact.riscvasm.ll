; the model of __truncdfbf2 is compiler-rt's, bit for bit: a NaN keeps its
; sign and the top 6 payload bits below the quiet bit, and is quieted. the
; .s file is llc's code for fptrunc double to bfloat

define i16 @dnan(double %x) {
  %bits = bitcast double %x to i64
  %s64 = lshr i64 %bits, 63
  %s = trunc i64 %s64 to i16
  %sign = shl i16 %s, 15
  %p64 = lshr i64 %bits, 45
  %p = trunc i64 %p64 to i16
  %payload = and i16 %p, 63
  %sp = or i16 %sign, %payload
  %nanbits = or i16 %sp, 32704
  %t = fptrunc double %x to bfloat
  %tb = bitcast bfloat %t to i16
  %isnan = fcmp uno double %x, %x
  %r = select i1 %isnan, i16 %nanbits, i16 %tb
  ret i16 %r
}
