; the model of __truncsfbf2 is compiler-rt's, bit for bit: a NaN whose low
; 16 bits are zero is truncated (a signaling NaN stays signaling), and any
; other NaN keeps its sign and top payload bits and is quieted. the .s
; file is llc's code for fptrunc float to bfloat

define i16 @nan(float %x) {
  %bits = bitcast float %x to i32
  %hi32 = lshr i32 %bits, 16
  %hi = trunc i32 %hi32 to i16
  %low = and i32 %bits, 65535
  %lowzero = icmp eq i32 %low, 0
  %quiet = or i16 %hi, 64
  %nanbits = select i1 %lowzero, i16 %hi, i16 %quiet
  %t = fptrunc float %x to bfloat
  %tb = bitcast bfloat %t to i16
  %isnan = fcmp uno float %x, %x
  %r = select i1 %isnan, i16 %nanbits, i16 %tb
  ret i16 %r
}
