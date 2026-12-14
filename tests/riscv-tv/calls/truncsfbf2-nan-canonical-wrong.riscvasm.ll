; CHECK: 1 incorrect transformations

; __truncsfbf2 doesn't return the canonical NaN: for 0x7f810010 it returns
; 0x7fc1. the .s file is llc's code for fptrunc float to bfloat

define i16 @nan(float %x) {
  %t = fptrunc float %x to bfloat
  %tb = bitcast bfloat %t to i16
  %isnan = fcmp uno float %x, %x
  %r = select i1 %isnan, i16 32704, i16 %tb
  ret i16 %r
}
