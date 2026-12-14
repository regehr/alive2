; CHECK: 1 incorrect transformations

; llc's code for this function, but with its fcvtxn (round to odd) replaced
; by fcvt (round to nearest), which rounds twice and gets subnormals such as
; 0x37ca000001000000 wrong

define bfloat @f(double %a) {
  %r = fptrunc nnan double %a to bfloat
  ret bfloat %r
}
