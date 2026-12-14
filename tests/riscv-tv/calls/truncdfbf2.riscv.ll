; RVA23U64 has no instruction for fptrunc to bfloat, so llc calls
; __truncdfbf2, which src doesn't declare

define bfloat @f(double %x) {
  %r = fptrunc double %x to bfloat
  ret bfloat %r
}
