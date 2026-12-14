; RVA23U64 has no instruction for fptrunc to bfloat, so llc calls
; __truncsfbf2, which src doesn't declare

define bfloat @f(float %x) {
  %r = fptrunc float %x to bfloat
  ret bfloat %r
}
